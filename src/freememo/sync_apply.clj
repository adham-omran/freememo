(ns freememo.sync-apply
  "Reading and applying sync rows, shared by both peers
   (plans/electron-local-db-sync.md §2.4–2.9).

   One `apply-rows!` has two callers: the server's upload route and the
   desktop's download (2.4.1). They differ only in `ctx`:

   | key          | server                          | desktop                  |
   |--------------|---------------------------------|--------------------------|
   | :peer        | :server                         | :desktop                 |
   | :user-id     | the token's account             | the signed-in account    |
   | :base-usn    | the client's checkpoint (2.4.2) | unused                   |
   | :graves-to   | the `to` of its last graves     | unused                   |
   |              | exchange (2.4.2)                |                          |
   | :deleting    | early upload: the topics that   | early download: the same |
   |              | the client deletes next (2.3)   | for the server           |
   | :keep-place? | true in the last round of an    | true on the last page of |
   |              | upload (2.4.5)                  | a download               |
   | :blob-file   | the uploaded blob for a row     | the downloaded blob      |

   A wire row is `{\"t\" table \"k\" key \"r\" row \"b\" blobs}`. `r` holds
   column values as `to_jsonb` writes them, so `jsonb_populate_record` reads
   them back without a type table here. `b` names the blob columns whose bytes
   travel separately (2.7).

   **Blame.** The wire is untrusted on the server. A row naming an unknown
   table, another account's row or an id outside the account's blocks is
   rejected, never thrown, because a buggy or hostile client is routine input
   there. A schema fact missing from `freememo.sync-schema` throws, because
   that is a bug in this build."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [cheshire.core :as json]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [taoensso.telemere :as tel]
            [freememo.account-import :as import]
            [freememo.account-transfer-format :as fmt]
            [freememo.db :as db]
            [freememo.largeobj :as lo]
            [freememo.quota :as quota]
            [freememo.sync-schema :as schema])
  (:import [java.nio.file Files]
           [java.sql Connection]
           [org.postgresql PGStatement]
           [org.postgresql.util PGobject PSQLException]))

;; ── Table metadata ─────────────────────────────────────────────────

(def ^:private synced-by-name
  (into {} (map (juxt name identity)) fmt/synced-tables))

(def ^:private table-rank
  (into {} (map-indexed (fn [i t] [t i])) fmt/synced-tables))

(defn synced-table
  "The synced table a wire name denotes, or nil."
  [table-name]
  (synced-by-name table-name))

(def ^:private !table-meta (atom {}))

(defn table-meta
  "Facts about one synced table, read from the catalog once per process.
   `:sent` is every column a payload may carry: all columns except generated,
   peer-local, derived and blob columns (1.6)."
  [conn table]
  (or (@!table-meta table)
      (let [cols (schema/columns conn table)
            key-cols (schema/primary-key conn table)
            blob (schema/blob-columns table {})
            excluded (set (concat (map :name (filter :generated? cols))
                            (schema/peer-local-columns table)
                            (schema/derived-columns table)
                            (keys blob)))
            sent (into [] (comp (map :name) (remove excluded)) cols)
            group (schema/schedule-groups table)
            schedule-cols (when group
                            (set (case (:columns group)
                                   :all (remove (set (concat key-cols ["usn" "mtime"])) sent)
                                   :fsrs (filter #(str/starts-with? % "fsrs_") sent)
                                   (:columns group))))
            meta {:table table
                  :name (name table)
                  :class (fmt/sync-classes table)
                  :key key-cols
                  :types (into {} (map (juxt :name :type)) cols)
                  :sent (set sent)
                  :sent-cols sent
                  :excluded excluded
                  :blob blob
                  :schedule (when group {:clock (:clock group) :columns schedule-cols})
                  :anki (some-> (schema/anki-link table) (update :columns set))
                  :watermark (set (schema/watermark-columns table))
                  :place (schema/place-columns table)}]
        (swap! !table-meta assoc table meta)
        meta)))

(defn- row-json
  "SQL for the `:sent` columns of the row aliased `t`, as one jsonb object.
   It names the columns it keeps. `to_jsonb(t) - excluded` would build the
   whole row first, and `to_jsonb` renders a `bytea` as a hex string of two
   characters per byte. A jsonb string holds at most 268435455 bytes, so one
   PDF over 128 MiB in `topic_files.file_data` failed every read of its page,
   although the column was never sent."
  [sent-cols]
  (format "(SELECT to_jsonb(s) FROM (SELECT %s) s)"
    (str/join ", " (map #(str "t.\"" % "\"") sent-cols))))

(defn- ->json ^PGobject [v]
  (doto (PGobject.) (.setType "jsonb") (.setValue (json/generate-string v))))

(defn- key-match
  "SQL that matches the row whose key a ?::jsonb parameter holds."
  [{:keys [name key]}]
  (format "(%s) = (SELECT %s FROM jsonb_populate_record(null::%s, ?::jsonb) k)"
    (str/join ", " (map #(str "t." %) key))
    (str/join ", " (map #(str "k." %) key))
    name))

;; ── Reading rows (2.2, 2.3.1) ──────────────────────────────────────

(defn- execute-planned-for-values!
  "`jdbc/execute!`, but PostgreSQL plans the statement for these parameters on
   each run. By default PgJDBC keeps a statement after 5 runs, and PostgreSQL
   then stops looking at the values. It does not see how wide a usn window is.
   A page of a full download then read every row that was left, and took 133 ms
   and not 10 ms at 105214 rows. The plan costs about 0.4 ms."
  [conn sql-params opts]
  (jdbc/on-connection [c conn]
    (with-open [statement (jdbc/prepare c sql-params)]
      (.setPrepareThreshold ^PGStatement (.unwrap statement PGStatement) 0)
      (jdbc/execute! statement nil opts))))

(defn read-rows
  "Wire rows of `table` that `where` selects, with `t` as the table alias.
   With `:limit`, only the first `limit` of them in key order. The subquery
   picks those rows before the outer query builds any JSON. In one query,
   PostgreSQL builds the JSON of every selected row before the sort.
   With `:plan-for-values?`, PostgreSQL plans the query for these `params`. Use
   it when the best plan depends on them.
   With `:delete-marks?`, a row also has the marks of a delete that the user can
   undo (`schema/delete-mark-columns`). Only the server sends them.
   Pre:  `params` bind the placeholders in `where`.
   Post: each row's `r` holds only `:sent` columns and those marks; `b` maps each
         blob column that holds a value to {}."
  ([conn table where params] (read-rows conn table where params {}))
  ([conn table where params {:keys [limit plan-for-values? delete-marks?]}]
   (let [{:keys [name key sent-cols blob]} (table-meta conn table)
         cols (cond-> sent-cols delete-marks? (into (schema/delete-mark-columns table)))
         flags (for [[c _] blob] (format ", (t.%s IS NOT NULL) AS has_%s" c c))
         by-key (str " ORDER BY " (str/join ", " (map #(str "t." %) key)))
         selected (str name " t WHERE " where)
         from (if limit
                (str "(SELECT t.* FROM " selected by-key " LIMIT " (long limit) ") t" by-key)
                selected)
         sql (format "SELECT %s::text AS r%s FROM %s" (row-json cols) (apply str flags) from)
         execute! (if plan-for-values? execute-planned-for-values! jdbc/execute!)]
     (mapv (fn [rec]
             (let [r (json/parse-string (:r rec))]
               {"t" name
                "k" (select-keys r key)
                "r" r
                "b" (into {} (for [[c _] blob :when (get rec (keyword (str "has_" c)))] [c {}]))}))
       (execute! conn (into [sql] params) {:builder-fn rs/as-unqualified-lower-maps})))))

(defn read-row
  "The wire row for one key, or nil. `opts` are those of `read-rows`."
  ([conn table key-map] (read-row conn table key-map {}))
  ([conn table key-map opts]
   (let [meta (table-meta conn table)]
     (first (read-rows conn table (key-match meta) [(->json key-map)] opts)))))

;; ── Apply transaction ──────────────────────────────────────────────

(defn with-apply-tx
  "Run `(f tx)` in one transaction with the sync bypass on (1.5).
   Post: every write `f` makes keeps the payload's usn and mtime on a desktop,
         and its mtime on the server. Nothing outside `f` sees the bypass,
         because the setting is transaction-local. Every document summary
         that `f`'s writes affect is refreshed once, before the commit
         (`freememo_summaries_affected` in `freememo.db`)."
  [ds f]
  (jdbc/with-transaction [tx ds]
    (jdbc/execute! tx ["SELECT set_config('freememo.sync_apply', 'on', true)"])
    (let [result (f tx)]
      (jdbc/execute! tx ["SELECT freememo_flush_deferred_summaries()"])
      result)))

;; ── Ownership (2.10) ───────────────────────────────────────────────

(defn- owner-of [tx table key-map]
  (:owner (jdbc/execute-one! tx ["SELECT freememo_sync_owner(?, ?::jsonb) AS owner"
                                 (name table) (->json key-map)]
            {:builder-fn rs/as-unqualified-lower-maps})))

(defn- foreign-parent
  "The first FK column of `r` that names a row another account owns, or nil.
   A parent that does not exist yet is not foreign: the FK decides that one."
  [tx user-id table r]
  (some (fn [[col space]]
          (let [v (get r (name col))]
            (when (and (some? v) (contains? synced-by-name (name space)))
              (let [owner (owner-of tx space {"id" v})]
                (when (and owner (not= (long owner) (long user-id))) (name col))))))
    (import/fk-columns table)))

(defn- id-in-blocks? [tx user-id id]
  (some? (jdbc/execute-one! tx ["SELECT 1 FROM id_blocks
                                 WHERE user_id = ? AND ? >= block_start AND ? < block_end"
                                user-id id id])))

(defn- grave-of [tx table key-map]
  (jdbc/execute-one! tx ["SELECT usn, user_id FROM sync_graves
                          WHERE table_name = ? AND row_key = ?::jsonb"
                         (name table) (->json key-map)]
    {:builder-fn rs/as-unqualified-lower-maps}))

(defn- server-refusal
  "Why the server must not apply this row, or nil (2.4.2, 2.10).
   The client applied each grave before `:graves-to`. So a row that it still has
   came back after that delete, as with an undo.
   Pre: `existing` is the row this key names on the server, or nil."
  [tx {:keys [user-id graves-to]} meta key-map r existing]
  (let [grave (grave-of tx (:table meta) key-map)
        id (get key-map "id")
        row-user (get r "user_id")]
    (cond
      (and grave (>= (:usn grave) graves-to)) "deleted-elsewhere"
      (and existing (not= (long (:owner existing -1)) (long user-id))) "not-yours"
      (and row-user (not= (long row-user) (long user-id))) "not-yours"
      (and (nil? existing) (= ["id"] (:key meta)) (number? id)
           (if (>= id schema/client-id-floor)
             (not (id-in-blocks? tx user-id id))
             (not (and grave (= (:user_id grave) user-id)))))
      "unknown-id"
      :else (when-let [col (foreign-parent tx user-id (:table meta) r)]
              (str "not-yours:" col)))))

;; ── Reference rewriting (2.9.1) ────────────────────────────────────

(defn- rewrite-payload
  "`r` with every reference to a merged id rewritten through `remaps`,
   `{space {from to}}`. Covers FK columns, media URLs in HTML, and the media
   ids inside score geometry, the places account import rewrites."
  [r table remaps]
  (if (empty? remaps)
    r
    (let [media-map (get remaps :media {})
          r (reduce (fn [r [col space]]
                      (let [c (name col) v (get r c)]
                        (if-let [to (and (some? v) (get-in remaps [space v]))]
                          (assoc r c to)
                          r)))
              r (import/fk-columns table))]
      (if (empty? media-map)
        r
        (as-> r r
          (reduce (fn [r col] (update r (name col) import/rewrite-media-urls media-map))
            r (filter #(contains? r (name %)) (import/html-columns table)))
          (reduce (fn [r col]
                    (update r (name col)
                      #(walk/postwalk (fn [x] (if (string? x) (import/rewrite-media-urls x media-map) x)) %)))
            r (filter #(contains? r (name %)) (import/jsonb-html-columns table)))
          (if (and (#{:score_groups :card_versions} table) (map? (get r "geometry")))
            (update r "geometry"
              #(walk/stringify-keys (import/remap-score-geometry (walk/keywordize-keys %) media-map)))
            r))))))

(defn- point-local-references!
  "Desktop: point every local reference to `from` at `to`, in `space` (a
   table keyword): FK columns, media URLs and score geometry."
  [tx space from to]
  (doseq [[table cols] import/fk-columns
          [col s] cols
          :when (= s space)
          :when (contains? synced-by-name (name table))]
    (jdbc/execute! tx [(format "UPDATE %s SET %s = ? WHERE %s = ?" (name table) (name col) (name col))
                       to from]))
  (when (= space :media)
    (let [pattern (str "/api/media/" from "(?![0-9])")
          replacement (str "/api/media/" to)]
      (doseq [[table cols] import/html-columns col cols]
        (jdbc/execute! tx [(format "UPDATE %s SET %s = regexp_replace(%s, ?, ?, 'g') WHERE %s ~ ?"
                             (name table) (name col) (name col) (name col))
                           pattern replacement pattern]))
      (doseq [[table cols] (assoc import/jsonb-html-columns :score_groups [:geometry]
                             :card_versions (conj (vec (import/jsonb-html-columns :card_versions)) :geometry))
              col cols
              :let [geometry? (= :geometry col)
                    pat (if geometry? (str "\"media-id\": " from "(?![0-9])") pattern)
                    rep (if geometry? (str "\"media-id\": " to) replacement)]]
        (jdbc/execute! tx [(format "UPDATE %s SET %s = regexp_replace(%s::text, ?, ?, 'g')::jsonb
                                    WHERE %s::text ~ ?" (name table) (name col) (name col) (name col))
                           pat rep pat])))))

(defn rewrite-local-references!
  "Desktop: point every local reference to `from` at `to`, in `space` (a
   table keyword), then delete the `from` row without a grave or a conflict.
   Pre:  `tx` is an apply transaction, so the rewrites keep each row's usn.
   Post: no FK column, media URL or score geometry names `from`."
  [tx space from to]
  (point-local-references! tx space from to)
  (jdbc/execute! tx [(format "UPDATE %s SET usn = 0 WHERE id = ?" (name space)) from])
  (jdbc/execute! tx [(format "DELETE FROM %s WHERE id = ?" (name space)) from]))

;; ── Upsert ─────────────────────────────────────────────────────────

(defn- incoming-wins-sql
  "When an incoming column value replaces the stored one (D4, class 2).
   Server: the client had seen the stored row (t.usn < base), or the incoming
   write is newer. Desktop: the stored row is not a pending local edit, or the
   incoming write is newer. Judging \"seen\" by usn first keeps a sequential
   edit from losing to a device clock that runs behind.
   `str` writes the usn, not `%d`, which writes the digits of the JVM default
   locale (plans/jvm-locale-pin.md)."
  [peer base-usn]
  (case peer
    :server (str "(t.usn < " (long base-usn) " OR EXCLUDED.mtime > t.mtime)")
    :desktop "(t.usn <> -1 OR EXCLUDED.mtime > t.mtime)"))

(defn- concurrent-sql
  "Whether the stored row changed concurrently with this payload.
   Server: its usn is at or past the client's checkpoint. Desktop: it is a
   pending local edit. `str` writes the usn, as in `incoming-wins-sql`."
  [peer base-usn]
  (case peer
    :server (str "(t.usn >= " (long base-usn) ")")
    :desktop "(t.usn = -1)"))

(defn schedule-refusal
  "Check a schedule snapshot on either peer before it can replace Learn state.
   The server also checks the source owner via the root_topic_id FK."
  [user-id stored incoming]
  (cond
    (or (not= user-id (get incoming "user_id"))
        (and stored (not= user-id (get stored "user_id")))) "not-yours"
    (and stored (not= (get stored "root_topic_id") (get incoming "root_topic_id")))
    "invalid:schedule-source"
    (and (contains? incoming "chapter_name") stored
         (not= (some? (get stored "chapter_name")) (some? (get incoming "chapter_name"))))
    "invalid:schedule-kind"
    (if (some? (get incoming "chapter_name"))
      (not-every? #(contains? incoming %) schema/chapter-review-columns)
      (some #(some? (get incoming %)) schema/chapter-review-columns))
    "invalid:chapter-state"
    (when-let [history (get incoming "chapter_history")]
      (not (import/chapter-history? history)))
    "invalid:chapter-history"))

(defn merge-schedule
  "Merge two wire records for the same locked schedule. Plan fields follow
   normal row ordering. Learn follows the latest action independently."
  [stored incoming incoming-wins?]
  (let [plan (if incoming-wins? (merge stored incoming) stored)
        events #(or (some-> (get % "chapter_history") json/parse-string-strict) [])
        a (events stored)
        b (events incoming)
        ;; A longer shared history wins even when a device clock ran behind.
        prefix? (fn [x y] (and (<= (count x) (count y)) (= x (subvec y 0 (count x)))))
        state #(merge plan (select-keys % schema/chapter-review-columns))]
    (cond
      (= a b) plan
      (prefix? a b) (state incoming)
      (prefix? b a) (state stored)
      ;; Both peers acted offline. Preserve both trails, counting their
      ;; shared events once. A timestamp tie must resolve alike on both peers.
      :else
      (let [event-key (fn [e] [(get e "event_at") (pr-str (into (sorted-map) e))])
            history (sort-by event-key (distinct (concat a b)))
            latest (if (pos? (compare (event-key (peek b)) (event-key (peek a)))) incoming stored)]
        (assoc (state latest) "chapter_history" (json/generate-string history))))))

(defn- later-sql
  "Whether the incoming row has the later time in the column `clock`."
  [clock]
  (format "(EXCLUDED.%s IS NOT NULL AND (t.%s IS NULL OR EXCLUDED.%s > t.%s))" clock clock clock clock))

(defn- set-clause [meta peer base-usn col]
  (let [{:keys [schedule watermark anki]} meta]
    (cond
      ;; Desktop: a pending local row stays pending, so whatever survived of
      ;; it uploads next sync. Re-uploading a merged row is safe: the server
      ;; merges it again.
      (= col "usn") (if (= peer :desktop)
                      "usn = CASE WHEN t.usn = -1 THEN -1 ELSE EXCLUDED.usn END"
                      "usn = t.usn")
      (= col "mtime") "mtime = GREATEST(t.mtime, EXCLUDED.mtime)"
      (:merged-schedule? meta) (format "%s = EXCLUDED.%s" col col)
      (watermark col) (format "%s = GREATEST(t.%s, EXCLUDED.%s)" col col col)
      (and schedule ((:columns schedule) col))
      (format "%s = CASE WHEN %s THEN EXCLUDED.%s ELSE t.%s END"
        col (later-sql (:clock schedule)) col col)
      (and anki ((:columns anki) col))
      (format "%s = CASE WHEN NOT %s OR %s THEN EXCLUDED.%s ELSE t.%s END"
        col (concurrent-sql peer base-usn) (later-sql (:clock anki)) col col)
      :else (format "%s = CASE WHEN %s THEN EXCLUDED.%s ELSE t.%s END"
              col (incoming-wins-sql peer base-usn) col col))))

(defn- upsert-sql
  "INSERT … ON CONFLICT for one payload. Only the payload's columns are named
   (2.4.3), so a column this build does not send keeps the receiver's value."
  [meta cols blob-cols peer base-usn]
  (let [{:keys [name key blob class place]} meta
        insert-cols (concat cols blob-cols)
        exprs (concat (map #(str "r." %) cols)
                (map #(if (= :large-object (blob %)) "?::oid" "?::bytea") blob-cols))
        update-cols (if (= 1 class)
                      (when place (filter (into place ["usn" "mtime"]) insert-cols))
                      (remove (set key) insert-cols))
        lo-col (some (fn [[c kind]] (when (= kind :large-object) c)) blob)]
    (str "INSERT INTO " name " AS t (" (str/join ", " insert-cols) ") "
      "SELECT " (str/join ", " exprs) " FROM jsonb_populate_record(null::" name ", ?::jsonb) r "
      "ON CONFLICT (" (str/join ", " key) ") "
      (if (empty? update-cols)
        "DO NOTHING"
        (str "DO UPDATE SET " (str/join ", " (map #(set-clause meta peer base-usn %) update-cols))))
      " RETURNING " (if lo-col (str "t." lo-col " AS lo_oid") "1 AS ok"))))

(defn- existing-row
  "The stored row for `key-map`, locked FOR UPDATE, with what the merge needs:
   its owner (server), whether it changed concurrently with this payload, and
   whether the payload is newer. nil when no row holds the key."
  [tx ctx meta key-map r]
  (let [{:keys [peer]} ctx
        {:keys [name sent-cols blob]} meta
        lo-col (some (fn [[c kind]] (when (= kind :large-object) c)) blob)
        size-col (get {:topic_files "file_size" :topic_videos "byte_size" :topic_epubs "byte_size"}
                   (:table meta))
        server? (= peer :server)
        sql (format "SELECT %s AS owner, %s AS concurrent,
                            (?::timestamptz > t.mtime) AS incoming_newer,
                            %s::text AS r%s%s
                     FROM %s t WHERE %s FOR UPDATE"
              (if server? (format "freememo_sync_owner('%s', ?::jsonb)" name) "NULL::bigint")
              (concurrent-sql peer (:base-usn ctx))
              (row-json sent-cols)
              (if lo-col (str ", t." lo-col " AS old_oid") "")
              (if size-col (str ", t." size-col " AS old_size") "")
              name (key-match meta))
        params (concat (when server? [(->json key-map)])
                 [(get r "mtime" "1970-01-01T00:00:00Z")]
                 [(->json key-map)])]
    (some-> (jdbc/execute-one! tx (into [sql] params) {:builder-fn rs/as-unqualified-lower-maps})
      (update :r json/parse-string))))

(defn- incoming-wins?
  "The answer of `incoming-wins-sql` for the row that `existing-row` read."
  [existing]
  (or (not (:concurrent existing)) (:incoming_newer existing)))

;; ── History (D4: the loser goes to history) ────────────────────────

(def card-text-columns
  "The columns of a card that hold what the user wrote."
  ["question" "answer" "cloze" "overlapping" "io_fields"])

(def ^:private history
  "How to write the loser of a merge to its history table. On a desktop the row is
   a new local one, so it is pending (usn -1) and the next sync sends it. The
   server stamps its own usn."
  {:flashcards {:columns card-text-columns
                :table :card_versions
                ;; The loser can name a document that the card is no longer in.
                :sql "INSERT INTO card_versions (root_topic_id, scope_type, scope_id, kind, question,
                                                 answer, cloze, overlapping, io_fields, usn)
                      SELECT f.root_topic_id, 'card', r.id, r.kind, r.question, r.answer,
                             r.cloze, r.overlapping, r.io_fields, -1
                      FROM jsonb_populate_record(null::flashcards, ?::jsonb) r
                      JOIN flashcards f ON f.id = r.id
                      WHERE NOT EXISTS (
                        SELECT 1 FROM card_versions v WHERE v.scope_type = 'card' AND v.scope_id = r.id
                          AND (v.question, v.answer, v.cloze, v.overlapping, v.io_fields)
                              IS NOT DISTINCT FROM (r.question, r.answer, r.cloze, r.overlapping, r.io_fields))
                      RETURNING id"}
   :topics {:columns ["title" "content"]
            :table :topic_versions
            :sql "INSERT INTO topic_versions (topic_id, title, content, usn)
                  SELECT r.id, r.title, r.content, -1
                  FROM jsonb_populate_record(null::topics, ?::jsonb) r
                  WHERE NOT EXISTS (
                    SELECT 1 FROM topic_versions v WHERE v.topic_id = r.id
                      AND (v.title, v.content) IS NOT DISTINCT FROM (r.title, r.content))
                  RETURNING id"}})

(defn- save-loser!
  "When two peers edited the same row's content concurrently, write the losing
   rendition to its history table. Returns the history row's key, or nil. A
   rendition that is there already is not written again: a client that stopped
   sends the same row again.
   Pre: `existing` was concurrent (its :concurrent flag is true)."
  [tx table existing incoming]
  (when-let [{:keys [columns sql] hist :table} (history table)]
    (let [stored (:r existing)
          merged (merge stored incoming)
          content #(select-keys % columns)]
      (when (not= (content stored) (content merged))
        (let [loser (if (:incoming_newer existing) stored merged)
              id (:id (jdbc/execute-one! tx [sql (->json loser)] {:builder-fn rs/as-unqualified-lower-maps}))]
          [hist {"id" id}])))))

(defn replace-card-text!
  "Write the text of the card row `r` into the card that is here with its id. The text
   that this card had goes to its history. A column that `r` does not have stays. This is
   an edit of the user, so `tx` is not an apply transaction.
   Post: true, or nil with nothing written when no such card is here."
  [tx r]
  (let [id (get r "id")
        present (filterv #(contains? r %) card-text-columns)
        text #(select-keys % present)
        columns (str/join ", " present)]
    (when-let [{stored "r"} (read-row tx :flashcards {"id" id})]
      (when (not= (text stored) (text r))
        (jdbc/execute-one! tx [(get-in history [:flashcards :sql]) (->json stored)])
        (jdbc/execute-one! tx [(format "UPDATE flashcards SET (%s) = (SELECT %s FROM jsonb_populate_record(null::flashcards, ?::jsonb)),
                                               updated_at = now() WHERE id = ?" columns columns)
                               (->json (text r)) id])
        (db/restamp-card-digests! tx [id]))
      true)))

;; ── Blobs (2.7) ────────────────────────────────────────────────────

(defn- blob-values
  "For each blob column the row carries, the SQL parameter: bytes for bytea,
   a new large object's OID for an OID column. Returns [cols values new-oids],
   or {:missing col} when a named blob has no file."
  [^Connection tx ctx meta row]
  (reduce (fn [[cols vals oids] [col _]]
            (let [kind (get-in meta [:blob col])
                  file ((:blob-file ctx) row col)]
              (cond
                (nil? file) (reduced {:missing col})
                (= kind :bytea) [(conj cols col) (conj vals (Files/readAllBytes (.toPath ^java.io.File file))) oids]
                :else (let [oid (lo/create! tx)]
                        (lo/write-file! tx oid file)
                        [(conj cols col) (conj vals oid) (conj oids oid)]))))
    [[] [] []]
    (get row "b")))

(def ^:private size-columns
  {:topic_files "file_size" :topic_videos "byte_size" :topic_epubs "byte_size"})

(defn- reserve-storage!
  "Server: charge the account's storage for bytes this row adds (CLAUDE.md,
   usage_bytes counts topic_files, topic_videos and topic_epubs). A row that loses
   the merge adds none. Throws the quota error when the account is full."
  [tx user-id table r existing]
  (when-let [col (and (incoming-wins? existing) (size-columns table))]
    (let [new-size (or (get r col) 0)
          delta (- new-size (or (:old_size existing) 0))]
      (cond
        (pos? delta) (quota/reserve-bytes! tx user-id delta)
        (neg? delta) (jdbc/execute! tx ["UPDATE users SET usage_bytes = GREATEST(0, usage_bytes + ?)
                                         WHERE id = ?" delta user-id])))))

;; ── One row ────────────────────────────────────────────────────────

(defn- reject [state row reason]
  (update state :rejected conj {"t" (get row "t") "k" (get row "k") "r" (get row "r") "reason" reason}))

(def ^:private natural-keys
  "Class 4 (1.6): the columns a second row may not repeat."
  {:media ["user_id" "sha256"] :kg_predicates ["user_id" "slug"]})

(defn- natural-key-holder [tx table r]
  (let [cols (natural-keys table)]
    (:id (jdbc/execute-one! tx
           (into [(format "SELECT id FROM %s WHERE %s" (name table)
                    (str/join " AND " (map #(str % " = ?") cols)))]
             (map #(get r %) cols))
           {:builder-fn rs/as-unqualified-lower-maps}))))

(defn- remint-mask-ordinal!
  "Class 5: give a flashcard a fresh ordinal from its group's watermark."
  [tx group-id]
  (:o (jdbc/execute-one! tx ["UPDATE occlusion_groups SET next_ordinal = next_ordinal + 1
                              WHERE id = ? RETURNING next_ordinal - 1 AS o" group-id]
        {:builder-fn rs/as-unqualified-lower-maps})))

(def ^:private waits
  "The answers of `apply-row!` for a row that a later pass can apply, each with the
   reason of the refusal when no pass did.
   - ::retry: a parent is not here yet.
   - ::parent-inside: the new parent is still inside the topic. In a change of places,
     the row that takes it out comes later. An older client keeps a row that is refused
     for an `invalid:` reason, and it deletes the row for most other reasons."
  {::retry "parent-deleted"
   ::parent-inside "invalid:parent-inside"})

(def waiting-reasons
  "The reasons of a refusal that a later batch or a later page can undo."
  (set (vals waits)))

(defn- wait-for
  "Which of `waits` the error `e` of a write is, or nil."
  [^PSQLException e]
  (get {"23503" ::retry db/topic-loop-sqlstate ::parent-inside} (.getSQLState e)))

(declare apply-row! finish!)

(defn- part-to-apply
  "How much of a row this peer takes: :all, :place or :nothing.
   The ordinary upload and download are always :all. The early ones (2.3, step 2)
   come before the topic graves of the sender, and they have `:deleting`.
   - A row that did not change here since the last sync goes whole. With only its
     place, the ordinary upload that follows would find a row that changed.
   - A row that changed here gives only its place. The ordinary upload decides
     about its text.
   - A row that is new here has no old place. Only a topic can be the new place of
     another row, so it comes now, with its source."
  [{:keys [deleting]} table existing]
  (cond
    (nil? deleting) :all
    (nil? existing) (if (#{:sources :topics} table) :all :nothing)
    (:concurrent existing) :place
    :else :all))

(defn- apply-place!
  "Give the stored row `existing` the place that `r` names, and change nothing
   else. The newer write wins, as for any column. The new place also wins when the
   old one is a topic in `:deleting`, because the row would go with that topic.
   A topic with no owner also gets the owner that `r` names, because a document
   needs one (`db/set-topic-parent!`). Its cards go with it, because the sender does not
   send a card that did not change there.
   Post: the next state, or one of `waits`. The row keeps its `mtime`, so
         the ordinary upload that follows still finds the newer text."
  [^Connection tx {:keys [deleting]} state row {:keys [table name place] :as meta} key-map r existing]
  (let [cols (filter #(contains? r %) place)
        stored (:r existing)
        wins? (or (incoming-wins? existing) (some #(contains? deleting (get stored %)) cols))]
    (if (or (not wins?) (= (select-keys stored cols) (select-keys r cols)))
      state
      (let [sp (.setSavepoint tx)]
        (try
          (jdbc/execute! tx [(format "UPDATE %s t SET %s FROM jsonb_populate_record(null::%s, ?::jsonb) p WHERE %s"
                               name
                               (str/join ", " (cond-> (map #(str % " = p." %) cols)
                                                (= :topics table) (conj "user_id = COALESCE(t.user_id, p.user_id)")))
                               name (key-match meta))
                             (->json r) (->json key-map)])
          (let [cards (if (= :topics table) (db/reroot-cards! tx [(get key-map "id")]) 0)]
            (.releaseSavepoint tx sp)
            (cond-> (-> state (update :applied inc) (update :touched conj table))
              (pos? cards) (update :touched conj :flashcards :card_versions)))
          (catch PSQLException e
            (.rollback tx sp)
            (or (wait-for e)
              (reject state row (str "invalid:" (.getSQLState e) ":" (.getMessage e))))))))))

(defn- keep-place
  "`r`, but with the place that the stored topic `existing` has here (2.4.5). When
   that place is in `:deleting`, the topic would go with it, so it gets the top level.
   A topic at the top level needs an owner (`db/set-topic-parent!`)."
  [{:keys [user-id deleting]} r existing]
  (let [old (get-in existing [:r "parent_id"])
        place (when-not (contains? deleting old) old)]
    (cond-> (assoc r "parent_id" place)
      (nil? place) (assoc "user_id" user-id))))

(defn- on-unique-violation
  "A unique constraint other than the key refused the row."
  [tx ctx state row r ^PSQLException e]
  (let [table (synced-table (get row "t"))
        constraint (some-> e .getServerErrorMessage .getConstraint)
        incoming-id (get r "id")]
    (cond
      ;; Class 4: the same natural key under a second id.
      (natural-keys table)
      (let [holder (natural-key-holder tx table r)]
        (cond
          (or (nil? holder) (= holder incoming-id)) (reject state row (str "duplicate:" constraint))
          (= :server (:peer ctx))
          (-> state (assoc-in [:remaps table incoming-id] holder) (update :applied inc))
          :else
          ;; Desktop: the server's row wins, and the local duplicate merges into it.
          (do (rewrite-local-references! tx table holder incoming-id)
              (apply-row! tx ctx (update state :touched conj table) row))))

      ;; Class 5: two peers drew the same mask ordinal.
      (and (= "uq_flashcards_mask_ordinal" constraint) (get r "occlusion_group_id"))
      (if (= :server (:peer ctx))
        (let [o (remint-mask-ordinal! tx (get r "occlusion_group_id"))]
          (apply-row! tx ctx
            (update state :corrections conj [:occlusion_groups {"id" (get r "occlusion_group_id")}])
            (-> row (assoc-in ["r" "mask_ordinal"] o) (assoc ::reminted true))))
        ;; Desktop: the server's card keeps its ordinal. The local card moves.
        (let [local (:id (jdbc/execute-one! tx ["SELECT id FROM flashcards
                                                 WHERE occlusion_group_id = ? AND mask_ordinal = ?"
                                                (get r "occlusion_group_id") (get r "mask_ordinal")]
                           {:builder-fn rs/as-unqualified-lower-maps}))
              o (remint-mask-ordinal! tx (get r "occlusion_group_id"))]
          (jdbc/execute! tx ["UPDATE flashcards SET mask_ordinal = ? WHERE id = ?" o local])
          (apply-row! tx ctx state row)))

      :else (reject state row (str "duplicate:" constraint)))))

(defn- apply-row!
  "Apply one wire row. Returns the next state, or one of `waits` when a later pass
   may apply the row (2.4)."
  [^Connection tx {:keys [peer user-id base-usn] :as ctx} state row]
  (if-let [table (synced-table (get row "t"))]
    (let [meta (table-meta tx table)
          r (-> (get row "r") (rewrite-payload table (:remaps state)) (select-keys (:sent meta)))
          key-map (select-keys r (:key meta))]
      (if (not= (count key-map) (count (:key meta)))
        (reject state row "invalid:key")
        (let [existing (existing-row tx ctx meta key-map r)
              r (if (::keep-place row) (keep-place ctx r existing) r)
              refusal (or (when (= peer :server) (server-refusal tx ctx meta key-map r existing))
                          (when (= table :study_schedules)
                            (schedule-refusal user-id (:r existing) r)))]
          (case (if refusal :refused (part-to-apply ctx table existing))
            :refused (reject state row refusal)
            :nothing state
            :place (apply-place! tx ctx state row meta key-map r existing)
            :all
            (let [sp (.setSavepoint tx)]
              (try
                (let [;; existing-row holds FOR UPDATE through the upsert. Keep
                      ;; the incoming sync stamps for the normal usn/mtime rules.
                      schedule? (and existing (= table :study_schedules))
                      original r
                      meta (cond-> meta schedule? (assoc :merged-schedule? true))
                      r (if schedule?
                          (merge (merge-schedule (:r existing) r
                                   (incoming-wins? existing))
                            (select-keys r ["mtime" "usn"]))
                          r)
                      blobs (blob-values tx ctx meta row)]
                  (if (:missing blobs)
                    (do (.rollback tx sp) (reject state row (str "invalid:blob-missing:" (:missing blobs))))
                    (let [[blob-cols blob-vals new-oids] blobs
                          cols (vec (remove (set blob-cols) (keys r)))
                          _ (when (= peer :server) (reserve-storage! tx user-id table r existing))
                          result (jdbc/execute-one! tx
                                   (-> [(upsert-sql meta cols blob-cols peer base-usn)]
                                     (into blob-vals) (conj (->json r)))
                                   {:builder-fn rs/as-unqualified-lower-maps})
                          final-oid (:lo_oid result)]
                      ;; A large object that lost its slot is garbage now.
                      (when (and (:old_oid existing) (not= (:old_oid existing) final-oid))
                        (lo/unlink! tx (:old_oid existing)))
                      (doseq [oid new-oids :when (not= oid final-oid)] (lo/unlink! tx oid))
                      ;; The loser's history row is written inside the
                      ;; savepoint, so the row and its history commit together
                      ;; or not at all. Released first, a failure here rolled
                      ;; back to a released savepoint, and the driver's
                      ;; "Cannot reference a savepoint after it has been
                      ;; released" replaced the real error.
                      (let [loser (when (:concurrent existing) (save-loser! tx table existing r))]
                        (.releaseSavepoint tx sp)
                        (cond-> (-> state (update :applied inc) (update :touched conj table))
                          (= table :flashcards) (update :restamp conj (get r "id"))
                          (= table :card_versions) (update :versions conj (get r "id"))
                          loser (update :corrections conj loser)
                          (or (not= original r) (:concurrent existing) (::reminted row) (::keep-place row)
                            (seq (:remaps state)))
                          (update :corrections conj [table key-map]))))))
                (catch PSQLException e
                  (.rollback tx sp)
                  (or (wait-for e)
                    (if (= "23505" (.getSQLState e))
                      (on-unique-violation tx ctx state row r e)
                      (reject state row (str "invalid:" (.getSQLState e) ":" (.getMessage e))))))
                (catch clojure.lang.ExceptionInfo e
                  (.rollback tx sp)
                  (if (quota/quota-error? (ex-data e))
                    (reject state row "storage-quota")
                    (throw e)))))))))
    (reject state row "invalid:table")))

;; ── Batches ────────────────────────────────────────────────────────

(def empty-result
  {:applied 0 :rejected [] :corrections #{} :remaps {} :touched #{} :restamp #{} :versions #{} :kept []})

(defn- inside?
  "True for a `[row reason]` whose new parent is inside the topic."
  [[_ reason]]
  (= reason (::parent-inside waits)))

(defn apply-rows!
  "Apply wire `rows` in FK order (2.4), with retry passes for parents that
   arrive later in the same batch, such as a forked chat's message, and for a
   change of places (2.4.5). With `:keep-place?`, a topic whose new parent is still
   inside it then keeps the place that it has here, and the rest of its row applies.
   Pre:  `tx` is from `with-apply-tx`.
   Post: every row is applied, merged, or in `:rejected` with a reason. A row
         that no pass applied has its reason from `waits` (2.4.4).
         `:corrections` lists the keys whose stored state differs from what
         the sender holds; `:remaps` lists class 4 merges, `{table {from to}}`.
         `:kept` has the rows that kept their place here."
  [tx {:keys [peer user-id keep-place?] :as ctx} rows]
  ;; A move of the user at the same moment does not see these rows (2.4.5).
  (when (some #(= "topics" (get % "t")) rows)
    (db/lock-topic-tree! tx user-id))
  (loop [pending (sort-by #(table-rank (synced-table (get % "t")) -1) rows)
         state empty-result]
    (let [{:keys [state retry]}
          (reduce (fn [{:keys [state retry]} row]
                    (let [next-state (apply-row! tx ctx state row)]
                      (if-let [reason (and (keyword? next-state) (waits next-state))]
                        {:state state :retry (conj retry [row reason])}
                        {:state next-state :retry retry})))
            {:state state :retry []}
            pending)]
      (cond
        (empty? retry) (finish! tx ctx state rows)
        (< (count retry) (count pending)) (recur (map first retry) state)
        ;; No row can move out of the way now, so this is a real loop.
        (and keep-place? (some inside? retry))
        (do (tel/log! {:level :info :id ::kept-place
                       :data {:peer peer :user-id user-id
                              :topics (mapv #(get-in % [0 "k" "id"]) (filter inside? retry))}}
              "Topics kept their old place, because their new parent is inside them")
            (recur (map (fn [[row _ :as waiting]] (cond-> row (inside? waiting) (assoc ::keep-place true))) retry)
              (update state :kept into (map first) (filter inside? retry))))
        :else (finish! tx ctx (reduce (fn [state [row reason]] (reject state row reason)) state retry) rows)))))

(defn- correct-roots!
  "Point the uploaded cards, and the uploaded versions of cards, at the document that
   their topic is in here. The desktop names the document of the topic there. When the
   move of that topic lost the merge, or made a loop (2.4.5), the topic is still in its
   old document. Each row that names a document goes when that document goes.
   Pre:  the topics of this upload are final, because the client sends them first. The
         cards of a version come before the version, for the same reason.
   Post: each row that changed is in `:corrections`."
  [tx {:keys [restamp versions] :as state}]
  (let [correct! (fn [state table ids sql]
                   (if (empty? ids)
                     state
                     (update state :corrections into (map (fn [{:keys [id]}] [table {"id" id}]))
                       (jdbc/execute! tx [sql (long-array ids)] {:builder-fn rs/as-unqualified-lower-maps}))))]
    (-> state
      (correct! :flashcards restamp
        "UPDATE flashcards f SET root_topic_id = root.id
         FROM topics root
         WHERE f.id = ANY(?) AND root.id = freememo_root_topic_id(f.topic_id)
           AND root.user_id IS NOT NULL AND f.root_topic_id IS DISTINCT FROM root.id
         RETURNING f.id")
      (correct! :card_versions versions
        "UPDATE card_versions v SET root_topic_id = f.root_topic_id
         FROM flashcards f
         WHERE v.id = ANY(?) AND v.root_topic_id <> f.root_topic_id
           AND ((v.scope_type = 'card' AND f.id = v.scope_id)
             OR (v.scope_type = 'occlusion_group' AND f.occlusion_group_id = v.scope_id)
             OR (v.scope_type = 'score_group' AND f.score_group_id = v.scope_id))
         RETURNING v.id"))))

(defn- returned-keys
  "The keys of the rows that `db/keep-topics-that-moved-out!` wrote: the topics, their
   cards and the versions of those cards. The groups of the cards come too. No other peer
   counts or downloads a group while no card names it."
  [tx {:keys [topics cards]}]
  (let [ids (long-array cards)
        rows (jdbc/execute! tx
               ["WITH cards AS (SELECT id, occlusion_group_id, score_group_id FROM flashcards WHERE id = ANY(?)),
                      scopes AS (
                        SELECT 'flashcards' AS t, 'card' AS scope_type, id AS scope_id FROM cards
                        UNION SELECT 'occlusion_groups', 'occlusion_group', occlusion_group_id FROM cards
                        UNION SELECT 'score_groups', 'score_group', score_group_id FROM cards)
                 SELECT t, scope_id AS id FROM scopes WHERE scope_id IS NOT NULL
                 UNION ALL
                 SELECT 'card_versions', v.id FROM card_versions v JOIN scopes USING (scope_type, scope_id)" ids]
               {:builder-fn rs/as-unqualified-lower-maps})]
    (into (mapv (fn [id] [:topics {"id" id}]) topics)
      (map (fn [{:keys [t id]}] [(keyword t) {"id" id}]))
      rows)))

(defn- keep-moved-out!
  "Keep the topics of the batch `rows` that moved out of a deleted document (2.3).
   Post: each row that this wrote is in `:returned`. On the server it is also in
         `:corrections`. The next download of the sender leaves out what its own upload
         wrote, so it gets them only there."
  [tx {:keys [peer user-id]} state rows]
  (let [topic-ids (into [] (comp (filter #(= "topics" (get % "t"))) (map #(get-in % ["r" "id"])) (filter int?)) rows)
        kept (when (seq topic-ids) (db/keep-topics-that-moved-out! tx user-id topic-ids))]
    (if (empty? (:topics kept))
      state
      (let [returned (returned-keys tx kept)]
        (cond-> (-> state
                  (assoc :returned (set returned))
                  (update :touched conj :topics :flashcards :card_versions))
          (= peer :server) (update :corrections into returned))))))

(defn- name-deletes
  "The batch `rows` can put work into a document that the user deleted, and the next download
   of the sender leaves out what its own upload wrote. So the sender gets the marks of the
   delete here (ticket 31 of the browser app).
   Post: each topic of the batch with a mark is in `:corrections`, and so is each topic with a
         mark that a row of the batch is in, at any depth. The sender can need all of them: a
         new topic names the delete only while it is still in the deleted document."
  [tx state rows]
  (let [ids (into #{}
              (comp (mapcat (fn [{:strs [t r]}] (map #(get r %) (if (= "topics" t) ["id" "parent_id"] ["topic_id"])))) (filter int?))
              rows)]
    (if (empty? ids)
      state
      (update state :corrections into (map (fn [{:keys [id]}] [:topics {"id" id}]))
        (jdbc/execute! tx ["WITH RECURSIVE above AS (
                              SELECT id, parent_id FROM topics WHERE id = ANY(?)
                              UNION
                              SELECT t.id, t.parent_id FROM topics t JOIN above ON t.id = above.parent_id)
                            SELECT t.id FROM topics t JOIN above ON above.id = t.id
                            WHERE t.staged_delete_id IS NOT NULL OR t.new_in_delete_id IS NOT NULL"
                           (long-array ids)]
          {:builder-fn rs/as-unqualified-lower-maps})))))

(defn- finish!
  "Recompute class 6 columns for what the batch `rows` wrote (2.5), keep the topics that it
   moved out of a deleted document, and name the deletes that it met."
  [tx {:keys [peer deleting] :as ctx} state rows]
  (when (seq (:restamp state))
    (db/restamp-card-digests! tx (vec (:restamp state))))
  (let [state (keep-moved-out! tx ctx state rows)]
    ;; In the early upload, a topic can still wait for its new parent.
    (if (and (= peer :server) (nil? deleting))
      (name-deletes tx (correct-roots! tx state) rows)
      state)))

(def ^:private removed-cards
  "The cards `f` that go when the row `t` of a table is deleted. `:topics` is
   not here, because `db/subtree-synced-cards` reads a whole subtree.
   Each condition must use an index of `flashcards`. `:media` takes arrays,
   because `IN (SELECT …) OR IN (SELECT …)` reads every card on the server."
  {:flashcards "f.id = t.id"
   :occlusion_groups "f.occlusion_group_id = t.id"
   :score_groups "f.score_group_id = t.id"
   :media "(f.occlusion_group_id = ANY(ARRAY(SELECT g.id FROM occlusion_groups g WHERE g.image_media_id = t.id))
            OR f.score_group_id = ANY(ARRAY(SELECT g.id FROM score_groups g WHERE g.clip_media_id = t.id)))"})

(defn- anki-cards-removed
  "The cards in Anki that the delete of one row removes. Read it before the
   delete: afterwards there is nothing left to read."
  [tx {:keys [table name] :as meta} key-map]
  (if (= :topics table)
    (db/subtree-synced-cards tx (get key-map "id"))
    (when-let [removed (removed-cards table)]
      (jdbc/execute! tx [(format "SELECT f.anki_note_id, f.anki_baseline_digest
                                  FROM %s t JOIN flashcards f ON %s
                                  WHERE f.anki_note_id IS NOT NULL AND %s"
                           name removed (key-match meta))
                         (->json key-map)]))))

(defn- keep-moved-cards!
  "Point the cards and the card versions that name the document `topic-id`, but are
   in another one, at that one. One peer can add a card, or a version of a card, to
   a topic that the other peer moved. The move does not carry what is new here.
   Pre:  `topic-id` is about to go, and each row that names it would go too.
   Post: true when a row changed."
  [tx topic-id]
  (let [topics (jdbc/execute! tx
                 ["WITH scopes AS (SELECT DISTINCT scope_type, scope_id FROM card_versions WHERE root_topic_id = ?),
                        named AS (
                          SELECT topic_id FROM flashcards WHERE root_topic_id = ?
                          UNION SELECT f.topic_id FROM scopes s JOIN flashcards f ON f.id = s.scope_id
                                WHERE s.scope_type = 'card'
                          UNION SELECT f.topic_id FROM scopes s JOIN flashcards f ON f.occlusion_group_id = s.scope_id
                                WHERE s.scope_type = 'occlusion_group'
                          UNION SELECT f.topic_id FROM scopes s JOIN flashcards f ON f.score_group_id = s.scope_id
                                WHERE s.scope_type = 'score_group')
                   SELECT topic_id FROM named WHERE freememo_root_topic_id(topic_id) <> ?" topic-id topic-id topic-id]
                 {:builder-fn rs/as-unqualified-lower-maps})]
    (when (seq topics)
      (db/reroot-cards! tx (map :topic_id topics))
      true)))

(defn apply-graves!
  "Delete the rows `graves` name (1.4). The server deletes only rows the
   account owns and returns their storage. Graves for absent rows are no-ops.
   The server also records an Anki tombstone for each card in Anki that a grave
   removes, also through a cascade. The grave trigger must not do this: a full
   upload deletes every card, and then the Local Install sends them again.
   On the server, a card can be gone already, with its deleted document. The delete of that
   document then notes that the user deleted the card too (`db/note-deleted-cards!`).
   Pre:  `tx` is from `with-apply-tx`.
   Post: returns {:deleted n :touched #{table}}."
  [tx {:keys [peer user-id]} graves]
  ;; Before the first row lock, because `apply-rows!` can need it later in `tx`.
  (when (seq graves)
    (db/lock-topic-tree! tx user-id))
  (when-let [cards (and (= peer :server)
                     (seq (into [] (comp (filter #(= "flashcards" (get % "t"))) (map #(get-in % ["k" "id"])) (filter int?))
                            graves)))]
    (db/note-deleted-cards! tx user-id cards))
  (reduce
    (fn [acc grave]
      (let [table (synced-table (get grave "t"))
            meta (some->> table (table-meta tx))
            key-map (get grave "k")]
        (if (or (nil? meta) (not= (set (keys key-map)) (set (:key meta))))
          acc
          (let [owned? (or (= peer :desktop)
                         (= (some-> (owner-of tx table key-map) long) (long user-id)))
                present (jdbc/execute-one! tx [(format "SELECT %s FROM %s t WHERE %s"
                                                 (case table
                                                   :topics "t.staged_delete_id IS NULL AS live"
                                                   "true AS live")
                                                 (:name meta) (key-match meta))
                                                (->json key-map)]
                          {:builder-fn rs/as-unqualified-lower-maps})]
            (if-not (and owned? present)
              acc
              (let [moved? (and (= :topics table) (keep-moved-cards! tx (get key-map "id")))]
                (when (= peer :server)
                  (let [bytes (case table
                                :topics (when (:live present) (db/subtree-file-bytes tx (get key-map "id")))
                                (:topic_files :topic_videos :topic_epubs)
                                (:s (jdbc/execute-one! tx [(format "SELECT %s AS s FROM %s t WHERE %s"
                                                             (size-columns table) (:name meta) (key-match meta))
                                                           (->json key-map)]
                                      {:builder-fn rs/as-unqualified-lower-maps}))
                                nil)]
                    (when (and bytes (pos? bytes))
                      (jdbc/execute! tx ["UPDATE users SET usage_bytes = GREATEST(0, usage_bytes - ?)
                                          WHERE id = ?" bytes user-id])))
                  (db/record-anki-tombstones! tx user-id (anki-cards-removed tx meta key-map)))
                (jdbc/execute! tx [(format "DELETE FROM %s t WHERE %s" (:name meta) (key-match meta))
                                   (->json key-map)])
                (cond-> (-> acc (update :deleted inc) (update :touched conj table))
                  moved? (update :touched conj :flashcards :card_versions))))))))
    {:deleted 0 :touched #{}}
    graves))

;; ── Invalidation (2.5) ─────────────────────────────────────────────

(defn channels-for
  "The reactivity channels a write to `tables` invalidates, for
   `commands/bump-channels!`."
  [tables]
  (into #{}
    (mapcat (fn [table]
              (let [t (name table)]
                (cond
                  (= t "topics") [:refresh :tree-mutations :meta-refresh :queue-mutations]
                  (#{"flashcards" "card_schedules" "card_versions" "occlusion_groups" "score_groups"} t)
                  [:card-mutations :refresh :schedule-mutations]
                  (= t "settings") [:settings-refresh]
                  (= t "topic_pins") [:pin-mutations]
                  (= t "topic_repetitions") [:queue-mutations]
                  (= t "study_schedules") [:schedule-mutations :queue-mutations]
                  (str/starts-with? t "assistant_") [:assistant-mutations]
                  (str/starts-with? t "curricul") [:curriculum-mutations]
                  (str/starts-with? t "question_") [:question-mutations]
                  (str/starts-with? t "walkthrough") [:walkthrough-mutations]
                  (or (str/starts-with? t "kg_") (#{"known_marks" "flashcard_entities"} t))
                  [:kg-mutations]
                  :else [:refresh]))))
    tables))
