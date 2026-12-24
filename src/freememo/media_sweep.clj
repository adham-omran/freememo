(ns freememo.media-sweep
  "Delete media rows that nothing refers to, and refund their bytes
   (plans/assistant-enable-attaching-images.md D19, ticket 11).

   **Why a sweep.** A media row is shared: the upload deduplicates per user by
   SHA-256, so one row can back an Attached Image, a card's `<img>`, an
   occlusion group and a topic pin at once. The `media` table has no reference
   count, and most references are `/api/media/<id>` URLs inside HTML, which no
   foreign key sees. So no delete path (a chat, a card, a topic) can tell that
   it removed the last reference. A periodic sweep can: it reads every
   reference there is, and deletes what is left.

   **Every column, from the catalog.** `reference-scans` turns the catalog into
   one query per column that can hold a reference: each integer column whose
   name ends in `media_id`, each array column whose name ends in `media_ids`,
   and each text, JSON or other array column of every table. The
   text scan finds `/api/media/<id>` URLs and ids under a JSON key that ends in
   `media-id`, `media_id` or `media-ids` (score geometry, undo snapshots,
   Activity data). A table added later is scanned with no edit here, and a
   column that is not a reference only keeps more rows. Over-matching is safe,
   under-matching deletes a user's image.

   **Two passes with a grace period.** A sweep first marks each media row that
   nothing refers to (`media_orphan_marks`), and drops the mark of a row that
   is referenced again. A later sweep deletes a row only when its mark is older
   than `grace-days` AND a fresh scan, taken after the row is locked, still
   finds no reference. So a reference that comes back inside the grace period
   keeps the row: an undone delete (the undo snapshot is scanned, and a staged
   chat, topic or curriculum keeps its rows until its purge), a cut image
   pasted back, or an Attached Image uploaded and not yet sent. A re-upload of
   the same bytes takes the mark off (`db/upsert-media-row!`), so the id that
   the upload returns is never one this sweep is deleting.

   **Locks.** The delete pass locks each candidate media row `FOR UPDATE SKIP
   LOCKED` before its scan. A writer that adds a foreign key to the row holds
   `FOR KEY SHARE` on it, which conflicts: the sweep skips the row, or the
   writer waits and then fails on the foreign key. Neither deletes the new
   reference through `ON DELETE CASCADE`. An `/api/media/<id>` URL takes no
   lock on the row, so a URL written back into HTML while a delete pass runs,
   after its scan of that table, can still lose its row. That needs a row
   unreferenced for the whole grace period, and a write inside the seconds of
   that pass.

   **Local Installs are skipped.** A desktop can hold a reference the server
   has not seen yet: a card written offline that uses an image the server
   holds. Deleting the row would sync a grave down, and the desktop's apply
   would delete its own copy and cascade into that card. So the sweep never
   marks or deletes media of an account with a desktop token or a desktop
   account row. The desktop peer runs no sweep either. A Browser Sign-in counts
   too, because a browser also makes cards offline.

   **Storage.** Each deleted row's `byte_size` comes off `users.usage_bytes`,
   which the storage meter reads."
  (:require [clojure.string :as str]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.db :as db]
            [freememo.peer :as peer]
            [taoensso.telemere :as tel]))

;; ── The reference scan ─────────────────────────────────────────────

(def reference-pattern
  "A PostgreSQL (and Java) regex. Group 1 is one id, or a list of ids joined by
   1 to 3 non-word characters (`[3, 4]`). Each id has at most 18 digits, so
   the cast to bigint cannot overflow."
  "(?:/api/media/|media[_-]ids?\\W{0,6})(\\d{1,18}(?:\\W{1,3}\\d{1,18})*)")

(def ^:private skipped-tables
  "The media table's own columns are not references to it."
  #{"media" "media_orphan_marks"})

(def ^:private id-types #{"smallint" "integer" "bigint"})

(def ^:private text-types
  "Scanned as text for the pattern. `ARRAY` is any array column: a `text[]`
   cast to text keeps each element's URLs."
  #{"text" "character varying" "character" "json" "jsonb" "ARRAY"})

(defn- quote-ident [s]
  (str \" (str/replace s "\"" "\"\"") \"))

(defn reference-scans
  "One scan per catalog column that can refer to a media row.

   Pre : `columns` are `information_schema.columns` rows with `:table_name`,
         `:column_name` and `:data_type`.
   Post: [{:table :column :sql}], where `:sql` is a next.jdbc vector whose
         rows each carry one `media_id`."
  [columns]
  (into []
    (keep (fn [{:keys [table_name column_name data_type]}]
            (let [t (quote-ident table_name) c (quote-ident column_name)]
              (when-not (skipped-tables table_name)
                (cond
                  (and (= "ARRAY" data_type) (str/ends-with? column_name "media_ids"))
                  {:table table_name :column column_name
                   :sql [(format (str "SELECT DISTINCT x::bigint AS media_id FROM %s t,"
                                   " LATERAL unnest(t.%s) AS x WHERE x IS NOT NULL")
                           t c)]}

                  (and (id-types data_type) (str/ends-with? column_name "media_id"))
                  {:table table_name :column column_name
                   :sql [(format "SELECT DISTINCT %s::bigint AS media_id FROM %s WHERE %s IS NOT NULL"
                           c t c)]}

                  (text-types data_type)
                  {:table table_name :column column_name
                   :sql [(format (str "SELECT DISTINCT x::bigint AS media_id FROM %s t,"
                                   " LATERAL regexp_matches(t.%s::text, ?, 'g') AS r(g),"
                                   " LATERAL regexp_split_to_table(r.g[1], '\\D+') AS x"
                                   " WHERE t.%s::text ~ ? AND x <> ''")
                           t c c)
                         reference-pattern reference-pattern]})))))
    columns))

(defn ids-in-text
  "The media ids `reference-pattern` finds in `s`, as the SQL scan reads them.
   For tests and the REPL: the sweep itself runs the pattern in PostgreSQL."
  [s]
  (into #{}
    (comp (map second)
          (mapcat #(str/split % #"\D+"))
          (remove str/blank?)
          (map parse-long))
    (re-seq (re-pattern reference-pattern) (str s))))

(defn- catalog-columns
  "Every column of every base table in the app's schema."
  [conn]
  (jdbc/execute! conn
    ["SELECT c.table_name, c.column_name, c.data_type
        FROM information_schema.columns c
        JOIN information_schema.tables t
          ON t.table_schema = c.table_schema AND t.table_name = c.table_name
       WHERE c.table_schema = current_schema() AND t.table_type = 'BASE TABLE'
       ORDER BY c.table_name, c.ordinal_position"]
    {:builder-fn rs/as-unqualified-lower-maps}))

(defn referenced-ids
  "Every media id that some column refers to, for every user. An id that names
   another user's row, or no row, is harmless: it only keeps a row.
   Each scan is its own statement, so under READ COMMITTED it sees every write
   committed before it started."
  [conn]
  (into #{}
    (mapcat (fn [{:keys [sql]}]
              (map :media_id (jdbc/execute! conn sql {:builder-fn rs/as-unqualified-lower-maps}))))
    (reference-scans (catalog-columns conn))))

;; ── The two passes ─────────────────────────────────────────────────

(def grace-days
  "How long a media row must stay unreferenced before the sweep deletes it.
   `MEDIA_SWEEP_GRACE_DAYS` env, default 14: well past the undo window (`freememo.undo-window`),
   and long enough for a cut image to be pasted back or a composer to send the
   image it uploaded."
  (or (some-> (System/getenv "MEDIA_SWEEP_GRACE_DAYS") parse-long) 14))

(defn- candidate-sql
  "The WHERE terms that every swept media row `m` meets, and their parameters:
   its account has never linked a Local Install, and it is in `user-ids` when
   that is given."
  [user-ids]
  [(str "NOT EXISTS (SELECT 1 FROM desktop_tokens d WHERE d.user_id = m.user_id)"
        " AND NOT EXISTS (SELECT 1 FROM desktop_accounts a WHERE a.user_id = m.user_id)"
        (when user-ids " AND m.user_id = ANY(?)"))
   (when user-ids [(long-array user-ids)])])

(def ^:private row-opts {:builder-fn rs/as-unqualified-lower-maps})

(defn delete-pass!
  "Delete each marked media row whose mark is older than `grace-days` and that
   a fresh scan still finds no reference to, and refund its bytes.

   Pre : `user-ids`, when given, limits the pass to those accounts.
   Post: {:deleted n :bytes b :kept n}. A candidate that the scan finds
         referenced loses its mark and is :kept. A row another transaction
         holds locked is skipped until the next sweep.
   Invariant: the rows are locked before the scan, so a foreign key written
         during the pass cannot be cascaded away (see the namespace doc)."
  [conn {:keys [grace-days user-ids]}]
  (let [[where params] (candidate-sql user-ids)]
    (jdbc/with-transaction [tx conn]
      (let [locked (jdbc/execute! tx
                     (into [(str "SELECT m.id FROM media_orphan_marks k JOIN media m ON m.id = k.media_id"
                                 " WHERE k.marked_at < now() - make_interval(days => ?) AND " where
                                 " FOR UPDATE OF k, m SKIP LOCKED")
                            (int grace-days)]
                       params)
                     row-opts)]
        (if (empty? locked)
          {:deleted 0 :bytes 0 :kept 0}
          (let [refs (referenced-ids tx)
                {gone false kept true} (group-by #(contains? refs %) (map :id locked))
                deleted (if (seq gone)
                          (jdbc/execute! tx
                            (into [(str "DELETE FROM media m WHERE m.id = ANY(?) AND " where
                                        " RETURNING m.user_id, m.byte_size")
                                   (long-array gone)]
                              params)
                            row-opts)
                          [])]
            (when (seq kept)
              (jdbc/execute! tx ["DELETE FROM media_orphan_marks WHERE media_id = ANY(?)"
                                 (long-array kept)]))
            (let [bytes-by-user (update-vals (group-by :user_id deleted)
                                  #(transduce (map :byte_size) + 0 %))]
              (doseq [[user-id b] bytes-by-user
                      :when (pos? b)]
                (jdbc/execute! tx ["UPDATE users SET usage_bytes = GREATEST(0, usage_bytes - ?) WHERE id = ?"
                                   (long b) user-id]))
              {:deleted (count deleted)
               :bytes (reduce + 0 (vals bytes-by-user))
               :kept (count kept)})))))))

(defn mark-pass!
  "Mark each media row that nothing refers to, and unmark each that something
   refers to again. A row keeps the time of its first mark, so the grace
   period counts from when it was first seen unreferenced.

   Pre : `user-ids`, when given, limits the marks to those accounts.
   Post: {:marked n :unmarked n}. A row written after the scan may be marked
         wrongly. That is harmless: the delete pass scans again."
  [conn {:keys [user-ids]}]
  (let [refs (long-array (referenced-ids conn))
        [where params] (candidate-sql user-ids)]
    (jdbc/with-transaction [tx conn]
      {:unmarked (::jdbc/update-count
                   (jdbc/execute-one! tx ["DELETE FROM media_orphan_marks WHERE media_id = ANY(?)" refs]))
       :marked (::jdbc/update-count
                 (jdbc/execute-one! tx
                   (into [(str "INSERT INTO media_orphan_marks (media_id)"
                               " SELECT m.id FROM media m WHERE NOT (m.id = ANY(?)) AND " where
                               " ON CONFLICT DO NOTHING")
                          refs]
                     params)))})))

(defn sweep!
  "One sweep: delete what has stayed unreferenced past the grace period, then
   mark what is unreferenced now. Deleting first means a row is never marked
   and deleted in the same sweep.

   `opts`: `:grace-days` (default `grace-days`), and `:user-ids` to sweep only
   those accounts (tests, and a REPL clean-up of one account).
   Post: the merged result of both passes."
  ([] (sweep! db/ds {}))
  ([conn opts]
   (let [opts (merge {:grace-days grace-days} opts)
         result (merge (delete-pass! conn opts) (mark-pass! conn opts))]
     (tel/log! {:level :info :id ::swept :data result} "Media sweep")
     result)))

;; ── Schedule ───────────────────────────────────────────────────────

(def ^:private interval-ms
  "Once a day. Each pass scans every text column of the database, and the
   grace period is counted in days."
  (* 24 60 60 1000))

(defonce ^:private !last-run (atom 0))

(defn- sweep-job!
  "The hourly sweep's entry: runs `sweep!` at most once a day, and never on a
   desktop peer, whose rows the server owns through sync. The first hourly
   tick after a boot runs it, which only re-marks: a mark keeps its first time.
   The run time is taken before the sweep, so a failed sweep waits a day too,
   rather than repeating a full scan every hour."
  []
  (when (and (not (peer/desktop?))
             (> (- (System/currentTimeMillis) @!last-run) interval-ms))
    (reset! !last-run (System/currentTimeMillis))
    (sweep!)))

(db/register-sweep-job! ::media-sweep #'sweep-job!)
