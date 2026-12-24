(ns freememo.sync-server
  "The freememo.net side of desktop row sync (plans/electron-local-db-sync.md
   §2). Every route takes the desktop token (3.2) and answers JSON.

   | Route                       | Step (2.3) | Operation (13.4) |
   |-----------------------------|------------|------------------|
   | POST /api/sync/meta         | 1          | :meta            |
   | POST /api/sync/graves       | 2          | :graves          |
   | POST /api/sync/deletes      | browser app   | :graves          |
   | PUT  /api/sync/blob/<sha>   | 3          | :upload          |
   | POST /api/sync/upload       | 3          | :upload          |
   | POST /api/sync/download     | 4          | :download        |
   | GET  /api/sync/blob         | 4          | :blob            |
   | POST /api/sync/finish       | 6, 7       | :finish          |
   | POST /api/sync/conflicts    | browser app   | :finish          |
   | POST /api/sync/counts       | browser app   | :finish          |
   | POST /api/sync/full/upload  | 2.8        | :full-upload     |
   | POST /api/sync/full/download| 2.8        | :full-download   |

   `/api/sync/deletes` is in `freememo.sync-deletes`.

   **The usn window (2.2).** A row's usn is the id of the transaction that
   last wrote it. A download serves `from ≤ usn < to`, where `to` is the
   snapshot xmin: every transaction below it has finished, so no row below
   `to` can still appear. The client stores `to` as its next `from`.

   **Scope (2.10).** Every query is limited to the token's account through
   `sync-scope`, the export scopes without their staged-delete filter."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [cheshire.core :as json]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [ring.util.request :as ring-request]
            [taoensso.telemere :as tel]
            [freememo.account-transfer-format :as fmt]
            [freememo.bytea-stream :as bytea-stream]
            [freememo.commands :as commands]
            [freememo.db :as db]
            [freememo.desktop-auth :as desktop-auth]
            [freememo.desktop-license :as license]
            [freememo.desktop-version :as desktop-version]
            [freememo.browser-beta :as browser-beta]
            [freememo.largeobj :as lo]
            [freememo.quota :as quota]
            [freememo.sync-apply :as apply]
            [freememo.sync-schema :as schema])
  (:import [java.io File]
           [java.security DigestInputStream MessageDigest]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(def page-rows
  "Rows per download page."
  500)

;; ── Scope ──────────────────────────────────────────────────────────

(defn sync-scope
  "The rows of `table` that belong to the account: the export scope (2.10)
   without its staged-delete filter. A staged topic still exists, and its rows
   must keep syncing until the purge turns it into graves. The rows have the mark
   of the delete (`schema/delete-mark-columns`), so a client can hide them.
   Post: {:where sql :params n}; `t` is the table alias."
  [table]
  (let [{:keys [where params]} (or (fmt/entity-scopes table)
                                   (throw (ex-info (str "no scope for " (name table))
                                            {:type ::missing-scope :table table})))]
    {:where (str/replace where #"\s+AND\s+(?:\w+\.)?staged_delete_id IS NULL" "")
     :params params}))

(defn scope-params [table user-id]
  (repeat (:params (sync-scope table)) user-id))

(defn snapshot-xmin
  "Every transaction id below this has finished (2.2)."
  [conn]
  (:x (jdbc/execute-one! conn ["SELECT pg_snapshot_xmin(pg_current_snapshot())::text::bigint AS x"] opts)))

;; ── Request plumbing ───────────────────────────────────────────────

(defn json-response [status body]
  {:status status :headers {"Content-Type" "application/json"} :body (json/generate-string body)})

(defn- body-json [request]
  (some-> (:body request) slurp not-empty json/parse-string))

(defn- form-body?
  "True when a Ring form parser read the body before the route. The body is then
   empty, and an empty body asks for the default: a whole download, or the
   delete in `full-upload-handler`."
  [request]
  (contains? #{"application/x-www-form-urlencoded" "multipart/form-data"}
    (ring-request/content-type request)))

(defn with-access
  "Run `(f holder body access)` when the token is valid and its account may
   perform `operation` (13.4). Every route goes through here, so no route
   carries its own license check. A Browser Sign-in needs no license. The kind
   comes from the token's row, never from the request.
   Post: 401 for a missing or revoked token, 415 for a POST with a form content
         type, 409 for a different Sync Protocol (the Local Install shows
         \"Update to keep syncing\"), 403 with the reason code for a refused
         operation (13.4.3)."
  [request operation f]
  (let [post? (= :post (:request-method request))
        holder (desktop-auth/bearer-token request)]
    (cond
      (nil? holder) (json-response 401 {:error "unauthorized"})
      (and post? (form-body? request)) (json-response 415 {:error "json-required"})
      :else
      (let [body (when post? (body-json request))
            access (if (desktop-auth/browser? holder)
                     license/browser-access
                     (license/access db/ds (:user-id holder)))]
        (or (desktop-auth/protocol-refusal request (get body "protocol"))
          (if (license/allows? access operation)
            (f holder body access)
            (json-response 403 {:error (license/reason access) :license access})))))))

;; ── 1. meta (2.3, 2.3.2) ───────────────────────────────────────────

(defn meta-handler
  "Step 1. A protocol mismatch refuses the sync and asks for an update. The
   answer always carries the license, so the desktop can cache it (13.6) and
   stop before graves when sync is refused (2.3.2).
   Post: the account has a sync epoch. A browser does not start the trial of the
         Sync License (`desktop-auth/start-trial!`). For a browser whose web
         session is of another account, `other_session` has the name of that
         account, and the browser asks before it goes on."
  [request]
  (with-access request :meta
    (fn [{:keys [user-id] :as holder} body access]
      (let [protocol (or (get body "protocol")
                       (some-> (get-in request [:headers "x-freememo-sync-protocol"]) parse-long))]
        (if-let [error (desktop-version/protocol-error protocol)]
          (json-response 409 {:error error :protocol desktop-version/sync-protocol})
          (let [scm (:scm (jdbc/execute-one! db/ds ["INSERT INTO desktop_accounts (user_id, scm, trial_started_at)
                                                     VALUES (?, md5(random()::text), CASE WHEN ? THEN NULL ELSE now() END)
                                                     ON CONFLICT (user_id) DO UPDATE SET scm = desktop_accounts.scm
                                                     RETURNING scm" user-id (desktop-auth/browser? holder)] opts))
                other (desktop-auth/other-session request holder)]
            (json-response 200 (cond-> {:protocol desktop-version/sync-protocol
                                        :scm scm
                                        :license access
                                        :sync (name (:sync access))}
                                 other (assoc :other_session other)))))))))

;; ── 2. graves ──────────────────────────────────────────────────────

(defn- server-graves [conn user-id from to]
  (mapv (fn [g] {"t" (:table_name g) "k" (json/parse-string (str (:row_key g)))})
    (jdbc/execute! conn ["SELECT table_name, row_key::text AS row_key FROM sync_graves
                          WHERE user_id = ? AND usn >= ? AND usn < ?" user-id from to] opts)))

(defn graves-handler
  "Step 2. Apply the desktop's deletions, then answer the server's deletions
   since `checkpoint`. Graves move before rows, so a delete wins over an edit
   made elsewhere (6.2).
   Post: {:graves [...] :to xmin}. The graves of the download start at `to`."
  [request]
  (with-access request :graves
    (fn [{:keys [user-id]} body _]
      (let [result (apply/with-apply-tx db/ds
                     #(apply/apply-graves! % {:peer :server :user-id user-id} (get body "graves" [])))
            to (snapshot-xmin db/ds)]
        (when (seq (:touched result))
          (commands/bump-channels! user-id (apply/channels-for (:touched result))))
        (json-response 200 {:graves (server-graves db/ds user-id (get body "checkpoint" 0) to)
                            :to to
                            :deleted (:deleted result)})))))

;; ── 3. blobs up, rows up ───────────────────────────────────────────

(def ^:private blob-root
  (io/file (System/getProperty "java.io.tmpdir") "freememo-sync-blobs"))

(defn- blob-file ^File [user-id sha]
  (when (and (string? sha) (re-matches #"[0-9a-f]{64}" sha))
    (io/file blob-root (str user-id) sha)))

(def ^:private max-blob-bytes (* 8 1024 1024 1024))

(defn blob-put-handler
  "PUT /api/sync/blob/<sha256>. Stores one blob for an upload to name.
   Post: the file exists only when its bytes hash to the name. A blob larger
         than the account's free storage is refused before it is read."
  [request]
  (with-access request :upload
    (fn [{:keys [user-id] :as holder} _ _]
      (let [sha (last (str/split (:uri request) #"/"))
            target (blob-file user-id sha)
            length (some-> (get-in request [:headers "content-length"]) parse-long)
            remaining (quota/remaining-bytes db/ds user-id)]
        (cond
          (nil? target) (json-response 400 {:error "bad-sha256"})
          (nil? length) (json-response 411 {:error "length-required"})
          (or (> length max-blob-bytes) (and remaining (> length remaining)))
          (do (when (desktop-auth/browser? holder)
                (browser-beta/log-rejected-file! holder sha length))
              (json-response 413 {:error "storage-quota"}))
          :else
          (let [tmp (File/createTempFile "blob" ".part" (doto (.getParentFile target) .mkdirs))
                md (MessageDigest/getInstance "SHA-256")]
            (with-open [in (DigestInputStream. (:body request) md)]
              (io/copy in tmp))
            (if (= sha (apply str (map #(format "%02x" %) (.digest md))))
              (do (.renameTo tmp target) (json-response 200 {:ok true}))
              (do (.delete tmp) (json-response 400 {:error "hash-mismatch"})))))))))

(defn upload-summary
  "What a Loki query needs to place an upload: the rows per table and the
   lowest and highest `id` key. It holds no row content.
   Post: {:counts {table n} :min-id n-or-nil :max-id n-or-nil}."
  [rows]
  (let [ids (seq (keep #(let [id (get-in % ["k" "id"])] (when (number? id) (long id))) rows))]
    {:counts (frequencies (map #(get % "t") rows))
     :min-id (when ids (apply min ids))
     :max-id (when ids (apply max ids))}))

(defn log-upload!
  "Write one info line for an upload of `rows` by `user-id`. `rejected` holds
   the rows that the server refused, so the text says what happened."
  [user-id rows rejected]
  (tel/log! {:level :info :id ::sync-upload
             :data (assoc (upload-summary rows) :user-id user-id :rejected (count rejected))}
    (format "Desktop sync upload: %d rows sent, %d rejected" (count rows) (count rejected))))

(defn upload-handler
  "Step 3. Apply the desktop's pending rows in one transaction (2.4).
   With `deleting`, the ids of the topics that the desktop deletes next, this is
   the early upload of step 2 (`sync-apply/part-to-apply`).
   `keep_place` says that these rows came before and no other row can help them. Then
   a topic whose new parent is inside it keeps its place here (2.4.5). Without it, such
   a row is refused, because the row that takes the parent out can be in a later batch.
   Post: {:xid :rejected :remaps :corrections}. `xid` is this transaction,
         which the next download skips (2.3.1). `corrections` are the rows the
         desktop must take back because the server's state differs from what
         it sent: a merged column, a remapped id, a reminted ordinal, a
         history row (D4)."
  [request]
  (with-access request :upload
    (fn [{:keys [user-id] :as holder} body _]
      (let [base (long (get body "base" 0))
            ctx {:peer :server :user-id user-id :base-usn base
                 ;; An older client sends one base for both.
                 :graves-to (long (get body "graves_to" base))
                 :deleting (let [ids (get body "deleting")] (when (sequential? ids) (set ids)))
                 :keep-place? (true? (get body "keep_place"))
                 :blob-file (fn [row col] (let [f (blob-file user-id (get-in row ["b" col "sha256"]))]
                                            (when (and f (.exists f)) f)))}
            {:keys [xid result corrections]}
            (apply/with-apply-tx db/ds
              (fn [tx]
                (let [result (apply/apply-rows! tx ctx (get body "rows" []))]
                  {:xid (:x (jdbc/execute-one! tx ["SELECT pg_current_xact_id()::text::bigint AS x"] opts))
                   :result result
                   :corrections (into [] (keep (fn [[table k]] (apply/read-row tx table k {:delete-marks? true})))
                                  (:corrections result))})))]
        (doseq [row (get body "rows" []) [_ b] (get row "b")]
          (some-> (blob-file user-id (get b "sha256")) .delete))
        (log-upload! user-id (get body "rows" []) (:rejected result))
        (when (desktop-auth/browser? holder)
          (browser-beta/log-rejected! holder (:rejected result)
            {:early? (some? (:deleting ctx)) :last-round? (:keep-place? ctx)}))
        (when (seq (:touched result))
          (commands/bump-channels! user-id (apply/channels-for (:touched result))))
        (json-response 200 {:xid xid
                            :applied (:applied result)
                            :rejected (:rejected result)
                            :remaps (into {} (for [[t m] (:remaps result)]
                                               [(name t) (into {} (for [[a b] m] [(str a) b]))]))
                            :corrections corrections})))))

;; ── 4. rows down ───────────────────────────────────────────────────

(defn- window
  "The rows of `table` in one download: the account's rows with a usn in
   [from, to), without the transactions in `exclude`. With `after-key`, only
   the rows after that key.
   Post: {:where sql :params values :wide? bool}, where `t` is the table alias.
         `:wide?` is true when the window can hold many rows: it starts at 0,
         or a page of this table came before."
  [conn user-id table from to exclude after-key]
  (let [key-cols (:key (apply/table-meta conn table))
        cols (fn [alias] (str/join ", " (map #(str alias "." %) key-cols)))]
    {:where (str "(" (:where (sync-scope table)) ") AND t.usn >= ? AND t.usn < ? AND NOT (t.usn = ANY(?))"
              (when after-key
                (format " AND (%s) > (SELECT %s FROM jsonb_populate_record(null::%s, ?::jsonb) k)"
                  (cols "t") (cols "k") (name table))))
     :params (concat (scope-params table user-id) [from to (long-array exclude)]
               (when after-key [(json/generate-string after-key)]))
     :wide? (or (zero? from) (some? after-key))}))

(defn- table-page
  "The first `limit` rows of `window`, in key order.
   A wide window needs a plan of its own: a scan of the key index that stops at
   the limit. A small sync does not. It reads every synced table each time, so
   it keeps the cheap stored plan on the usn index."
  [conn table {:keys [where params wide?]} limit]
  (apply/read-rows conn table where params {:limit limit :plan-for-values? wide? :delete-marks? true}))

(defn- window-count [conn table {:keys [where params]}]
  (:n (jdbc/execute-one! conn (into [(format "SELECT count(*) AS n FROM %s t WHERE %s" (name table) where)] params)
        opts)))

(defn- requested-tables
  "The tables that the `tables` list of a download names. A request with no
   list gets every synced table.
   Post: a set, or nil when the list is not a list of synced table names."
  [body]
  (if-some [names (get body "tables")]
    (when (sequential? names)
      (let [tables (map apply/synced-table names)]
        (when (every? some? tables) (set tables))))
    (set fmt/synced-tables)))

(defn download-handler
  "Step 4, one page. The first page fixes `to`; later pages pass it back, so a
   multi-page download reads one consistent window.
   `tables` in the body names the only tables to send. A client sends the same
   list with each page. The cursor counts in `fmt/synced-tables`, not in the
   list, so it names the same place whatever the list holds. A client can also make
   a cursor itself, to start at one topic (`sync-client/server-places`).
   Post: {:to :rows :graves :cursor}. `cursor` is nil after the last page.
         Graves come with the first page, for the window after the graves
         step's `to`; a download from 0 (a full download) carries none.
         The first page also has `total_rows`, the rows of the whole window. The
         pages can hold fewer, because a row that changes during the download
         leaves the window. They never hold more: no row can enter it.
         400 for a list that names an unknown table: to leave it out in
         silence would look like an empty table."
  [request]
  (with-access request :download
    (fn [{:keys [user-id]} body _]
      (if-let [requested (requested-tables body)]
        (let [from (long (get body "from" 0))
              to (or (some-> (get body "to") long) (snapshot-xmin db/ds))
              exclude (mapv long (get body "exclude" []))
              first? (nil? (get body "cursor"))
              [start-index after-key] (if first? [0 nil] ((juxt #(get % "table") #(get % "after")) (get body "cursor")))
              tables fmt/synced-tables
              window-of (fn [table after] (window db/ds user-id table from to exclude after))
              count-after (fn [{i :table after :after}]
                            (reduce + (for [table (drop i tables) :when (requested table)]
                                        (window-count db/ds table
                                          (window-of table (when (= table (nth tables i)) after))))))
              answer (fn [rows cursor]
                       (json-response 200
                         (cond-> {:to to :rows rows :cursor cursor
                                  :graves (when (and first? (pos? from))
                                            (server-graves db/ds user-id (get body "graves_from" from) to))}
                           ;; A small sync fits in one page and runs no count.
                           first? (assoc :total_rows (+ (count rows) (if cursor (count-after cursor) 0))))))]
          (loop [i start-index after after-key rows []]
            (cond
              (>= i (count tables)) (answer rows nil)
              (>= (count rows) page-rows) (answer rows {:table i :after after})
              (not (requested (nth tables i))) (recur (inc i) nil rows)
              :else
              (let [table (nth tables i)
                    limit (- page-rows (count rows))
                    page (table-page db/ds table (window-of table after) limit)]
                (if (< (count page) limit)
                  (recur (inc i) nil (into rows page))
                  (recur i (get (peek page) "k") (into rows page)))))))
        (json-response 400 {:error "bad-tables"})))))

(defn blob-get-handler
  "GET /api/sync/blob?t=&k=&c= — the bytes of one blob column, streamed.
   Post: 404 unless the row exists and the account owns it (2.10)."
  [request]
  (with-access request :blob
    (fn [{:keys [user-id]} _ _]
      (let [{:strs [t k c]} (:params request)
            table (apply/synced-table t)
            kind (get-in schema/blob-columns [table c])
            key-map (some-> k json/parse-string)]
        (if-not (and kind (map? key-map))
          (json-response 400 {:error "bad-blob-ref"})
          (let [meta (apply/table-meta db/ds table)
                row-where (format "(%s) = (SELECT %s FROM jsonb_populate_record(null::%s, ?::jsonb) k)"
                            (str/join ", " (map #(str "t." %) (:key meta)))
                            (str/join ", " (map #(str "k." %) (:key meta)))
                            (name table))
                ;; A bytea value is not selected here: `bytea-stream` sends it
                ;; in chunks (plans/bytea-streaming-memory.md).
                row (jdbc/execute-one! db/ds
                      [(format "SELECT %s AS v, freememo_sync_owner(?, ?::jsonb) AS owner FROM %s t WHERE %s"
                         (if (= kind :bytea) (str "t." c " IS NOT NULL") (str "t." c "::bigint"))
                         (name table) row-where)
                       t k k] opts)
                found? (and row (some? (:v row)) (not (false? (:v row)))
                         (= (some-> (:owner row) long) (long user-id)))
                ;; `table` and `c` go into SQL text. They are safe because
                ;; `apply/synced-table` and `schema/blob-columns` allow only
                ;; known names (`kind` is nil for any other column).
                stream (when (and found? (= kind :bytea))
                         (bytea-stream/open! db/ds {:table (name table) :column c
                                                    :where row-where :params [k]}))]
            (cond
              (or (not found?) (and (= kind :bytea) (nil? stream)))
              (json-response 404 {:error "not-found"})

              (= kind :bytea)
              {:status 200 :headers {"Content-Type" "application/octet-stream"
                                     "Content-Length" (str (:length stream))}
               :body (:stream stream)}

              :else
              (let [size (with-open [conn (jdbc/get-connection db/ds)]
                           (jdbc/with-transaction [tx conn] (lo/size tx (:v row))))]
                {:status 200
                 :headers {"Content-Type" "application/octet-stream"
                           "Content-Length" (str size)}
                 :body (lo/open-range-stream! db/ds {:table (name table) :where row-where :params [k]} 0 size)}))))))))

;; ── 6, 7. sanity and finish (2.6) ──────────────────────────────────

(defn server-counts
  "Rows per synced table in the account's scope, minus the rows the desktop
   still holds as pending edits (it does not count those). `tables` are the tables to
   count, and the default is all of them."
  [conn user-id pending & [tables]]
  (into {}
    (for [table (or tables fmt/synced-tables)
          :let [{:keys [where]} (sync-scope table)
                meta (apply/table-meta conn table)
                keys-json (json/generate-string (get pending (name table) []))
                n (:n (jdbc/execute-one! conn
                        (into [(format "SELECT count(*) AS n FROM %s t WHERE (%s)
                                        AND NOT EXISTS (SELECT 1 FROM jsonb_array_elements(?::jsonb) p
                                                        WHERE (%s) = (SELECT %s FROM jsonb_populate_record(null::%s, p.value) k))"
                                 (name table) where
                                 (str/join ", " (map #(str "t." %) (:key meta)))
                                 (str/join ", " (map #(str "k." %) (:key meta)))
                                 (name table))]
                          (concat (scope-params table user-id) [keys-json]))
                        opts))]]
      [(name table) n])))

(def ^:private counted-by
  "Tables whose rows count only while a row of another table names them
   (`fmt/entity-scopes`). So the delete of the last card of a group lowers the
   count of the groups, and the group itself does not change. A delete in any
   other table that a scope reads cascades to the counted rows."
  {:occlusion_groups :flashcards
   :score_groups :flashcards})

(defn- changed-after?
  "True when the account has a change that can alter the count of `table`, and that
   a client cannot have yet: a row or a grave at or after `to`, the end of its last
   download. A row that an upload in `xids` wrote is not such a change, because
   this client sent it."
  [conn user-id table to xids]
  (boolean
    (some (fn [table]
            (or (pos? (window-count conn table (window conn user-id table to Long/MAX_VALUE xids nil)))
              (jdbc/execute-one! conn ["SELECT 1 FROM sync_graves
                                        WHERE user_id = ? AND table_name = ? AND usn >= ? LIMIT 1"
                                       user-id (name table) to])))
      (cons table (some-> (counted-by table) list)))))

(defn finish-handler
  "Steps 6 and 7. Compare the desktop's row counts with the server's.
   `to` in the body is the end of the desktop's last download, and `xids` are its
   uploads that this download left out. With them, a table waits for the next sync
   when it has a change that the desktop cannot have yet. An older desktop sends no
   `to`, and then no table waits.
   Post: {:ok true} or {:ok false :mismatches {table [desktop server]}}. The
         desktop retries once and then marks a full sync required (2.6)."
  [request]
  (with-access request :finish
    (fn [{:keys [user-id kind]} body _]
      (let [counts (get body "counts" {})
            server (server-counts db/ds user-id (get body "pending" {}))
            different (into {} (for [[t n] server
                                     :let [d (get counts t)]
                                     :when (and (some? d) (not= (long d) (long n)))]
                                 [t [d n]]))
            to (some-> (get body "to") long)
            xids (mapv long (get body "xids" []))
            ;; Read the changes after the counts. A change that commits between the
            ;; two reads then makes a table wait, and never makes a mismatch.
            waits? (fn [[t _]] (and (some? to) (changed-after? db/ds user-id (keyword t) to xids)))
            {waiting true mismatches false} (group-by waits? different)]
        (when (seq waiting)
          (tel/log! {:level :info :id ::sanity-waits :data {:user-id user-id :to to :tables (into {} waiting)}}
            "Desktop sync sanity check waits for changes that the desktop cannot have yet"))
        (when (seq mismatches)
          (tel/log! {:level :warn :id ::sanity-mismatch :data {:user-id user-id :kind kind :mismatches (into {} mismatches)}}
            "Desktop sync sanity check found different row counts"))
        (json-response 200 (if (empty? mismatches) {:ok true} {:ok false :mismatches (into {} mismatches)}))))))

;; ── The beta of the browser app (`freememo.browser-beta`) ────────────────

(def ^:private conflicts-per-request 500)

(defn- conflict-row? [row]
  (and (map? row) (apply/synced-table (get row "t")) (map? (get row "k")) (string? (get row "reason"))))

(defn conflicts-handler
  "Log the rows that a browser put in its conflict list: `rows`, each with its table
   \"t\", its key \"k\" and its \"reason\", and no other value of the row.
   Post: 400 for more than `conflicts-per-request` rows, or for something else than rows."
  [request]
  (with-access request :finish
    (fn [holder body _]
      (let [rows (get body "rows")]
        (if (and (sequential? rows) (<= (count rows) conflicts-per-request) (every? conflict-row? rows))
          (do (browser-beta/log-conflicts! holder rows)
              (json-response 200 {:ok true}))
          (json-response 400 {:error "bad-rows"}))))))

(defn counts-handler
  "Compare the `counts` of a browser with those of the server, {table rows}, and log the
   result. A browser sends them once a day, when each of its rows is sent. `to` is the end of
   its last download.
   Post: {:compared false} and no log line when the account has a row or a grave at or above
         `to` in one of these tables. The browser cannot have it yet, so it tries again later.
         400 when a table is not synced, or with no `to`."
  [request]
  (with-access request :finish
    (fn [{:keys [user-id] :as holder} body _]
      (let [{:strs [to counts]} body
            tables (when (map? counts) (map apply/synced-table (keys counts)))]
        (if (and (integer? to) (seq tables) (every? some? tables) (every? integer? (vals counts)))
          (let [server (server-counts db/ds user-id {} tables)
                ;; After the counts, as in `finish-handler`.
                compared? (not-any? #(changed-after? db/ds user-id % to []) tables)]
            (when compared?
              (browser-beta/log-counts! holder (reduce + (vals counts))
                (into {} (for [[table n] counts :when (not= n (server table))] [table [n (server table)]]))))
            (json-response 200 {:compared compared?}))
          (json-response 400 {:error "bad-counts"}))))))

;; ── Full sync (2.8) ────────────────────────────────────────────────

(defn full-upload-handler
  "Replace the account's server data with the desktop's (Anki's upload).
   Deletes every synced row in scope, frees the storage it held, and starts a
   new sync epoch, so every other desktop must full-sync next (2.8).
   Post: {:base :scm}. The desktop then uploads every row with `base`, which
         lies above the graves this wipe wrote, so none of them refuses a row."
  [request]
  (with-access request :full-upload
    (fn [{:keys [user-id]} _ _]
      (let [{:keys [base scm]}
            (apply/with-apply-tx db/ds
              (fn [tx]
                (doseq [table (reverse fmt/synced-tables)
                        :let [{:keys [where]} (sync-scope table)]]
                  (jdbc/execute! tx (into [(format "DELETE FROM %s t WHERE %s" (name table) where)]
                                      (scope-params table user-id))))
                (jdbc/execute! tx ["UPDATE users SET usage_bytes = 0 WHERE id = ?" user-id])
                {:base (inc (:x (jdbc/execute-one! tx ["SELECT pg_current_xact_id()::text::bigint AS x"] opts)))
                 :scm (:scm (jdbc/execute-one! tx ["UPDATE desktop_accounts SET scm = md5(random()::text)
                                                    WHERE user_id = ? RETURNING scm" user-id] opts))}))]
        (log-upload! user-id [] [])
        (commands/bump-channels! user-id (apply/channels-for fmt/synced-tables))
        (json-response 200 {:base base :scm scm})))))

(def ^:private blob-size-columns
  {:media "byte_size" :topic_files "file_size" :topic_videos "byte_size" :topic_epubs "byte_size"})

(defn account-bytes
  "The bytes of every file the account stores, as a full download moves them."
  [conn user-id]
  (reduce + (for [[table col] blob-size-columns
                  :let [{:keys [where]} (sync-scope table)]]
              (or (:n (jdbc/execute-one! conn
                        (into [(format "SELECT sum(t.%s)::bigint AS n FROM %s t WHERE %s" col (name table) where)]
                          (scope-params table user-id))
                        opts))
                  0))))

(defn full-download-handler
  "Start a full download (Anki's download). The desktop clears its own data
   and downloads from usn 0. This route fixes the window and the epoch, and
   says how much is coming, so the desktop can show progress.
   Post: {:to :scm :rows :bytes}."
  [request]
  (with-access request :full-download
    (fn [{:keys [user-id]} _ _]
      (json-response 200 {:to (snapshot-xmin db/ds)
                          :scm (:scm (jdbc/execute-one! db/ds ["SELECT scm FROM desktop_accounts WHERE user_id = ?"
                                                                user-id] opts))
                          :rows (reduce + (vals (server-counts db/ds user-id {})))
                          :bytes (account-bytes db/ds user-id)}))))
