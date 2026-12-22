(ns freememo.synced-row
  "Rows for a test as a desktop sync stores them: an id from a desktop block,
   and the two times that another peer wrote (.claude/rules/synced-ids.md)."
  (:require [clojure.string :as str]
            [freememo.db :as db]
            [freememo.sync-schema :as sync-schema]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn insert-synced!
  "Insert `row` into `table` as a sync apply stores it. The peer that made it
   did so `minutes-ago`, and its clock is `zone-hours` ahead of this database's
   zone. That peer stored its own local time in `created_at` and the true time
   in `mtime`. `:changed-minutes-ago` is the age of `mtime` when a later write
   moved it. `:before-sync?` gives the row the default `mtime` instead. A row with
   no :id takes the server's next sequence id. Returns the id."
  [table row minutes-ago zone-hours & {:keys [changed-minutes-ago before-sync?]}]
  (jdbc/with-transaction [tx db/ds]
    ;; A sync apply keeps the `mtime` of the row that it writes.
    (jdbc/execute! tx ["SELECT set_config('freememo.sync_apply', 'on', true)"])
    (let [cols (keys row)]
      (:id (jdbc/execute-one! tx
             (into [(str "INSERT INTO " table " (" (str/join ", " (map name cols)) ", created_at, mtime)
                          VALUES (" (str/join ", " (repeat (count cols) "?")) ",
                                  now()::timestamp - ? * interval '1 minute' + ? * interval '1 hour',
                                  CASE WHEN ? THEN '1970-01-01T00:00:00Z'::timestamptz
                                       ELSE now() - ? * interval '1 minute' END)
                          RETURNING id")]
               (concat (vals row) [minutes-ago zone-hours (boolean before-sync?)
                                   (or changed-minutes-ago minutes-ago)]))
             {:builder-fn rs/as-unqualified-maps})))))

(defn desktop-id
  "An id from a random desktop block, so two runs do not collide."
  []
  (+ sync-schema/client-id-floor
    (* sync-schema/block-size (+ 1000 (rand-int 1000000)))))
