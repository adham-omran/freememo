(ns freememo.sync-long-transaction-test
  "A long transaction on the server does not make a sync ask for a full sync
   (plans/sync-correctness ticket 03, plans/electron-local-db-sync.md 2.6).

   Each test opens a transaction on a real server, as an import of another user
   does, and syncs while it is open. The server route alone is in
   `freememo.sync-finish-test`. Opt-in: see `freememo.sync-e2e`."
  (:require [clojure.test :refer [deftest is]]
            [freememo.db :as db]
            [freememo.sync-client :as client]
            [freememo.sync-e2e
             :refer [card! desktop-user e2e? one roots server-ds sync! synced-library! take-conflicts! topic! tree]]
            [freememo.sync-server :as server]
            [next.jdbc :as jdbc]))

(defn- settle!
  "Wait until each transaction that started before this call is over. Another one on
   the same PostgreSQL, such as an autovacuum, also holds a download back."
  []
  (let [last-id (:x (one @server-ds "SELECT pg_current_xact_id()::text::bigint AS x"))
        deadline (+ (System/currentTimeMillis) 20000)]
    (while (and (<= (server/snapshot-xmin @server-ds) last-id) (< (System/currentTimeMillis) deadline))
      (Thread/sleep 20))))

(defn- during-a-long-transaction
  "Run `(f)` while a transaction that wrote something is open on the server. No
   other transaction holds back what came before it, or the first sync after it."
  [f]
  (settle!)
  (let [result (with-open [conn (jdbc/get-connection @server-ds)]
                 (jdbc/with-transaction [tx conn]
                   (one tx "SELECT pg_current_xact_id()::text")
                   (f)))]
    (settle!)
    result))

(defn- web-topic! [title]
  (:id (one @server-ds "INSERT INTO topics (user_id, title) VALUES (?, ?) RETURNING id" @desktop-user title)))

(defn- here? [topic]
  (some? (one db/ds "SELECT id FROM topics WHERE id = ?" topic)))

(deftest a-change-on-the-web-during-a-long-transaction-arrives-after-it
  (when (e2e?)
    (let [{:keys [a b g in-a in-b in-g]} (synced-library!)
          added (during-a-long-transaction
                  (fn []
                    (let [added (web-topic! "added on the web")]
                      (one @server-ds "DELETE FROM topics WHERE id = ? RETURNING id" b)
                      (sync!)
                      (is (not (here? added)) "the transaction holds the new topic back")
                      (is (here? g) "and the delete, with its cascade")
                      added)))]
      (sync!)
      (is (= {added nil a nil} (tree added a b g)))
      (is (= {in-a a} (roots in-a in-b in-g)))
      (is (= [] (take-conflicts!))))))

(defn- lose!
  "Delete a row on one peer with no trigger, so nothing says that it is gone."
  [ds sql id]
  (jdbc/with-transaction [tx ds]
    (jdbc/execute! tx ["SET LOCAL session_replication_role = replica"])
    (jdbc/execute! tx [sql id])))

(defn- asks-for-a-full-sync!
  "Run one sync that must ask for a full sync. Then download everything, so the
   next test starts with two equal peers."
  []
  (is (true? (:full-sync-required (client/sync-now!))) "the sync asks for a full sync")
  (is (= :idle (:state (client/choose-full-sync! :download)))))

(deftest a-lost-row-is-found-in-the-first-sync-after-the-transaction
  (when (e2e?)
    (let [{:keys [a]} (synced-library!)
          lost (topic! a "lost on the desktop")]
      (sync!)
      (lose! db/ds "DELETE FROM topics WHERE id = ?" lost)
      (let [added (during-a-long-transaction
                    (fn []
                      (let [added (web-topic! "added on the web")]
                        (sync!)
                        added)))]
        (asks-for-a-full-sync!)
        (is (= {added nil lost a} (tree added lost)) "the full sync brings both back")))))

(deftest a-long-transaction-does-not-hide-a-lost-row-in-a-table-with-no-change-of-the-web
  (when (e2e?)
    (let [{:keys [a b in-a in-b in-g]} (synced-library!)
          _ (lose! @server-ds "DELETE FROM flashcards WHERE id = ?" in-g)
          card (during-a-long-transaction
                 (fn []
                   (web-topic! "added on the web")
                   ;; The upload of this card is after the start of the transaction, but this
                   ;; desktop has the card. So the card does not make the check wait.
                   (let [card (card! b "added on the desktop")]
                     (asks-for-a-full-sync!)
                     card)))]
      (sync!)
      (is (= {in-a a in-b a card a} (roots in-a in-b in-g card))))))
