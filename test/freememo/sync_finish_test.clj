(ns freememo.sync-finish-test
  "The row count check of `sync-server/finish-handler`
   (plans/electron-local-db-sync.md 2.6, plans/sync-correctness ticket 03).

   Each test takes the counts of a client that has everything below `to`. Then it
   changes the server, and asks for the check with these counts. Needs PostgreSQL
   with the server schema on `db/ds`. The tests skip when it is down."
  (:require [clojure.test :refer [deftest is testing]]
            [cheshire.core :as json]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.db :as db]
            [freememo.desktop-auth :as auth]
            [freememo.sync-server :as server])
  (:import [java.io ByteArrayInputStream]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT freememo_sync_peer()"]) true (catch Exception _ false)))

(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))

(defn- account!
  "A user in its trial, with a token. Returns {:user :token}."
  []
  (let [u (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "finish-" (System/nanoTime))))
        token (str "finish-token-" u "-" (System/nanoTime))]
    (one "INSERT INTO desktop_tokens (user_id, token_hash) VALUES (?, ?)" u (auth/sha256-hex token))
    (one "INSERT INTO desktop_accounts (user_id, scm) VALUES (?, 'finish')" u)
    {:user u :token token}))

(defn- topic! [u title]
  (:id (one "INSERT INTO topics (user_id, title) VALUES (?, ?) RETURNING id" u title)))

(defn- client-now!
  "A client that just downloaded everything of the account.
   Post: {:counts :to}, and every later write has a usn at or after `:to`."
  [{:keys [user]}]
  (let [written (:x (one "SELECT pg_current_xact_id()::text::bigint AS x"))
        deadline (+ (System/currentTimeMillis) 20000)]
    ;; Another session can hold `to` back.
    (while (and (<= (server/snapshot-xmin db/ds) written) (< (System/currentTimeMillis) deadline))
      (Thread/sleep 20))
    {:counts (server/server-counts db/ds user {}) :to (server/snapshot-xmin db/ds)}))

(defn- finish! [{:keys [token]} body]
  (let [response (server/finish-handler
                   {:request-method :post
                    :headers {"authorization" (str "Bearer " token)}
                    :body (ByteArrayInputStream. (.getBytes (json/generate-string body) "UTF-8"))})]
    (assert (= 200 (:status response)) (str "HTTP " (:status response) " " (:body response)))
    (json/parse-string (:body response))))

(deftest a-row-that-the-client-cannot-have-yet-is-no-mismatch
  (when (db-up?)
    (let [{:keys [user] :as account} (account!)
          _ (topic! user "T")
          client (client-now! account)]
      (is (= {"ok" true} (finish! account client)))
      (topic! user "added later")
      (is (= {"ok" true} (finish! account client)))
      (testing "but it is one for an older client, which sends no `to`"
        (is (= {"ok" false "mismatches" {"topics" [1 2]}} (finish! account (dissoc client :to))))))))

(defn- media! [u]
  (:id (one "INSERT INTO media (user_id, kind, mime_type, byte_size, bytes, sha256)
             VALUES (?, 'image', 'image/png', 1, 'x', encode(sha256(random()::text::bytea), 'hex')) RETURNING id" u)))

(defn- card! [topic question & [more]]
  (:id (one "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind, occlusion_group_id, score_group_id)
             VALUES (?, ?, ?, 'a', ?, ?, ?) RETURNING id"
         topic topic question (:kind more "basic") (:occlusion more) (:score more))))

(defn- library!
  "Document D with a card of each kind, and one with a history and a schedule.
   Returns {:document :card}. No other row belongs to `:card`."
  [u]
  (let [d (topic! u "D")
        mask (:id (one "INSERT INTO occlusion_groups (image_media_id, anki_key, mode, geometry) VALUES (?, 'k', 'hide-one', '{}')
                        RETURNING id" (media! u)))
        score (:id (one "INSERT INTO score_groups (clip_media_id, anki_key, start_ms, end_ms, geometry) VALUES (?, 'k', 0, 1, '{}')
                         RETURNING id" (media! u)))
        studied (card! d "studied")]
    (card! d "mask" {:kind "occlusion" :occlusion mask})
    (card! d "score" {:kind "score" :score score})
    (one "INSERT INTO card_versions (root_topic_id, scope_type, scope_id, kind, question, answer)
          VALUES (?, 'card', ?, 'basic', 'old', 'a')" d studied)
    (one "INSERT INTO card_schedules (flashcard_id, ord) VALUES (?, 0)" studied)
    {:document d :card (card! d "plain")}))

(deftest a-delete-that-the-client-cannot-have-yet-is-no-mismatch
  (when (db-up?)
    (let [{:keys [user] :as account} (account!)
          {:keys [document]} (library! user)
          client (client-now! account)]
      (one "DELETE FROM topics WHERE id = ?" document)
      (is (= #{"topics" "flashcards" "card_versions" "card_schedules" "occlusion_groups" "score_groups"}
             (set (keys (get (finish! account (dissoc client :to)) "mismatches"))))
        "the delete changes the count of each of these tables")
      (is (= {"ok" true} (finish! account client))))))

(defn- lose!
  "Delete a row with no trigger, so nothing says that it is gone."
  [sql id]
  (jdbc/with-transaction [tx db/ds]
    (jdbc/execute! tx ["SET LOCAL session_replication_role = replica"])
    (jdbc/execute! tx [sql id])))

(deftest a-lost-row-is-a-mismatch-while-another-table-changes
  (when (db-up?)
    (doseq [[side lose-card! mismatch] [["server" (fn [client card] (lose! "DELETE FROM flashcards WHERE id = ?" card) client) [4 3]]
                                        ["client" (fn [client _] (update-in client [:counts "flashcards"] dec)) [3 4]]]]
      (testing (str "lost on the " side)
        (let [{:keys [user] :as account} (account!)
              {:keys [card]} (library! user)
              client (client-now! account)]
          (topic! user "added later")
          (is (= {"ok" true} (finish! account client)) "the new topic alone is no mismatch")
          (is (= {"ok" false "mismatches" {"flashcards" mismatch}}
                (finish! account (lose-card! client card)))))))))

(deftest what-the-client-has-does-not-hide-a-lost-row
  (when (db-up?)
    (let [{:keys [user] :as account} (account!)
          other (account!)
          {:keys [document card]} (library! user)
          deleted-before (card! document "deleted before the download")
          others-document (topic! (:user other) "of another account")
          others-card (card! others-document "deleted")
          _ (one "DELETE FROM flashcards WHERE id = ?" deleted-before)
          client (client-now! account)
          upload (:usn (one "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                             VALUES (?, ?, 'uploaded', 'a', 'basic') RETURNING usn" document document))
          client (-> client (assoc :xids [upload]) (update-in [:counts "flashcards"] inc))]
      (card! others-document "added")
      (one "DELETE FROM flashcards WHERE id = ?" others-card)
      (is (= {"ok" true} (finish! account client)))
      (lose! "DELETE FROM flashcards WHERE id = ?" card)
      (is (= {"ok" false "mismatches" {"flashcards" [5 4]}} (finish! account client))
        "not its own upload, a change before `to`, or a change of another account"))))
