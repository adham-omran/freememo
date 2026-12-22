(ns freememo.kg-question-order-db-test
  "The order of the question bank against PostgreSQL. A synced id is not a time
   (.claude/rules/synced-ids.md), so the bank sorts by the time that a peer made
   the question."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.db :as db]
            [freememo.synced-row :refer [desktop-id insert-synced!]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(def ^:private day (* 24 60))

(defn- with-user
  "Call `f` with the id of a new user, then delete the user and the questions."
  [f]
  (let [tag (str "kg-order-" (random-uuid))
        user-id (:id (jdbc/execute-one! db/ds
                       ["INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
                        tag (str tag "@example.test")]
                       {:builder-fn rs/as-unqualified-maps}))]
    (try (f user-id)
      (finally (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id])))))

(defn- insert-question!
  "A question that a peer made `minutes-ago`. The clock of the peer is
   `zone-hours` ahead of the server, 0 by default. A nil `id` takes the server's
   next id. Returns the id."
  ([user-id id minutes-ago] (insert-question! user-id id minutes-ago 0))
  ([user-id id minutes-ago zone-hours]
   (insert-synced! "kg_questions"
     (cond-> {:user_id user-id :kind "atomic" :question "Q" :reference_answer "A"}
       id (assoc :id id))
     minutes-ago zone-hours)))

(defn- bank-ids [user-id]
  (mapv :id (db/get-kg-questions user-id "approved" nil)))

(deftest ^:db the-newest-question-comes-first
  (if-not (db-up?)
    (println "SKIP the-newest-question-comes-first — no database")
    (do (db/setup-schema)
        (testing "a desktop made the older question, so it has the larger id"
          (with-user
            (fn [user-id]
              (let [older (insert-question! user-id (desktop-id) (* 30 day))
                    newer (insert-question! user-id nil 10)]
                (is (= [newer older] (bank-ids user-id)))))))
        (testing "a desktop east of the server made a question an hour before the server did"
          (with-user
            (fn [user-id]
              (let [older (insert-question! user-id (desktop-id) 120 3)
                    newer (insert-question! user-id nil 60)]
                (is (= [newer older] (bank-ids user-id))))))))))

(defn- insert-questions!
  "Six questions, one for each of the last six days, that a desktop and the
   server made in turn. Returns the ids, newest first."
  [user-id]
  (vec (for [n (range 6)]
         (insert-question! user-id (when (even? n) (desktop-id)) (* n day)))))

(deftest ^:db pages-hold-each-question-once
  (if-not (db-up?)
    (println "SKIP pages-hold-each-question-once — no database")
    (do (db/setup-schema)
        (testing "a write between two page reads moves no question to another page"
          (with-user
            (fn [user-id]
              (let [made (insert-questions! user-id)
                    first-page (subvec (bank-ids user-id) 0 3)]
                ;; A flag gives the row a new mtime. One row of each page gets it.
                (db/set-kg-questions-flag! user-id [(first made) (peek made)] :flagged true)
                (let [second-page (subvec (bank-ids user-id) 3 6)]
                  (is (= made (into first-page second-page)))))))))))

(deftest ^:db questions-with-one-time-go-by-id
  (if-not (db-up?)
    (println "SKIP questions-with-one-time-go-by-id — no database")
    (do (db/setup-schema)
        (testing "the id breaks a tie, so each read gives the same order"
          (with-user
            (fn [user-id]
              (let [made (insert-questions! user-id)]
                (jdbc/execute! db/ds
                  ["UPDATE kg_questions SET created_at = '2026-01-01' WHERE user_id = ?" user-id])
                (is (= (sort > made) (bank-ids user-id))))))))))
