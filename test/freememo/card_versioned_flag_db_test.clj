(ns freememo.card-versioned-flag-db-test
  "`db/update-flashcard-versioned!` with the write-version flag off writes no
   `card_versions` row and still changes the card's digest
   (plans/supermemo-like-view-of-cards/issues/01-card-saves-keep-their-order-and-write-one-version-per-visit.md,
   ADR-0011).

   Needs PostgreSQL. The tests SKIP (not fail) when no database is reachable,
   as `flashcard_dedupe_test` does. Run by hand with DB_PORT (test/CLAUDE.md).
   Each test makes its own user, topic and card, and deletes the user after."
  (:require
   [clojure.test :refer [deftest is testing]]
   [next.jdbc :as jdbc]
   [next.jdbc.result-set :as rs]
   [freememo.db :as db]))

(def ^:private plain {:builder-fn rs/as-unqualified-maps})

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(defn- one [sql & params]
  (jdbc/execute-one! db/ds (into [sql] params) plain))

(defn- with-card
  "Call `f` with `{:user-id :card-id}` of a fresh basic card, then delete the
   user (topics, cards and versions cascade)."
  [f]
  (let [tag (str "visit-flag-" (System/nanoTime))
        uid (:id (one "INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
                   tag (str tag "@example.test")))]
    (try
      (let [topic (:id (one "INSERT INTO topics (user_id, title, kind)
                             VALUES (?, 'visit flag', 'basic') RETURNING id" uid))
            card (:id (one "INSERT INTO flashcards (topic_id, root_topic_id, kind, question, answer)
                            VALUES (?, ?, 'basic', 'q0', 'a0') RETURNING id" topic topic))]
        (db/restamp-card-digests! db/ds [card])
        (f {:user-id uid :card-id card}))
      (finally
        (one "DELETE FROM topics WHERE user_id = ?" uid)
        (one "DELETE FROM users WHERE id = ?" uid)))))

(defn- version-count [card-id]
  (:n (one "SELECT count(*)::int AS n FROM card_versions
            WHERE scope_type = 'card' AND scope_id = ?" card-id)))

(defn- card-row [card-id]
  (one "SELECT answer, local_current_digest, updated_at FROM flashcards WHERE id = ?" card-id))

(deftest the-flag-off-writes-no-version-and-still-restamps-the-digest
  (if-not (db-up?)
    (println "SKIP card-versioned-flag-db-test: no database")
    (with-card
      (fn [{:keys [user-id card-id]}]
        ;; A new card has no updated_at, and a comparison with NULL is NULL.
        (one "UPDATE flashcards SET updated_at = now() - interval '1 hour' WHERE id = ?" card-id)
        (let [before (card-row card-id)]
          (is (= {:updated? true :versioned? false}
                 (db/update-flashcard-versioned! user-id card-id {:answer "a1"}
                   {:write-version? false})))
          (let [after (card-row card-id)]
            (is (zero? (version-count card-id)))
            (is (= "a1" (:answer after)))
            (is (not= (:local_current_digest before) (:local_current_digest after)))
            (is (:later (one "SELECT updated_at > ? AS later FROM flashcards WHERE id = ?"
                          (:updated_at before) card-id)))))))))

(deftest the-flag-on-and-the-old-arity-write-one-version-per-change
  (if-not (db-up?)
    (println "SKIP card-versioned-flag-db-test: no database")
    (with-card
      (fn [{:keys [user-id card-id]}]
        (is (= {:updated? true :versioned? true}
               (db/update-flashcard-versioned! user-id card-id {:answer "a1"}
                 {:write-version? true})))
        (is (= {:updated? true :versioned? true}
               (db/update-flashcard-versioned! user-id card-id {:answer "a2"})))
        (testing "one visit: a version on its first save, none on the next"
          (db/update-flashcard-versioned! user-id card-id {:answer "a3"} {:write-version? true})
          (db/update-flashcard-versioned! user-id card-id {:answer "a4"} {:write-version? false}))
        (is (= 3 (version-count card-id)))))))
