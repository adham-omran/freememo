(ns freememo.page-title-read-test
  "Owner-scoped title reads behind the tab title
   (plans/reactive-page-title.md §2).

   Needs PostgreSQL."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.curriculum :as curriculum]
            [freememo.db :as db]
            [freememo.page-title :as page-title]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(def ^:private opts {:builder-fn rs/as-unqualified-maps})

(defn- create-user! []
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
          (str "page-title-test-" (random-uuid))
          (str (random-uuid) "@example.test")]
         opts)))

(defn- create-topic! [user-id title]
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO topics (user_id, kind, title) VALUES (?, 'basic', ?) RETURNING id"
          user-id title]
         opts)))

(defn- create-curriculum! [user-id title]
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO curricula (user_id, title, daily_minutes) VALUES (?, ?, 30) RETURNING id"
          user-id title]
         opts)))

(deftest a-topic-title-reads-only-for-its-owner
  (let [owner (create-user!)
        stranger (create-user!)]
    (try
      (let [topic-id (create-topic! owner "Thermodynamics")]
        (testing "the owner reads the title"
          (is (= "Thermodynamics" (db/get-topic-title-for-user owner topic-id))))
        (testing "another user reads nil"
          (is (nil? (db/get-topic-title-for-user stranger topic-id))))
        (testing "a missing id reads nil"
          (is (nil? (db/get-topic-title-for-user owner Long/MAX_VALUE))))
        (testing "a topic staged for deletion reads nil"
          (is (some? (db/stage-topic-for-deletion! owner topic-id)))
          (is (nil? (db/get-topic-title-for-user owner topic-id)))))
      (finally
        (jdbc/execute! db/ds ["DELETE FROM users WHERE id IN (?, ?)" owner stranger])))))

(deftest a-curriculum-title-reads-only-for-its-owner
  (let [owner (create-user!)
        stranger (create-user!)]
    (try
      (let [curriculum-id (create-curriculum! owner "Physics I")]
        (testing "the owner reads the title"
          (is (= "Physics I" (curriculum/curriculum-title owner curriculum-id))))
        (testing "another user reads nil"
          (is (nil? (curriculum/curriculum-title stranger curriculum-id))))
        (testing "a missing id reads nil"
          (is (nil? (curriculum/curriculum-title owner Long/MAX_VALUE))))
        (testing "a curriculum staged for deletion reads nil"
          (curriculum/stage-curriculum-for-deletion! owner curriculum-id)
          (is (nil? (curriculum/curriculum-title owner curriculum-id)))))
      (finally
        (jdbc/execute! db/ds ["DELETE FROM users WHERE id IN (?, ?)" owner stranger])))))

(defn- create-card! [topic-id root-id question]
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO flashcards (kind, question, answer, topic_id, root_topic_id)
           VALUES ('basic', ?, 'A', ?, ?) RETURNING id"
          question topic-id root-id]
         opts)))

(deftest a-card-reads-only-for-its-owner
  ;; The Card Page route and its tab title (plans/supermemo-like-view-of-cards.md D3).
  (let [owner (create-user!)
        stranger (create-user!)]
    (try
      (let [root-id (create-topic! owner "Thermodynamics")
            card-id (create-card! root-id root-id "<p>What is entropy?</p>")]
        (testing "the owner reads the card and its title"
          (is (= card-id (:flashcards/id (db/get-card-for-user owner card-id))))
          (is (= "What is entropy? (Basic card)"
                 (page-title/card-title* 0 owner card-id))))
        (testing "another user, a missing id and a word read nil"
          (is (nil? (db/get-card-for-user stranger card-id)))
          (is (nil? (page-title/card-title* 0 stranger card-id)))
          (is (nil? (db/get-card-for-user owner Integer/MAX_VALUE)))
          (is (nil? (page-title/card-title* 0 owner 'abc))))
        (testing "a card whose document is staged for deletion reads nil"
          (is (some? (db/stage-topic-for-deletion! owner root-id)))
          (is (nil? (db/get-card-for-user owner card-id)))))
      (finally
        (jdbc/execute! db/ds ["DELETE FROM users WHERE id IN (?, ?)" owner stranger])))))
