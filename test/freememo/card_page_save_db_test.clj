(ns freememo.card-page-save-db-test
  "A Card Page save writes one card version per visit, reads unsynced, and
   refuses another account's card
   (plans/supermemo-like-view-of-cards/issues/05-basic-and-cloze-card-page-edits-save-themselves.md,
   ADR-0011, D26).

   Needs PostgreSQL. The tests SKIP (not fail) when no database is reachable,
   as `card_versioned_flag_db_test` does. Run by hand with DB_PORT
   (test/CLAUDE.md). Each test makes its own user, topic and card, and deletes
   the user after."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [next.jdbc :as jdbc]
   [next.jdbc.result-set :as rs]
   [freememo.card-page-save :as save]
   [freememo.card-visit :as card-visit]
   [freememo.db :as db]
   [freememo.save-order :as save-order]))

(def ^:private plain {:builder-fn rs/as-unqualified-maps})

(use-fixtures :each (fn [f] (card-visit/reset-visits!) (save-order/reset-entries!) (f)))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(defn- one [sql & params]
  (jdbc/execute-one! db/ds (into [sql] params) plain))

(defn- with-card
  [f]
  (let [tag (str "card-page-save-" (System/nanoTime))
        uid (:id (one "INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
                   tag (str tag "@example.test")))]
    (try
      (let [topic (:id (one "INSERT INTO topics (user_id, title, kind)
                             VALUES (?, 'card page save', 'basic') RETURNING id" uid))
            card (:id (one "INSERT INTO flashcards (topic_id, root_topic_id, kind, question, answer,
                                                    anki_note_id)
                            VALUES (?, ?, 'basic', '<p>q0</p>', '<p>a0</p>', 1) RETURNING id"
                        topic topic))]
        (db/restamp-card-digests! db/ds [card])
        (one "UPDATE flashcards SET local_baseline_digest = local_current_digest WHERE id = ?" card)
        (f {:user-id uid :card-id card}))
      (finally
        (one "DELETE FROM topics WHERE user_id = ?" uid)
        (one "DELETE FROM users WHERE id = ?" uid)))))

(defn- version-count [card-id]
  (:n (one "SELECT count(*)::int AS n FROM card_versions
            WHERE scope_type = 'card' AND scope_id = ?" card-id)))

(defn- save! [user-id card-id seq answer & {:keys [end-visit?]}]
  (save/save-card-page-edit!* user-id
    (cond-> {:card-id card-id :client-id "page-load" :edit-seq seq :edit-id (str "e" seq)
             :fields {:question "<p>q0</p>" :answer answer :cloze ""}}
      end-visit? (assoc :end-visit? true))))

(deftest one-version-per-visit-and-the-card-reads-unsynced
  (if-not (db-up?)
    (println "SKIP card-page-save-db-test: no database")
    (with-card
      (fn [{:keys [user-id card-id]}]
        (let [r1 (save! user-id card-id 1 "<p>a1</p>")
              r2 (save! user-id card-id 2 "<p>a12</p>")]
          (is (= [true true] [(:success r1) (:success r2)]))
          (is (:bump? r2))
          (is (= "<p>a12</p>" (get-in r2 [:stored :answer])))
          (is (= 1 (version-count card-id)) "two saves in one visit"))
        (testing "an older seq is dropped"
          (is (:superseded (save! user-id card-id 1 "<p>old</p>")))
          (is (= "<p>a12</p>" (:answer (one "SELECT answer FROM flashcards WHERE id = ?" card-id)))))
        (testing "leaving ends the visit, and the next save writes a second version"
          (save! user-id card-id 3 "<p>a123</p>" :end-visit? true)
          (save! user-id card-id 4 "<p>a1234</p>")
          (is (= 2 (version-count card-id))))
        (is (:unsynced (one "SELECT local_current_digest <> local_baseline_digest AS unsynced
                             FROM flashcards WHERE id = ?" card-id))
            "the digest changed, so the card reads unsynced (D26)")))))

(deftest another-accounts-card-is-refused
  (if-not (db-up?)
    (println "SKIP card-page-save-db-test: no database")
    (with-card
      (fn [{:keys [card-id]}]
        (let [r (save! -1 card-id 1 "<p>x</p>")]
          (is (false? (:success r)))
          (is (= "<p>a0</p>" (:answer (one "SELECT answer FROM flashcards WHERE id = ?" card-id)))))))))

;; --- an Occlusion group (ticket 07) -------------------------------------------

(def ^:private occ-geometry
  {:width 100 :height 80 :rects [{:x 1 :y 1 :w 10 :h 10 :gid "a"}
                                 {:x 30 :y 30 :w 10 :h 10 :gid "b"}]})

(defn- with-occlusion-group
  [f]
  (let [tag (str "card-page-occ-" (System/nanoTime))
        uid (:id (one "INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
                   tag (str tag "@example.test")))]
    (try
      (let [topic (:id (one "INSERT INTO topics (user_id, title, kind)
                             VALUES (?, 'card page occlusion', 'basic') RETURNING id" uid))
            media (:id (one "INSERT INTO media (user_id, kind, bytes, mime_type, sha256, byte_size)
                             VALUES (?, 'image', '\\x00'::bytea, 'image/png', ?, 1) RETURNING id"
                         uid (apply str (repeat 64 "a"))))
            {:keys [group-id ids]} (db/insert-occlusion-group!
                                     {:topic-id topic :root-topic-id topic :image-media-id media
                                      :mode "hide-one" :geometry occ-geometry
                                      :io-fields {:header "<p>H</p>"}})]
        (one "UPDATE flashcards SET anki_note_id = id WHERE occlusion_group_id = ?" group-id)
        (db/restamp-card-digests! db/ds ids)
        (one "UPDATE flashcards SET local_baseline_digest = local_current_digest
              WHERE occlusion_group_id = ?" group-id)
        (f {:user-id uid :group-id group-id :card-ids ids}))
      (finally
        (one "DELETE FROM topics WHERE user_id = ?" uid)
        (one "DELETE FROM users WHERE id = ?" uid)))))

(defn- occ-save! [user-id card-id seq header & {:keys [end-visit?]}]
  (save/save-card-page-edit!* user-id
    (cond-> {:card-id card-id :client-id "page-load" :edit-seq seq :edit-id (str "o" seq)
             :fields {:header header :footer "" :remarks "<p>R</p>" :sources ""
                      :extra1 "" :extra2 ""}}
      end-visit? (assoc :end-visit? true))))

(deftest an-occlusion-text-save-keeps-the-masks-and-versions-the-group
  (if-not (db-up?)
    (println "SKIP card-page-save-db-test: no database")
    (with-occlusion-group
      (fn [{:keys [user-id group-id card-ids]}]
        (let [geometry-before (:geometry (one "SELECT geometry::text AS geometry
                                               FROM occlusion_groups WHERE id = ?" group-id))
              versions #(:n (one "SELECT count(*)::int AS n FROM card_versions
                                  WHERE scope_type = 'occlusion_group' AND scope_id = ?" group-id))
              card (first card-ids)]
          (is (:success (occ-save! user-id card 1 "<p>H1</p>")))
          (is (:success (occ-save! user-id card 2 "<p>H12</p>")))
          (is (= 1 (versions)) "two saves in one visit write one group version")
          (is (= geometry-before (:geometry (one "SELECT geometry::text AS geometry
                                                  FROM occlusion_groups WHERE id = ?" group-id)))
              "the masks are kept")
          (is (= #{"<p>H12</p>"}
                 (set (map :h (jdbc/execute! db/ds
                                ["SELECT io_fields->>'header' AS h FROM flashcards
                                  WHERE occlusion_group_id = ?" group-id] plain))))
              "every card of the group gets the text")
          (is (every? :unsynced
                (jdbc/execute! db/ds
                  ["SELECT local_current_digest <> local_baseline_digest AS unsynced
                    FROM flashcards WHERE occlusion_group_id = ?" group-id] plain))
              "the digest is restamped, so each card reads unsynced")
          (occ-save! user-id card 3 "<p>H123</p>" :end-visit? true)
          (occ-save! user-id card 4 "<p>H1234</p>")
          (is (= 2 (versions)) "a save after leaving writes a second group version"))))))
