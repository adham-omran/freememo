(ns freememo.getting-started-progress-test
  "DB-backed checks for the getting-started queries
   (plans/getting-started-checklist.md 6.3). The properties under test are the
   SQL: which rows count as a done step, and which topic a \"Show me\" opens.

   SKIPs (not fails) when no database is reachable, like
   `anki-settings-snapshot-test`. Every test creates its own user."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.db :as db]
            [freememo.sync-schema :as sync-schema]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(defn- one [sql & params]
  (jdbc/execute-one! db/ds (into [sql] params) {:builder-fn rs/as-unqualified-maps}))

(defn- new-user! []
  (let [tag (str "getting-started-" (System/nanoTime))]
    (:id (one "INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
           tag (str tag "@example.test")))))

(defn- new-topic! [attrs]
  (:topics/id (db/create-topic! attrs)))

(defn- new-card! [topic-id root-id]
  (:id (one "INSERT INTO flashcards (topic_id, root_topic_id, kind, question, answer)
             VALUES (?, ?, 'basic', ?, 'a') RETURNING id"
         topic-id root-id (str "q-" (System/nanoTime)))))

(defn- stage-for-deletion! [uid topic-id]
  (let [undo-id (:id (one "INSERT INTO undo_log (user_id, action_type, entity_type, entity_refs, snapshot)
                           VALUES (?, 'delete-document', 'document', '[]'::jsonb, '{}'::jsonb)
                           RETURNING id" uid))]
    (one "UPDATE topics SET staged_delete_id = ? WHERE id = ?" undo-id topic-id)))

(deftest ^:db a-new-account-has-done-nothing
  (if-not (db-up?)
    (println "SKIP a-new-account-has-done-nothing — no database")
    (do (db/setup-schema)
        (let [uid (new-user!)]
          (is (= {:imported? false :read? false :extracted? false
                  :carded? false :reviewed? false :anki-pushed? false}
                 (db/get-getting-started-progress uid)))
          (is (= {:text-topic-id nil :extract-id nil :pdf-id nil :carded-root-id nil}
                 (db/get-getting-started-targets uid)))))))

(deftest ^:db each-step-reads-its-own-row
  (if-not (db-up?)
    (println "SKIP each-step-reads-its-own-row — no database")
    (do (db/setup-schema)
        (let [uid (new-user!)
              root (new-topic! {:user-id uid :kind "epub" :title "Book"})
              chapter (new-topic! {:user-id uid :kind "basic" :title "Chapter"
                                   :parent-id root :content "<p>Chapter text</p>"})]
          (testing "an import makes a root, and an EPUB chapter is not an extract"
            (let [p (db/get-getting-started-progress uid)]
              (is (:imported? p))
              (is (not (:extracted? p)))))
          (testing "Extract marks its topic, and Show me opens it"
            (let [extract (new-topic! {:user-id uid :kind "basic" :title "Extract"
                                       :parent-id chapter :content "<p>Kept</p>"
                                       :extract? true})
                  targets (db/get-getting-started-targets uid)]
              (is (:extracted? (db/get-getting-started-progress uid)))
              (is (= extract (:extract-id targets)))
              (is (= extract (:text-topic-id targets)))))
          (testing "a Learn Next counts as read"
            (one "INSERT INTO topic_repetitions
                    (topic_id, user_id, event_type, status_before,
                     interval_days_before, a_factor_before)
                  VALUES (?, ?, 'advance', 'active', 1, 2) RETURNING id" chapter uid)
            (is (:read? (db/get-getting-started-progress uid))))
          (testing "a card, its Quiz review and its Anki push each count"
            (let [card (new-card! chapter root)]
              (is (:carded? (db/get-getting-started-progress uid)))
              (is (= root (:carded-root-id (db/get-getting-started-targets uid))))
              (one "INSERT INTO kg_reviews
                      (user_id, flashcard_id, ord, rating, state_before, state_after,
                       reps_before, grade_source)
                    VALUES (?, ?, 0, 3, 0, 1, 0, 'self') RETURNING id" uid card)
              (is (:reviewed? (db/get-getting-started-progress uid)))
              (is (not (:anki-pushed? (db/get-getting-started-progress uid))))
              (one "UPDATE flashcards SET anki_note_id = 42 WHERE id = ? RETURNING id" card)
              (is (:anki-pushed? (db/get-getting-started-progress uid)))))))))

(deftest ^:db a-staged-document-counts-for-nothing
  (if-not (db-up?)
    (println "SKIP a-staged-document-counts-for-nothing — no database")
    (do (db/setup-schema)
        (let [uid (new-user!)
              root (new-topic! {:user-id uid :kind "pdf" :title "Paper"})]
          (new-card! root root)
          (is (= root (:pdf-id (db/get-getting-started-targets uid))))
          (stage-for-deletion! uid root)
          (let [p (db/get-getting-started-progress uid)
                targets (db/get-getting-started-targets uid)]
            (is (not (:imported? p)))
            (is (not (:carded? p)))
            (is (nil? (:pdf-id targets)))
            (is (nil? (:carded-root-id targets))))))))

(defn- insert-synced!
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

(defn- desktop-id
  "An id from a random desktop block, so two runs do not collide."
  []
  (+ sync-schema/client-id-floor
    (* sync-schema/block-size (+ 1000 (rand-int 1000000)))))

(def ^:private day (* 24 60))

(deftest ^:db an-old-desktop-topic-is-not-the-newest
  (if-not (db-up?)
    (println "SKIP an-old-desktop-topic-is-not-the-newest — no database")
    (do (db/setup-schema)
        (doseq [[target attrs] {:text-topic-id {:kind "basic" :content_text "Text"}
                                :extract-id {:kind "basic" :content_text "Text" :is_extract true}
                                :pdf-id {:kind "pdf"}}]
          (testing target
            (let [uid (new-user!)
                  topic (assoc attrs :user_id uid :title "Topic")]
              (insert-synced! "topics" (assoc topic :id (desktop-id)) (* 30 day) 0)
              (let [today (insert-synced! "topics" topic 10 0)]
                (is (= today (target (db/get-getting-started-targets uid)))))))))))

(deftest ^:db an-old-desktop-card-is-not-the-newest
  (if-not (db-up?)
    (println "SKIP an-old-desktop-card-is-not-the-newest — no database")
    (do (db/setup-schema)
        (let [uid (new-user!)
              new-root! #(new-topic! {:user-id uid :kind "epub" :title %})
              ;; The document of the new card is the older one, so only the
              ;; time of the card can pick it.
              today-root (new-root! "Card from today")
              old-root (new-root! "Card from last month")
              card (fn [root-id] {:topic_id root-id :root_topic_id root-id :kind "basic"
                                  :question "Q" :answer "A"})]
          (insert-synced! "flashcards" (assoc (card old-root) :id (desktop-id)) (* 30 day) 0)
          (insert-synced! "flashcards" (card today-root) 10 0)
          (is (= today-root (:carded-root-id (db/get-getting-started-targets uid))))))))

(deftest ^:db the-newest-topic-is-the-one-made-last
  (if-not (db-up?)
    (println "SKIP the-newest-topic-is-the-one-made-last — no database")
    (do (db/setup-schema)
        (let [;; Each topic is [minutes ago, zone hours, options for insert-synced!].
              ;; Returns the index of the topic that is the target.
              newest (fn [& topics]
                       (let [uid (new-user!)
                             ids (mapv (fn [[minutes-ago zone-hours & opts]]
                                         (apply insert-synced! "topics"
                                           (cond-> {:user_id uid :kind "basic" :title "Topic"
                                                    :content_text "Text"}
                                             (:desktop? (apply hash-map opts)) (assoc :id (desktop-id)))
                                           minutes-ago zone-hours opts))
                                   topics)]
                         (.indexOf ^java.util.List ids
                           (:text-topic-id (db/get-getting-started-targets uid)))))]
          (testing "a desktop east of the server made a topic an hour before the server did"
            (is (= 1 (newest [120 3 :desktop? true] [60 0]))))
          (testing "a later write to an old topic does not make it new"
            (is (= 1 (newest [(* 30 day) 0 :desktop? true :changed-minutes-ago 0] [10 0])))
            (is (= 1 (newest [120 0 :changed-minutes-ago 0] [60 0 :changed-minutes-ago 30]))))
          (testing "a topic from before sync has no true mtime, and keeps its own time"
            (is (= 1 (newest [(* 30 day) 0] [10 0 :before-sync? true])))
            (is (= 0 (newest [10 0 :before-sync? true]
                       [(* 30 day) 0 :before-sync? true]))))))))

(deftest ^:db topics-of-one-import-and-one-peer-fall-back-to-the-id
  (if-not (db-up?)
    (println "SKIP topics-of-one-import-and-one-peer-fall-back-to-the-id — no database")
    (do (db/setup-schema)
        (let [uid (new-user!)
              root (new-topic! {:user-id uid :kind "pdf" :title "Paper"})
              ;; One transaction gives all its rows the same created_at.
              pages (jdbc/with-transaction [tx db/ds]
                      (mapv #(:topics/id (db/insert-topic! tx {:user-id uid :kind "basic" :title "Page"
                                                               :parent-id root :page-number %
                                                               :content "<p>Page text</p>"}))
                        [1 2 3]))]
          (is (= (peek pages) (:text-topic-id (db/get-getting-started-targets uid))))
          (testing "also after a later write to the first page"
            (one "UPDATE topics SET last_review_at = now() WHERE id = ? RETURNING id" (first pages))
            (is (= (peek pages) (:text-topic-id (db/get-getting-started-targets uid)))))))))
