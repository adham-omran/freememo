(ns freememo.target-commands-test
  "plans/custom-context-menu.md §2: every queued target command has a server
   effect, and each effect checks ownership before it writes. The database
   tests print SKIP and pass when no PostgreSQL is reachable (the `db-up?`
   guard the other DB suites use)."
  (:require [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.commands :as commands]
            [freememo.db :as db]
            [freememo.optimistic :as opt]
            [freememo.target-commands]
            [freememo.undo :as undo]))

(deftest every-queued-target-command-has-a-server-effect
  (let [queued (for [[id entry] commands/registry
                     :when (and (:target entry) (= :queue (commands/exec-mode entry)))]
                 id)
        methods (set (keys (methods opt/run-command!)))]
    (is (seq queued))
    (doseq [id queued]
      (is (contains? methods id) (str id " has no run-command! method")))))

(deftest topmost-ids-drop-a-subject-whose-ancestor-is-a-subject
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D5: Dismiss,
  ;; Undismiss and Delete act on the topmost selected topics only. Database-free.
  (let [topmost #'freememo.target-commands/topmost-ids]
    (testing "a parent and its child reduce to the parent"
      (is (= [1] (topmost [1 2] {1 [] 2 [1]})))
      (is (= [1] (topmost [2 1] {1 [] 2 [1]}))))
    (testing "two unrelated topics both stay"
      (is (= [1 5] (topmost [1 5] {1 [] 5 [9]}))))
    (testing "a grandchild under a selected grandparent is dropped"
      (is (= [1] (topmost [3 1] {1 [] 3 [2 1]}))))
    (testing "the input order of the kept ids is preserved"
      (is (= [7 3 5] (topmost [7 3 4 5] {7 [] 3 [] 4 [3] 5 [8]}))))
    (testing "a repeated id is kept once, and an id with no ancestor entry stays"
      (is (= [4 6] (topmost [4 4 6] {4 []}))))))

(deftest a-partial-failure-names-how-many-topics-changed
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D13: the
  ;; action is not all-or-nothing, so a failure after some writes landed says
  ;; how many. Database-free.
  (let [message #'freememo.target-commands/partial-failure-message]
    (testing "with no earlier write the message is the write's own error"
      (is (= "That topic is not available."
             (message :dismiss 0 5 "That topic is not available.")))
      (is (= "Could not mark the topic done."
             (message :mark-topic-done 0 3 "Could not mark the topic done."))))
    (testing "after some writes landed it names both counts"
      (is (= "Dismissed 3 of 5 topics. Could not dismiss the next one."
             (message :dismiss 3 5 "That topic is not available.")))
      (is (= "Undismissed 2 of 4 topics. Could not undismiss the next one."
             (message :undismiss 2 4 "That topic is not available.")))
      (is (= "Marked 1 of 3 topics done. Could not mark the next one done."
             (message :mark-topic-done 1 3 "Could not mark the topic done.")))
      (is (= "Set the priority of 4 of 6 topics. Could not set the next one."
             (message :set-topic-priority 4 6 "Could not set the priority.")))
      (is (= "Moved 1 of 2 topics to top level. Could not move the next one."
             (message :move-topic-to-top-level 1 2 "Could not move the topic."))))
    (testing "a single-subject command never says \"of\""
      (doseq [command [:dismiss :undismiss :mark-topic-done :set-topic-priority
                       :move-topic-to-top-level]]
        (is (= "Could not do it." (message command 0 1 "Could not do it.")))))))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(def ^:private plain {:builder-fn rs/as-unqualified-maps})
(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) plain))

(defn- new-user! []
  (let [tag (str "target-cmd-" (System/nanoTime))]
    (:id (one "INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
           tag (str tag "@example.test")))))

(defn- new-topic! [uid title]
  (:id (one "INSERT INTO topics (user_id, parent_id, title, kind)
             VALUES (?, NULL, ?, 'basic') RETURNING id" uid title)))

(defn- new-child! [uid parent-id title]
  (:id (one "INSERT INTO topics (user_id, parent_id, title, kind)
             VALUES (?, ?, ?, 'basic') RETURNING id" uid parent-id title)))

(defn- dismissed? [id] (:dismissed (one "SELECT dismissed FROM topics WHERE id = ?" id)))

(defn- topic-row [id] (one "SELECT title, priority, staged_delete_id FROM topics WHERE id = ?" id))

(defn- run! [uid type payload]
  (opt/run-command! uid {:id (random-uuid) :type type :payload payload}))

(defn- target [id & {:as more}]
  (merge {:kind :topic :subjects [{:topic-id id}]} more))

(defmacro ^:private with-two-users [[owner other topic] & body]
  `(if-not (db-up?)
     (println "SKIP target-commands: no Postgres reachable.")
     (let [~owner (new-user!) ~other (new-user!) ~topic (new-topic! ~owner "Mine")]
       (try ~@body
            (finally
              (doseq [u# [~owner ~other]]
                (try (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" u#])
                     (catch Exception _# nil))))))))

(deftest ^:db rename-checks-the-owner
  (with-two-users [owner other topic]
    (testing "2.1.2: another user's topic is not renamed"
      (is (= :denied (db/rename-topic! other topic "Theirs")))
      (is (false? (:ok? (run! other :rename-topic (target topic :input "Theirs")))))
      (is (= "Mine" (:title (topic-row topic)))))
    (testing "the owner renames"
      (is (:ok? (run! owner :rename-topic (target topic :input "Renamed"))))
      (is (= "Renamed" (:title (topic-row topic)))))))

(deftest ^:db priority-is-clamped-to-its-range
  (with-two-users [owner _other topic]
    (testing "2.1.5: 150 saves as 100"
      (is (:ok? (run! owner :set-topic-priority (target topic :input 150))))
      (is (== 100 (:priority (topic-row topic)))))))

(deftest ^:db no-effect-writes-another-users-topic
  (with-two-users [owner other topic]
    (doseq [type [:mark-topic-done :dismiss :delete-topic :move-topic-to-top-level
                  :set-topic-priority]]
      (is (false? (:ok? (run! other type (target topic :input 1))))
        (str type " refuses a topic the user does not own")))
    (is (nil? (:staged_delete_id (topic-row topic))) "nothing was staged")
    (is (false? (:ok? (run! other :add-pin {:topic-id topic :media-id 1 :placement "front"}))))))

(deftest ^:db dismiss-acts-on-the-branch-of-a-nested-topic
  ;; plans/add-ability-to-dismiss-a-subtree-in-library-view.md D1, D7, and
  ;; docs/adr/0006-dismiss-marks-each-topic-in-the-branch.md.
  (with-two-users [owner other root]
    (let [chapter (new-child! owner root "Chapter")
          section (new-child! owner chapter "Section")
          extract (new-child! owner section "Extract")
          sibling (new-child! owner root "Sibling")]
      (testing "another user's Dismiss of a nested topic is refused and writes nothing"
        (is (false? (:ok? (run! other :dismiss (target chapter)))))
        (is (not-any? dismissed? [root chapter section extract sibling])))
      (testing "the owner dismisses a nested topic: its Branch only"
        (is (:ok? (run! owner :dismiss (target chapter))))
        (is (every? dismissed? [chapter section extract]))
        (is (not-any? dismissed? [root sibling])))
      (testing "another user's Undismiss of a nested topic is refused and writes nothing"
        (is (false? (:ok? (run! other :undismiss (target chapter)))))
        (is (every? dismissed? [chapter section extract])))
      (testing "Undismiss inside the Branch clears only its own Branch"
        (is (:ok? (run! owner :undismiss (target section))))
        (is (not-any? dismissed? [section extract]))
        (is (dismissed? chapter) "the parent keeps its own flag")
        (is (not-any? dismissed? [root sibling]))))))

(defn- repetitions [id event-type]
  (:n (one "SELECT count(*) AS n FROM topic_repetitions WHERE topic_id = ? AND event_type = ?"
        id event-type)))

(deftest ^:db dismiss-of-a-parent-and-its-child-writes-the-branch-once
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D5, story 25.
  (with-two-users [owner other root]
    (let [child (new-child! owner root "Child")
          grandchild (new-child! owner child "Grandchild")
          both {:kind :topic :subjects [{:topic-id child} {:topic-id root}]}]
      (testing "another user's topic among the owner's refuses before any write"
        (is (false? (:ok? (run! owner :dismiss {:kind :topic
                                                 :subjects [{:topic-id root}
                                                            {:topic-id (new-topic! other "Theirs")}]}))))
        (is (not-any? dismissed? [root child grandchild])))
      (testing "Dismiss of a parent and its child succeeds and dismisses the Branch once"
        (is (:ok? (run! owner :dismiss both)))
        (is (every? dismissed? [root child grandchild]))
        (is (= 1 (repetitions root "dismiss")))
        (is (zero? (repetitions child "dismiss"))))
      (testing "Undismiss of both restores the Branch"
        (is (:ok? (run! owner :undismiss both)))
        (is (not-any? dismissed? [root child grandchild]))
        (is (= 1 (repetitions root "undismiss")))
        (is (zero? (repetitions child "undismiss")))))))

(defn- status [id] (:status (one "SELECT status FROM topics WHERE id = ?" id)))

(deftest ^:db a-mark-done-that-fails-midway-says-how-many-changed
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D13, story 26.
  (with-two-users [owner _other first-topic]
    (let [second-topic (new-topic! owner "Second")
          third-topic (new-topic! owner "Third")
          real-done! db/done-topic!
          three {:kind :topic :subjects [{:topic-id first-topic}
                                         {:topic-id second-topic}
                                         {:topic-id third-topic}]}
          outcome (with-redefs [db/done-topic! (fn [uid id]
                                                 (when-not (= id second-topic)
                                                   (real-done! uid id)))]
                    (run! owner :mark-topic-done three))]
      (is (false? (:ok? outcome)))
      (is (= "Marked 1 of 3 topics done. Could not mark the next one done."
             (:error outcome)))
      (is (= "done" (status first-topic)) "the write before the failure stays")
      (is (not= "done" (status second-topic)))
      (is (not= "done" (status third-topic)) "no write runs after the failure"))))

(deftest ^:db one-priority-command-sets-every-subject
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D1, story 19.
  (with-two-users [owner _other root]
    (let [a (new-topic! owner "A")
          child (new-child! owner root "Child")
          three {:kind :topic :subjects [{:topic-id root} {:topic-id a} {:topic-id child}]
                 :input 150}]
      (is (:ok? (run! owner :set-topic-priority three)))
      (doseq [id [root a child]]
        (is (== 100 (:priority (topic-row id))) (str id " has the clamped priority"))))))

(defn- new-card! [topic-id root-id q]
  (:id (one "INSERT INTO flashcards (topic_id, root_topic_id, kind, question, answer)
             VALUES (?, ?, 'basic', ?, '<p>a</p>') RETURNING id" topic-id root-id q)))

(defn- new-file! [topic-id size]
  (one "INSERT INTO topic_files (topic_id, file_data, file_size, mime_type)
        VALUES (?, decode('ab', 'hex'), ?, 'application/pdf')" topic-id size))

(defn- card-count [root-id]
  (:n (one "SELECT count(*) AS n FROM flashcards WHERE root_topic_id = ?" root-id)))

(defn- usage [uid] (:usage_bytes (one "SELECT usage_bytes FROM users WHERE id = ?" uid)))

(defn- delete-entries [uid]
  (jdbc/execute! db/ds ["SELECT id, entity_refs FROM undo_log
                         WHERE user_id = ? AND action_type = 'delete-document'" uid]
    plain))

(deftest ^:db a-delete-of-two-documents-writes-one-undo-entry
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D3, stories 20 and 23.
  (with-two-users [owner _other a]
    (let [b (new-topic! owner "B")
          _ (new-card! a a "<p>a1</p>")
          _ (new-card! a a "<p>a2</p>")
          _ (new-card! b b "<p>b1</p>")
          _ (new-file! a 1000)
          _ (new-file! b 500)
          _ (jdbc/execute! db/ds ["UPDATE users SET usage_bytes = 1500 WHERE id = ?" owner])
          result (run! owner :delete-topic {:kind :topic
                                            :subjects [{:topic-id a} {:topic-id b}]})]
      (testing "the Delete succeeds and names both documents"
        (is (:ok? result))
        (is (= #{a b} (set (:deleted-topic-ids result)))))
      (testing "both documents are staged under one entry with two refs"
        (let [entries (delete-entries owner)
              entry-id (:id (first entries))]
          (is (= 1 (count entries)))
          (let [entry (db/get-undo-entry entry-id)]
            (is (= #{a b} (set (:entity_refs entry))))
            (is (= 3 (count (:cards (:snapshot entry)))) "the snapshot holds every deleted card"))
          (is (= entry-id (:staged_delete_id (topic-row a)) (:staged_delete_id (topic-row b))))
          (is (zero? (card-count a)))
          (is (zero? (card-count b)))
          (is (zero? (usage owner)) "the freed bytes of both documents")
          (testing "one undo restores both, their cards and their usage bytes"
            (is (:ok? (undo/undo-entry! owner entry-id)))
            (is (nil? (:staged_delete_id (topic-row a))))
            (is (nil? (:staged_delete_id (topic-row b))))
            (is (= 2 (card-count a)))
            (is (= 1 (card-count b)))
            (is (= 1500 (usage owner)))))))))

(deftest ^:db a-delete-of-a-document-and-its-extract-stages-the-document-once
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D5, story 25.
  (with-two-users [owner _other root]
    (let [extract (new-child! owner root "Extract")
          result (run! owner :delete-topic {:kind :topic
                                            :subjects [{:topic-id extract} {:topic-id root}]})
          entries (delete-entries owner)]
      (is (:ok? result))
      (is (= [root] (:deleted-topic-ids result)))
      (is (= 1 (count entries)))
      (is (= [root] (vec (:entity_refs (db/get-undo-entry (:id (first entries)))))))
      (is (some? (:staged_delete_id (topic-row root))))
      (is (= (:staged_delete_id (topic-row root)) (:staged_delete_id (topic-row extract)))))))

(deftest ^:db a-delete-naming-another-users-topic-writes-nothing
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md, "Server effects".
  (with-two-users [owner other mine]
    (let [theirs (new-topic! other "Theirs")
          result (run! owner :delete-topic {:kind :topic
                                            :subjects [{:topic-id mine} {:topic-id theirs}]})]
      (is (false? (:ok? result)))
      (is (nil? (:staged_delete_id (topic-row mine))))
      (is (nil? (:staged_delete_id (topic-row theirs))))
      (is (empty? (delete-entries owner))))))
