(ns freememo.assistant-desktop-id-order-test
  "A chat that desktop sync uploaded holds rows with ids of 2^40 or more
   (`sync-schema/client-id-floor`). A turn the server adds later takes a
   sequence id below 2^40. Every reader must still show the turns in the order
   they were written: the stored transcript, the panel timeline, the model
   request, a fork's inherited rows and the token meter. Every test skips when
   the database is down."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.assistant :as assistant]
            [freememo.assistant-chat-history :as chat-history]
            [freememo.assistant-chat-tree :as tree]
            [freememo.assistant-history :as history]
            [freememo.db :as db]
            [freememo.sync-schema :as sync-schema]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(def ^:private opts {:builder-fn rs/as-unqualified-maps})

(defn- create-user! []
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
          (str "desktop-id-order-" (random-uuid)) (str (random-uuid) "@example.test")]
         opts)))

(defn- create-topic! [user-id]
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO topics (user_id, kind, title) VALUES (?, 'basic', ?) RETURNING id"
          user-id "Desktop id order test"]
         opts)))

(defn- insert-run!
  "An answer run for the turn pair, as either peer stores it. A nil id takes
   the server's next sequence id. Returns the run's uuid."
  [conn id chat-id status user-message-id answer-message-id input-tokens]
  (:run_uuid
    (jdbc/execute-one! conn
      ["INSERT INTO assistant_runs (id, run_uuid, chat_id, kind, status, user_message_id,
                                    assistant_message_id, provider_session_id, input_tokens)
        VALUES (coalesce(?, nextval('assistant_runs_id_seq')), ?, ?, 'answer', ?,
                ?, ?, 'test', ?)
        RETURNING run_uuid"
       id (str (random-uuid)) chat-id status user-message-id answer-message-id input-tokens]
      opts)))

(defn- insert-desktop-chat!
  "A chat and one turn pair as a sync upload stores them: ids from a desktop
   block, timestamps from an hour ago. Returns the chat id."
  [user-id topic-id block-start]
  (jdbc/with-transaction [tx db/ds]
    (jdbc/execute! tx
      ["INSERT INTO assistant_chats (id, user_id, root_topic_id, title, mode,
                                     provider_session_id, created_at)
        VALUES (?, ?, ?, 'Desktop chat', 'socratic', ?, now() - interval '1 hour')"
       block-start user-id topic-id (str (random-uuid))])
    (jdbc/execute! tx
      ["INSERT INTO assistant_messages (id, chat_id, role, content, created_at)
        VALUES (?, ?, 'user', 'desktop question', now() - interval '1 hour'),
               (?, ?, 'assistant', 'desktop answer', now() - interval '59 minutes')"
       (+ block-start 1) block-start (+ block-start 2) block-start]))
  (insert-run! db/ds (+ block-start 3) block-start "completed"
    (+ block-start 1) (+ block-start 2) 100)
  block-start)

(defn- cite!
  "Give the run evidence rows for `citation-keys`, in that order, and an answer
   that cites each one. The first row takes `first-id`. A nil `first-id` takes
   the server's next sequence ids."
  [run-uuid first-id citation-keys]
  (let [run-id (:id (jdbc/execute-one! db/ds
                      ["UPDATE assistant_runs SET response_text = ? WHERE run_uuid = ? RETURNING id"
                       (str "Cites [evidence:" (str/join ", " citation-keys) "].") run-uuid]
                      opts))]
    (doseq [[i citation-key] (map-indexed vector citation-keys)]
      (jdbc/execute! db/ds
        ["INSERT INTO assistant_evidence (id, run_id, citation_key, document_title, display_label)
          VALUES (coalesce(?, nextval('assistant_evidence_id_seq')), ?, ?, 'Document', 'Label')"
         (when first-id (+ first-id i)) run-id citation-key]))))

(defn- insert-checkpoint!
  "A checkpoint of `chat-id` through message `through`, with its compaction
   run, as either peer stores it. Its summary is `summary`. A nil id takes the
   server's next sequence id. `:scope` is \"own\" by default. `:for-chat-id` is
   the chat whose answer the compaction was made for. The checkpoint is
   `:minutes-ago` old."
  [id chat-id through summary & {:keys [scope for-chat-id minutes-ago]
                                 :or {scope "own" minutes-ago 0}}]
  (let [run-id (:id (jdbc/execute-one! db/ds
                      ["INSERT INTO assistant_runs (id, run_uuid, chat_id, kind, status,
                                                    provider_session_id)
                        VALUES (coalesce(?, nextval('assistant_runs_id_seq')), ?, ?, 'compact',
                                'completed', 'test')
                        RETURNING id"
                       id (str (random-uuid)) chat-id] opts))]
    (jdbc/execute! db/ds
      ["INSERT INTO assistant_checkpoints (id, chat_id, run_id, summary, covered_from_message_id,
                                           covered_through_message_id, scope, for_chat_id,
                                           created_at)
        VALUES (coalesce(?, nextval('assistant_checkpoints_id_seq')), ?, ?, ?, ?, ?, ?, ?,
                now() - ? * interval '1 minute')"
       id chat-id run-id summary through through scope for-chat-id minutes-ago])))

(defn- contents [rows]
  (mapv :assistant_messages/content rows))

(defn- timeline-contents
  "The message texts of the panel timeline, in its order. A fork event shows
   as :fork."
  [user-id chat-id]
  (let [events (history/transcript-index user-id chat-id)
        bodies (into {} (map (juxt :id :content))
                 (history/message-rows user-id (keep :message_id events)))]
    (into [] (keep (fn [{:keys [kind message_id]}]
                     (case (long kind) 0 (bodies message_id) 2 :fork nil)))
      events)))

(defn- request-contents [user-id chat-id]
  (mapv :content (:messages (#'assistant/request-transcript user-id
                              (db/get-assistant-chat user-id chat-id)))))

(deftest a-server-turn-after-desktop-turns-comes-last
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          ;; A block per run, so a run that dies before cleanup leaves no clash.
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [chat-id (insert-desktop-chat! user-id topic-id block-start)
              question (db/insert-assistant-message! chat-id "user" "server question" nil)
              answer (db/insert-assistant-message! chat-id "assistant" "server answer" nil)
              expected ["desktop question" "desktop answer" "server question" "server answer"]]
          (insert-run! db/ds nil chat-id "completed" question answer 200)
          (testing "the stored transcript is oldest first"
            (is (= expected (contents (db/get-assistant-messages chat-id)))))
          (testing "the panel timeline is oldest first"
            (is (= expected (timeline-contents user-id chat-id))))
          (testing "the model request is oldest first"
            (is (= expected (request-contents user-id chat-id))))
          (testing "the token meter reads the newest answer"
            (is (= 200 (:input_tokens (db/get-latest-assistant-answer-tokens user-id chat-id))))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest a-server-fork-of-a-desktop-chat-inherits-its-turns
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [parent-id (insert-desktop-chat! user-id topic-id block-start)
              ;; The fork is at the desktop answer, whose id is far above any
              ;; id the server gives the child's own turns.
              child-id (db/create-assistant-fork! user-id parent-id (+ block-start 2) "Fork")
              fork-question (db/insert-assistant-message! child-id "user" "fork question" nil)
              ;; A fork of the fork, at the child's own server turn. Its path
              ;; crosses two chats whose ids are on both sides of 2^40.
              grandchild-id (db/create-assistant-fork! user-id child-id fork-question "Fork 2")]
          (db/insert-assistant-message! grandchild-id "user" "second fork question" nil)
          (testing "the panel shows the inherited turns, the fork, then the own turn"
            (is (= ["desktop question" "desktop answer" :fork "fork question"]
                   (timeline-contents user-id child-id)))
            (is (= ["desktop question" "desktop answer" "fork question" :fork
                    "second fork question"]
                   (timeline-contents user-id grandchild-id))))
          (testing "the model request carries the inherited turns before the own turn"
            (is (= ["desktop question" "desktop answer" "fork question"]
                   (request-contents user-id child-id)))
            (is (= ["desktop question" "desktop answer" "fork question" "second fork question"]
                   (request-contents user-id grandchild-id)))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest the-active-run-is-the-one-whose-answer-is-last-in-the-chat
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [chat-id (insert-desktop-chat! user-id topic-id block-start)
              question (db/insert-assistant-message! chat-id "user" "server question" nil)
              answer (db/insert-assistant-message! chat-id "assistant" "server answer" nil)]
          ;; `idx_assistant_runs_one_active` refuses a second in-flight run of a
          ;; chat. This transaction drops the index and always rolls back, so
          ;; the readers meet two such runs and the database keeps the index.
          (jdbc/with-transaction [tx db/ds {:rollback-only true}]
            (jdbc/execute! tx ["DROP INDEX idx_assistant_runs_one_active"])
            (insert-run! tx (+ block-start 4) chat-id "streaming"
              (+ block-start 1) (+ block-start 2) nil)
            (let [newer (insert-run! tx nil chat-id "streaming" question answer nil)]
              (with-redefs [db/ds tx]
                (testing "Stop and resume read the newer run"
                  (is (= newer (:run_uuid (history/active-run-summary user-id chat-id)))))
                (testing "the live message is the newer answer"
                  (is (= answer (history/active-message-id user-id chat-id))))))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest a-compaction-alone-in-a-chat-is-its-active-run
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [chat-id (insert-desktop-chat! user-id topic-id block-start)
              run-uuid (str (random-uuid))]
          (db/create-assistant-compact-run! chat-id
            {:run-uuid run-uuid :provider-session-id "test" :requested-model "test"
             :request-snapshot {} :source-snapshot []})
          (is (= {:run_uuid run-uuid :kind "compact" :status "queued"}
                (history/active-run-summary user-id chat-id)))
          (is (nil? (history/active-message-id user-id chat-id))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest the-latest-checkpoint-covers-the-most-of-the-chat
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [chat-id (insert-desktop-chat! user-id topic-id block-start)
              _ (db/insert-assistant-message! chat-id "user" "server question" nil)
              answer (db/insert-assistant-message! chat-id "assistant" "server answer" nil)]
          (db/insert-assistant-message! chat-id "user" "next question" nil)
          ;; The older checkpoint has the larger id.
          (insert-checkpoint! (+ block-start 4) chat-id (+ block-start 2) "desktop summary")
          (insert-checkpoint! nil chat-id answer "server summary")
          (testing "the latest checkpoint is the server's"
            (is (= "server summary"
                   (:summary (db/latest-assistant-checkpoint user-id chat-id "own")))))
          (testing "the model request carries that summary and only the turns after it"
            (is (= {:head-messages ["# Conversation checkpoint\n\nserver summary"]
                    :messages ["next question"]}
                   (update-vals (#'assistant/request-transcript user-id
                                  (db/get-assistant-chat user-id chat-id))
                     #(mapv :content %))))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest the-latest-inherited-checkpoint-is-the-one-nearest-the-fork
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [root-id (insert-desktop-chat! user-id topic-id block-start)
              child-id (db/create-assistant-fork! user-id root-id (+ block-start 2) "Fork")
              fork-question (db/insert-assistant-message! child-id "user" "fork question" nil)
              grandchild-id (db/create-assistant-fork! user-id child-id fork-question "Fork 2")]
          ;; Each chat counts its own positions. The root's last turn is at
          ;; position 2 and the child's only turn is at position 1, but the
          ;; child's turn is later in the grandchild's transcript.
          (insert-checkpoint! (+ block-start 4) grandchild-id (+ block-start 2)
            "root summary" :scope "inherited")
          (insert-checkpoint! nil grandchild-id fork-question
            "root and fork summary" :scope "inherited")
          (is (= "root and fork summary"
                 (:summary (db/latest-assistant-checkpoint user-id grandchild-id "inherited")))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest a-chats-checkpoints-are-oldest-first
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [root-id (insert-desktop-chat! user-id topic-id block-start)
              child-id (db/create-assistant-fork! user-id root-id (+ block-start 2) "Fork")
              fork-question (db/insert-assistant-message! child-id "user" "fork question" nil)
              grandchild-id (db/create-assistant-fork! user-id child-id fork-question "Fork 2")
              question (db/insert-assistant-message! grandchild-id "user" "own question" nil)
              answer (db/insert-assistant-message! grandchild-id "assistant" "own answer" nil)]
          ;; Newest first, so each older checkpoint has a larger id.
          (insert-checkpoint! nil grandchild-id answer "own answer summary")
          (insert-checkpoint! (+ block-start 4) grandchild-id question "own question summary")
          (insert-checkpoint! (+ block-start 5) grandchild-id fork-question
            "fork summary" :scope "inherited")
          (insert-checkpoint! (+ block-start 6) grandchild-id (+ block-start 2)
            "root summary" :scope "inherited")
          (let [expected ["root summary" "fork summary"
                          "own question summary" "own answer summary"]]
            (testing "the list reader"
              (is (= expected
                     (mapv :summary (db/get-assistant-checkpoints user-id grandchild-id)))))
            (testing "the notices of the panel"
              (is (= expected
                     (into []
                       (comp (filter #(= "compact" (:assistant_event/type %)))
                         (map :assistant_messages/content))
                       (:rows (assistant/transcript-page* nil user-id grandchild-id nil))))))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest checkpoints-made-for-a-chat-are-oldest-first
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))
          desktop-answer (+ block-start 2)]
      (try
        (let [chat-id (insert-desktop-chat! user-id topic-id block-start)
              branch-id (db/create-assistant-fork! user-id chat-id desktop-answer "Branch")
              [turn-1 turn-2 turn-3] (mapv #(db/insert-assistant-message! branch-id "user" % nil)
                                       ["branch 1" "branch 2" "branch 3"])
              _ (db/insert-assistant-message! chat-id "user" "server question" nil)
              server-answer (db/insert-assistant-message! chat-id "assistant" "server answer" nil)]
          ;; The desktop compacted the branch before the server's turn.
          (insert-checkpoint! (+ block-start 4) branch-id turn-1 "through branch 1"
            :for-chat-id chat-id :minutes-ago 58)
          ;; Two slices for one later answer, the newer one with the smaller id.
          (insert-checkpoint! nil branch-id turn-3 "through branch 3" :for-chat-id chat-id)
          (insert-checkpoint! nil branch-id turn-2 "through branch 2" :for-chat-id chat-id)
          (is (= [["through branch 1" desktop-answer]
                  ["through branch 2" server-answer]
                  ["through branch 3" server-answer]]
                 (mapv (juxt :summary :after_message_id)
                   (db/get-assistant-checkpoints-made-for user-id chat-id)))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest a-chats-runs-are-in-the-order-of-their-answers
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [chat-id (insert-desktop-chat! user-id topic-id block-start)
              desktop-answer (+ block-start 2)
              question (db/insert-assistant-message! chat-id "user" "server question" nil)
              answer (db/insert-assistant-message! chat-id "assistant" "server answer" nil)]
          ;; The compaction has the smallest run id and no answer message.
          (db/create-assistant-compact-run! chat-id
            {:run-uuid (str (random-uuid)) :provider-session-id "test" :requested-model "test"
             :request-snapshot {} :source-snapshot []})
          (insert-run! db/ds nil chat-id "completed" question answer nil)
          (let [expected [["answer" desktop-answer] ["answer" answer] ["compact" nil]]
                shape #(mapv (juxt :kind :assistant_message_id) %)]
            (testing "the run history"
              (is (= expected (shape (db/get-assistant-runs-for-chat user-id chat-id)))))
            (testing "the run summaries"
              (is (= expected
                     (shape (db/get-assistant-run-summaries-for-chat user-id chat-id)))))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest cited-evidence-is-in-the-order-of-the-answers
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [chat-id (insert-desktop-chat! user-id topic-id block-start)
              desktop-answer (+ block-start 2)
              desktop-run (:run_uuid (first (db/get-assistant-runs-for-chat user-id chat-id)))
              question (db/insert-assistant-message! chat-id "user" "server question" nil)
              answer (db/insert-assistant-message! chat-id "assistant" "server answer" nil)
              server-run (insert-run! db/ds nil chat-id "completed" question answer nil)
              ;; The keys of one run are not in key order, so only the order
              ;; of insertion gives this list.
              expected [[desktop-run "E2"] [desktop-run "E1"] [server-run "E4"] [server-run "E3"]]
              shape #(mapv (juxt :run_uuid :citation_key) %)]
          (cite! desktop-run (+ block-start 4) ["E2" "E1"])
          (cite! server-run nil ["E4" "E3"])
          (testing "for the whole chat"
            (is (= expected
                   (shape (db/get-cited-assistant-evidence-for-chat user-id chat-id)))))
          (testing "for a window of messages"
            (is (= expected
                   (shape (history/cited-evidence user-id [answer desktop-answer]))))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest cited-evidence-of-a-fork-keeps-each-chats-answers-together
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))
          ;; A turn pair and its run, which cites `citation-key`. Returns the answer's id.
          add-turn! (fn [chat-id citation-key]
                      (let [question (db/insert-assistant-message! chat-id "user" "Q" nil)
                            answer (db/insert-assistant-message! chat-id "assistant" "A" nil)]
                        (cite! (insert-run! db/ds nil chat-id "completed" question answer nil)
                          nil [citation-key])
                        answer))]
      (try
        (let [root-id (insert-desktop-chat! user-id topic-id block-start)
              root-2 (add-turn! root-id "ROOT-2")
              root-3 (add-turn! root-id "ROOT-3")
              child-id (db/create-assistant-fork! user-id root-id root-3 "Fork")
              child-1 (add-turn! child-id "CHILD-1")
              child-2 (add-turn! child-id "CHILD-2")
              child-3 (add-turn! child-id "CHILD-3")]
          ;; Each chat counts its own positions, so ROOT-2 and CHILD-2 are at
          ;; the same one.
          (is (= #{["ROOT-2" "ROOT-3"] ["CHILD-1" "CHILD-2" "CHILD-3"]}
                (->> (history/cited-evidence user-id [root-2 root-3 child-1 child-2 child-3])
                  (partition-by #(str/starts-with? (:citation_key %) "ROOT"))
                  (into #{} (map #(mapv :citation_key %)))))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(defn- branch-titles
  "The titles of the branches that an answer in `chat-id` reads, in the order
   of the request."
  [user-id chat-id]
  (mapv #(second (re-find #"^# Branch .*\"([^\"]+)\", forked at " (:content %)))
    (#'assistant/branch-messages user-id chat-id)))

(defn- history-titles
  "The titles of the history list, top to bottom, as the list opens."
  [user-id topic-id]
  (let [now-ms (System/currentTimeMillis)]
    (mapv :label
      (chat-history/history-projection (history/chat-index user-id topic-id) "" now-ms))))

(deftest sibling-forks-are-in-the-order-of-their-fork-messages
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [root-id (insert-desktop-chat! user-id topic-id block-start)
              _ (db/insert-assistant-message! root-id "user" "server question" nil)
              answer (db/insert-assistant-message! root-id "assistant" "server answer" nil)
              ;; The later fork is at the smaller message id, and it is the
              ;; chat with the smaller id.
              _ (db/create-assistant-fork! user-id root-id answer "Later fork")
              _ (db/create-assistant-fork! user-id root-id (+ block-start 2) "Earlier fork")
              expected ["Earlier fork" "Later fork"]]
          (testing "the model request"
            (is (= expected (branch-titles user-id root-id))))
          (testing "the history tree"
            (is (= (into ["Desktop chat"] expected) (history-titles user-id topic-id))))
          (testing "the branches of the open chat"
            (is (= expected
                   (mapv :label
                     (get (tree/children-index
                            (history/branch-options user-id topic-id root-id))
                       root-id))))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest a-fork-at-an-inherited-message-comes-before-a-fork-at-an-own-message
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [root-id (insert-desktop-chat! user-id topic-id block-start)
              desktop-answer (+ block-start 2)
              child-id (db/create-assistant-fork! user-id root-id desktop-answer "Child")
              question (db/insert-assistant-message! child-id "user" "child question" nil)
              ;; The child's question is at position 1 of the child. The
              ;; desktop answer is at position 2 of the root, and the child
              ;; inherits it, so it is earlier in the child's transcript.
              _ (db/create-assistant-fork! user-id child-id question "At own message")
              _ (db/create-assistant-fork! user-id child-id desktop-answer "At inherited message")
              expected ["At inherited message" "At own message"]]
          (testing "the model request"
            (is (= expected (branch-titles user-id child-id))))
          (testing "the history tree"
            (is (= (into ["Desktop chat" "Child"] expected)
                   (history-titles user-id topic-id)))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(defn- insert-synced-chat!
  "A chat with one message, as the server stores it after a sync. A peer wrote
   the message `minutes-ago`, and the clock of that peer is `zone-hours` ahead
   of this database's zone. The peer stored its own local time in the TIMESTAMP
   columns, and the true time in `mtime`. `:stamped-minutes-ago` is the age of
   `mtime` when a later write moved it. A nil id takes the server's next
   sequence id. `:fork` is [parent chat id, fork message id]. Returns the chat id."
  [id user-id topic-id title minutes-ago zone-hours & {:keys [fork stamped-minutes-ago]}]
  (jdbc/with-transaction [tx db/ds]
    ;; A sync apply keeps the `mtime` of the row that it writes.
    (jdbc/execute! tx ["SELECT set_config('freememo.sync_apply', 'on', true)"])
    (let [chat-id (:id (jdbc/execute-one! tx
                         ["INSERT INTO assistant_chats (id, user_id, root_topic_id, title, mode,
                                                        provider_session_id, parent_chat_id,
                                                        fork_message_id, created_at, updated_at)
                           SELECT coalesce(?, nextval('assistant_chats_id_seq')), ?, ?, ?,
                                  'socratic', ?, ?, ?, t, t
                             FROM (SELECT now()::timestamp - ? * interval '1 minute'
                                            + ? * interval '1 hour' AS t) written
                           RETURNING id"
                          id user-id topic-id title (str (random-uuid)) (first fork) (second fork)
                          minutes-ago zone-hours]
                         opts))]
      (jdbc/execute! tx
        ["INSERT INTO assistant_messages (id, chat_id, role, content, mtime)
          VALUES (coalesce(?, nextval('assistant_messages_id_seq')), ?, 'user', 'question',
                  now() - ? * interval '1 minute')"
         (some-> id inc) chat-id (or stamped-minutes-ago minutes-ago)])
      chat-id)))

(deftest chats-of-two-peers-are-in-the-order-of-their-activity
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))
          ;; The function adds the oldest chat first. Neither the ids nor the
          ;; local times give the order of `expected`.
          insert-three! (fn [topic-id first-id & more]
                          (apply insert-synced-chat! first-id user-id topic-id
                            "Desktop east of the server" 120 3 more)
                          (apply insert-synced-chat! nil user-id topic-id
                            "Server" 60 0 more)
                          (apply insert-synced-chat! (- first-id 1000) user-id topic-id
                            "Desktop west of the server" 10 -5 more))
          expected ["Desktop west of the server" "Server" "Desktop east of the server"]]
      (try
        (testing "the history list"
          (insert-three! topic-id (+ block-start 2000))
          (is (= expected (mapv :label (history/chat-index user-id topic-id))))
          (is (= expected (mapv :label (:rows (history/chat-page user-id topic-id "" 0)))))
          (is (= expected (mapv :title (db/get-assistant-chats user-id topic-id)))))
        (testing "the branch picker"
          (let [fork-topic-id (create-topic! user-id)
                root-id (insert-synced-chat! nil user-id fork-topic-id "Root" 180 0)
                message-id (:assistant_messages/id (first (db/get-assistant-messages root-id)))]
            (insert-three! fork-topic-id (+ block-start 4000) :fork [root-id message-id])
            (is (= (into ["Root"] expected)
                   (mapv :label (history/branch-options user-id fork-topic-id root-id))))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest a-later-write-to-a-message-is-not-activity
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          day (* 24 60)
          since-1970 (quot (System/currentTimeMillis) 60000)]
      (try
        ;; A backfill touched the message of the oldest chat today. The message
        ;; of the middle chat is older than sync.
        (insert-synced-chat! nil user-id topic-id "Yesterday" day 0)
        (insert-synced-chat! nil user-id topic-id "Two days ago" (* 2 day) 0
          :stamped-minutes-ago since-1970)
        (insert-synced-chat! nil user-id topic-id "Three days ago" (* 3 day) 0
          :stamped-minutes-ago 0)
        (let [chats (history/chat-index user-id topic-id)
              days-ago #(Math/round (/ (- (System/currentTimeMillis) %) 60000.0 day))]
          (is (= [["Yesterday" 1] ["Two days ago" 2] ["Three days ago" 3]]
                 (mapv (juxt :label (comp days-ago :activity-ms)) chats))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))

(deftest the-newest-message-gives-the-activity-when-two-peers-share-a-position
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (create-user!)
          topic-id (create-topic! user-id)
          block-start (+ sync-schema/client-id-floor
                        (* sync-schema/block-size (+ 1000 (rand-int 1000000))))]
      (try
        (let [chat-id (insert-synced-chat! nil user-id topic-id "Used on both peers" 60 0)]
          (insert-synced-chat! nil user-id topic-id "Used between" 300 0)
          ;; A desktop that was offline added this message to the first chat 10
          ;; hours ago. Both messages are at position 1 of the chat, and the
          ;; older one has the larger id.
          (jdbc/with-transaction [tx db/ds]
            (jdbc/execute! tx ["SELECT set_config('freememo.sync_apply', 'on', true)"])
            (jdbc/execute! tx
              ["INSERT INTO assistant_messages (id, chat_id, role, content, ord, mtime)
                VALUES (?, ?, 'user', 'offline question', 1, now() - interval '10 hours')"
               block-start chat-id]))
          (is (= ["Used on both peers" "Used between"]
                 (mapv :label (history/chat-index user-id topic-id)))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id]))))))
