(ns freememo.assistant-run-test
  "Durable assistant-run transition and ownership contracts."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.assistant :as assistant]
            [freememo.assistant-history :as history]
            [freememo.assistant-evidence :as evidence]
            [freememo.assistant-panel :as panel]
            [freememo.assistant-panel-data :as panel-data]
            [freememo.card-modals :as card-modals]
            [freememo.db :as db]
            [freememo.markdown :as markdown]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- create-user! []
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
          (str "assistant-run-test-" (random-uuid))
          (str (random-uuid) "@example.test")]
         {:builder-fn rs/as-unqualified-maps})))

(defn- create-topic! [user-id]
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO topics (user_id, kind, title) VALUES (?, 'basic', ?) RETURNING id"
          user-id "Assistant run test"]
         {:builder-fn rs/as-unqualified-maps})))

(defn- answer-run [chat-id run-uuid session-id topic-id]
  (db/create-assistant-answer-run!
    chat-id "Explain it" "client-1"
    {:run-uuid run-uuid
     :provider-session-id session-id
     :requested-model "test-model"
     :request-snapshot {:model "provider/test" :messages []
                        :session_id session-id :stream true}
     :source-snapshot [{:citation-key "E1" :document-topic-id topic-id}]
     :evidence [{:citation-key "E1"
                 :document-topic-id topic-id
                 :document-title "Assistant run test"
                 :display-label "document-level evidence"}]}))

(def ^:private provider-turns #'assistant/provider-turns)

(defn- transcript-after-checkpoint
  "The own rows a request still sends after `checkpoint`."
  [chat-id checkpoint]
  (provider-turns (db/get-assistant-messages chat-id)
    (:covered_through_message_id checkpoint)))

(deftest stop-closes-text-but-keeps-late-metadata
  (let [owner (create-user!)
        stranger (create-user!)]
    (try
      (let [topic-id (create-topic! owner)
            chat-id (db/create-assistant-chat! owner topic-id "Test" "socratic")
            session-id (:assistant_chats/provider_session_id
                         (db/get-assistant-chat owner chat-id))
            run-uuid (str (random-uuid))
            created (answer-run chat-id run-uuid session-id topic-id)]
        (testing "web search defaults off and stays chat-owned"
          (is (false? (:assistant_chats/web_search
                        (db/get-assistant-chat owner chat-id))))
          (db/set-assistant-chat-web-search! owner chat-id true)
          (is (true? (:assistant_chats/web_search
                      (db/get-assistant-chat owner chat-id))))
          (db/set-assistant-chat-web-search! stranger chat-id false)
          (is (true? (:assistant_chats/web_search
                      (db/get-assistant-chat owner chat-id)))))

        (testing "one chat accepts one active operation"
          (is (:created created))
          (is (= {:created false :active-run-uuid run-uuid}
                (answer-run chat-id (str (random-uuid)) session-id topic-id)))
          (is (= 2 (count (db/get-assistant-messages chat-id)))))

        (testing "Stop preserves the last stored chunk and rejects later text"
          (is (= "Hello" (db/append-assistant-run-text! run-uuid "Hello")))
          (is (= "Hello " (db/append-assistant-run-text! run-uuid " ")))
          (is (:stopped (db/stop-assistant-run! owner chat-id)))
          (is (nil? (db/append-assistant-run-text! run-uuid "late")))
          (is (false? (db/complete-assistant-answer-run! run-uuid)))
          (is (= "Hello "
                (:content (db/get-assistant-message owner
                            (:assistant-message-id created))))))

        (testing "late provider facts update a stopped run"
          (db/update-assistant-run-metadata! run-uuid
            {:generation-id "gen-late" :input-tokens 12 :output-tokens 3
             :cost-usd 0.0015})
          (let [run (db/get-assistant-run owner run-uuid)]
            (is (= "stopped" (:status run)))
            (is (= "gen-late" (:generation_id run)))
            (is (= 12 (:input_tokens run)))
            (is (= 0.0015 (double (:cost_usd run)))))
          (is (nil? (db/get-assistant-run stranger run-uuid)))
          (is (empty? (db/get-assistant-run-evidence stranger run-uuid))))

        (testing "a compact run publishes one retained checkpoint"
          (let [message-ids (mapv :assistant_messages/id
                              (db/get-assistant-messages chat-id))
                compact-uuid (str (random-uuid))
                compact (db/create-assistant-compact-run!
                          chat-id {:run-uuid compact-uuid
                                   :provider-session-id session-id
                                   :requested-model "test-model"
                                   :request-snapshot {:messages []}
                                   :source-snapshot []})]
            (is (:created compact))
            (is (db/complete-assistant-compact-run! compact-uuid "Summary"
                  (first message-ids) (last message-ids)))
            (is (= "Summary" (:summary
                               (db/latest-assistant-checkpoint owner chat-id "own"))))
            (let [checkpoint (db/latest-assistant-checkpoint owner chat-id "own")]
              (is (= [] (transcript-after-checkpoint chat-id checkpoint)))
              (db/insert-assistant-message! chat-id "user" "Later" nil)
              (db/insert-assistant-message! chat-id "assistant" "New answer" nil)
              (is (= [{:role "user" :content "Later"}
                      {:role "assistant" :content "New answer"}]
                    (transcript-after-checkpoint chat-id checkpoint))))
            (let [timeline (assistant/messages* nil owner chat-id)]
              (is (= 5 (count timeline)))
              (is (= "event" (:assistant_messages/role (nth timeline 2)))))))

        (testing "chat deletion cascades through all run records"
          (db/delete-assistant-chat! owner chat-id)
          (is (nil? (db/get-assistant-run owner run-uuid)))
          (is (empty? (db/get-assistant-checkpoints owner chat-id)))))
      (finally
        (jdbc/execute! db/ds ["DELETE FROM users WHERE id IN (?, ?)" owner stranger])))))

(deftest citations-render-only-retained-evidence
  (is (= "Claim [1](/viewer/topic/7/3 \"evidence:E1\"). Missing ."
        (assistant/render-evidence-citations
          "Claim [evidence:E1]. Missing [evidence:E9]."
          [{:citation_key "E1" :document_topic_id 7 :page_number 3
            :display_label "document-level evidence"}]))))

(deftest a-token-with-several-keys-renders-a-link-per-key
  (let [evidence [{:citation_key "E274" :document_topic_id 7 :page_number 3
                   :display_label "block 4"}
                  {:citation_key "E361" :document_topic_id 7 :page_number 5
                   :display_label "block 9"}]]
    (is (= (str "Claim [1](/viewer/topic/7/3 \"evidence:E274\") "
             "[2](/viewer/topic/7/5 \"evidence:E361\").")
          (assistant/render-evidence-citations
            "Claim [evidence:E274, E361]." evidence)))
    (is (= "Claim [1](/viewer/topic/7/5 \"evidence:E361\")."
          (assistant/render-evidence-citations
            "Claim [evidence:E9; evidence:E361]." evidence)))
    (testing "the transcript keeps the rows of every key in the token"
      (is (= #{"E274" "E361"}
            (set (map :citation_key
                   (:assistant_run/evidence
                    (assistant/transcript-message-view
                      {:assistant_messages/role "user"
                       :assistant_messages/content "[evidence:E274, E361]"
                       :assistant_run/evidence evidence})))))))))

(deftest citations-are-numbered-by-first-appearance
  (let [evidence (for [k ["E2" "E5" "E7"]]
                   {:citation_key k :document_topic_id 7 :page_number 3
                    :display_label (str "Label " k)})
        numbers #(map second (re-seq #"\[(\d+)\]" %))
        render #(assistant/render-evidence-citations % evidence)]
    (testing "a repeated key keeps its number"
      (is (= ["1" "2" "1"]
            (numbers (render "a [evidence:E5] b [evidence:E2] c [evidence:E5]")))))
    (testing "a key with no retained row takes no number"
      (is (= ["1" "2"]
            (numbers (render "a [evidence:E2] b [evidence:E9] c [evidence:E7]")))))
    (testing "two excerpts with one target keep their own keys"
      (is (= ["E2" "E5"]
            (map second (re-seq #"\"evidence:(E\d+)\"" (render "[evidence:E2] [evidence:E5]"))))))
    (testing "every prefix numbers its citations as the whole answer does"
      (let [answer "a [evidence:E7] b [evidence:E2, E7] c [evidence:E5] d"
            whole (numbers (render answer))]
        (doseq [n (range (inc (count answer)))
                :let [part (numbers (render (subs answer 0 n)))]]
          (is (= part (take (count part) whole)) (subs answer 0 n)))))
    (testing "the rendered link carries its key as the title"
      (is (str/includes?
            (markdown/markdown-with-math->html (render "Claim [evidence:E2]."))
            "<a href=\"/viewer/topic/7/3\" title=\"evidence:E2\">1</a>")))))

(deftest add-card-draft-transitions-keep-the-raw-fields
  (let [!kind (atom "basic")
        !primary (atom "Question")
        !answer (atom "Answer")
        !ol-question (atom "")
        !ol-items (atom "")
        !before (atom "3")
        !reveal (atom false)
        !revision (atom 0)]
    (card-modals/switch-add-card-kind!
      !kind !primary !answer !ol-question !ol-items "overlapping")
    (is (= "overlapping" @!kind))
    (is (= "Question" @!ol-question))
    (is (= "Answer" @!ol-items))

    (reset! !ol-question "Changed question")
    (reset! !ol-items "Changed answer")
    (card-modals/switch-add-card-kind!
      !kind !primary !answer !ol-question !ol-items "basic")
    (is (= "Changed question" @!primary))
    (is (= "Changed answer" @!answer))

    (card-modals/flip-basic-card-fields! !primary !answer !revision)
    (is (= "Changed answer" @!primary))
    (is (= "Changed question" @!answer))

    (card-modals/clear-add-card-draft!
      :front "basic" !primary !answer !ol-question !ol-items !before !reveal)
    (is (= "Changed answer" @!primary))
    (is (= "" @!answer))
    (is (= "1" @!before))
    (is (true? @!reveal))))

(deftest document-mentions-use-the-message-draft
  (is (= "front" (panel/mention-query "Compare this with @front")))
  (is (= "" (panel/mention-query "@")))
  (is (nil? (panel/mention-query "Use @front next")))
  (is (panel/active-document-mention? "Compare this with @front"))
  (is (not (panel/active-document-mention? "Compare this with front"))))

(deftest a-picked-reference-stays-in-the-message-text
  (testing "the mention the learner typed is completed, not deleted"
    (is (= "Compare this with @Frontend Design "
          (panel-data/draft-with-reference "Compare this with @front"
            "Frontend Design")))
    (is (= "@Frontend Design "
          (panel-data/draft-with-reference "@" "Frontend Design")))
    (is (= "No mention yet @Frontend Design "
          (panel-data/draft-with-reference "No mention yet " "Frontend Design"))))
  (testing "a title carrying regex replacement syntax is inserted verbatim"
    (is (= "read @Cost $1 \\ notes "
          (panel-data/draft-with-reference "read @c" "Cost $1 \\ notes"))))
  (testing "removing the chip removes the text that named it"
    (is (= "Compare this with "
          (panel-data/draft-without-reference
            "Compare this with @Frontend Design " "Frontend Design")))
    (is (= "@Zigzag is enough"
          (panel-data/draft-without-reference "@Zigzag is enough" "Zig"))
      "a mention must end at a word boundary before it is removed")
    (is (= "nothing to remove"
          (panel-data/draft-without-reference "nothing to remove" "Zig")))
    (is (= "" (panel-data/draft-without-reference "@Zig" "Zig")))))

(deftest document-mentions-delegate-filtering-to-the-bounded-query
  (let [calls (atom [])]
    (with-redefs [history/document-options
                  (fn [user-id root-id query]
                    (swap! calls conj [user-id root-id query])
                    (if (= query "front")
                      [{:id 2 :title "Frontend Design"}]
                      [{:id 2 :title "Frontend Design"} {:id 1 :title "Backend Notes"}]))
                  db/get-referenceable-repo-files (fn [_ _ _] [])]
      (is (= [{:id 2 :title "Frontend Design"}]
            (assistant/referenceable-docs "learner" 9 "FRONT")))
      (is (= [{:id 2 :title "Frontend Design"} {:id 1 :title "Backend Notes"}]
            (assistant/referenceable-docs "learner" 9 "")))
      (is (= [["learner" 9 "front"] ["learner" 9 ""]] @calls)))))

(deftest citation-target-resolves-retained-evidence
  (let [source {:citation_key "E1" :document_topic_id 7 :page_number 3
                :display_label "Source excerpt 1"
                :quoted_text "Retained text"}
        same-target {:citation_key "E2" :document_topic_id 7 :page_number 3
                     :display_label "Source excerpt 2"
                     :quoted_text "Different retained text"}]
    (is (= "/viewer/topic/7/3" (evidence/citation-target source)))
    (is (= source (evidence/source-for-target [source] "/viewer/topic/7/3")))
    (is (= same-target
          (evidence/source-for-citation [source same-target]
            {:citation-key "E2" :target "/viewer/topic/7/3"})))
    (is (= source
          (evidence/source-for-citation [source same-target]
            {:target "/viewer/topic/7/3"})))
    (is (nil? (evidence/source-for-target [source] "/viewer/topic/8")))
    (is (false? (evidence/other-document? source "7")))
    (is (true? (evidence/other-document? source 8)))))

(deftest failed-run-retry-reuses-the-exact-snapshot
  (let [started (atom nil)
        request {:model "provider/model" :messages [{:role "user" :content "Exact"}]}
        source {:citation-key "E1" :snapshot-content "Retained text"}]
    (with-redefs [db/get-assistant-run
                  (fn [_ _]
                    {:kind "answer" :status "failed" :chat_id 4
                     :user_message_id 8 :requested_model "model-id"
                     :request_snapshot request :source_snapshot [source]})
                  db/get-assistant-message (fn [_ _] {:content "Try this"})
                  db/get-assistant-message-images (fn [ids] {(first ids) [13 11]})
                  db/get-assistant-run-evidence
                  (fn [_ _]
                    [{:citation_key "E1" :document_topic_id 7
                      :document_title "Doc"
                      :display_label "document-level evidence"}])
                  assistant/start-answer-run!
                  (fn [& args] (reset! started args) {:ok true :run-uuid "new"})]
      (is (:ok (assistant/retry-answer-run! 1 "failed" "client-2")))
      (is (= request (nth @started 7)))
      (is (= "failed" (nth @started 6)))
      (is (= "model-id" (nth @started 9)))
      (is (= "Retained text" (:snapshot-content (first (nth @started 8)))))
      (is (= [13 11] (nth @started 10))
        "the new turn has the failed turn's Attached Images, in order"))))
