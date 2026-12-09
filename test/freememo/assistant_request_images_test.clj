(ns freememo.assistant-request-images-test
  "The model sees the Attached Images of each turn
   (plans/assistant-enable-attaching-images.md D3, D4, D7, D17, ticket 04).

   The request a run stores names each image by its `/api/media/<id>` URL. The
   copy that leaves the server holds a base64 data URL instead. Runs with the
   database down: every read is stubbed, as in
   `freememo.assistant-request-prefix-test`."
  (:require [cheshire.core]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.assistant :as assistant]
            [freememo.assistant-budget :as budget]
            [freememo.commands :as commands]
            [freememo.credits :as credits]
            [freememo.db :as db]
            [freememo.model-context :as model-context]
            [freememo.openrouter :as openrouter]
            [freememo.settings :as settings])
  (:import (java.util Base64)))

(def ^:private answer-request #'assistant/answer-request)
(def ^:private sendable-sizes #'assistant/sendable-sizes)
(def ^:private compact-target! #'assistant/compact-target!)

(def ^:private topics
  {1 {:topics/id 1 :topics/kind "repo" :topics/title "grid"}
   42 {:topics/id 42 :topics/kind "code" :topics/title "ir-spec.md"
       :topics/repo_path "atlas/docs/ir-spec.md" :topics/page_number 37
       :topics/content "<p>My note.</p>"}
   50 {:topics/id 50 :topics/kind "basic" :topics/title "Krebs"
       :topics/content "<p><img src=\"/api/media/42\" alt=\"Krebs cycle\"></p>"}})

(def ^:private code
  {42 {:source "# IR spec\n\nEvery slot has a signature.\n" :lang "markdown"}})

(def ^:private chat
  {:assistant_chats/id 128 :assistant_chats/root_topic_id 1
   :assistant_chats/mode "general" :assistant_chats/provider_session_id "s-128"
   :assistant_chats/web_search false})

(def ^:private fork
  "A child of `chat`, forked at its message 2."
  (assoc chat :assistant_chats/id 129 :assistant_chats/parent_chat_id 128
    :assistant_chats/fork_message_id 2 :assistant_chats/provider_session_id "s-129"))

(def ^:private media
  {11 {:id 11 :user_id 7 :kind "image" :mime_type "image/png"
       :bytes (.getBytes "png bytes of 11" "UTF-8")}
   12 {:id 12 :user_id 7 :kind "image" :mime_type "image/jpeg"
       :bytes (.getBytes "jpeg bytes of 12" "UTF-8")}
   13 {:id 13 :user_id 8 :kind "image" :mime_type "image/png"
       :bytes (.getBytes "another reader's image" "UTF-8")}})

(defn- data-url [id]
  (let [{:keys [mime_type bytes]} (media id)]
    (str "data:" mime_type ";base64," (.encodeToString (Base64/getEncoder) bytes))))

(defn- ref-part [id]
  {:type "image_url" :image_url {:url (str "/api/media/" id)}})

(defn- data-part [id]
  {:type "image_url" :image_url {:url (data-url id)}})

(defn- row [id role content]
  {:assistant_messages/id id :assistant_messages/role role
   :assistant_messages/content content})

(defn- rows-through [rows through]
  (let [i (first (keep-indexed #(when (= through (:assistant_messages/id %2)) %1) rows))]
    (if i (subvec rows 0 (inc i)) rows)))

(defn- with-reads
  "Call (f) with every read stubbed. `messages` is chat id → rows,
   `images` is message id → media ids in position order, and `checkpoints` is
   [chat-id scope] → checkpoint."
  [{:keys [messages images checkpoints]} f]
  (with-redefs [db/get-topic-for-user (fn [_ id] (get topics id))
                db/get-topic (fn [id] (get topics id))
                db/get-ancestor-ids (fn [_] [1])
                db/get-setting (fn [& _] nil)
                db/get-topic-code (fn [_ id] (get code id))
                db/get-kg-facts-context (fn [& _] [])
                db/get-fact-mastery (fn [& _] {})
                db/latest-assistant-checkpoint (fn [_ chat-id scope]
                                                 (get checkpoints [chat-id scope]))
                db/get-assistant-chat-descendants (fn [& _] [])
                db/get-assistant-chat-lineage
                (fn [_ chat-id]
                  (if (= 129 chat-id)
                    [{:id 129 :parent_chat_id 128 :fork_message_id 2 :fork_chat_id 128
                      :title "Fork"}
                     {:id 128 :parent_chat_id nil :fork_message_id nil :fork_chat_id nil
                      :title "Root"}]
                    []))
                db/question-doc-ref (fn [& _] nil)
                db/question-document-topic (fn [& _] nil)
                db/get-assistant-messages (fn
                                            ([chat-id] (get messages chat-id []))
                                            ([chat-id through]
                                             (rows-through (get messages chat-id []) through)))
                db/get-assistant-message-images (fn [ids] (select-keys images ids))
                db/get-media (fn [id] (get media id))]
    (f)))

(defn- request
  "The provider messages of a new answer in `chat` with `text` and `image-ids`."
  ([chat text] (request chat text []))
  ([chat text image-ids]
   (get-in (answer-request 7 chat 42 text nil {:model "m"} false true nil image-ids)
     [:provider-request :messages])))

(defn- image-urls [messages]
  (into [] (comp (mapcat #(when (sequential? (:content %)) (:content %)))
             (filter #(= "image_url" (:type %)))
             (map #(get-in % [:image_url :url])))
    messages))

(defn- breakpoint? [message]
  (boolean (some :cache_control (when (sequential? (:content message))
                                  (:content message)))))

(deftest a-user-message-with-two-images-is-text-then-images-in-order
  (with-reads {:messages {128 [(row 1 "user" "Compare these.") (row 2 "assistant" "Done.")]}
               :images {1 [12 11]}}
    #(let [messages (request chat "And now?")]
       (is (some #{{:role "user"
                    :content [{:type "text" :text "Compare these."}
                              (ref-part 12) (ref-part 11)]}}
             messages)
         "the text part, then one image part per image, in position order")
       (is (= {:role "assistant" :content "Done."}
             (first (filter (comp #{"assistant"} :role) messages)))
         "an answer stays a string")
       (is (= {:role "user" :content "And now?"} (last messages))
         "a turn with no images keeps its string content"))))

(deftest the-new-turn-carries-this-sends-images
  (with-reads {}
    #(is (= {:role "user" :content [{:type "text" :text "What is this?"}
                                    (ref-part 11) (ref-part 12)]}
           (last (request chat "What is this?" [11 12]))))))

(deftest an-image-only-message-has-no-empty-text-part
  (with-reads {:messages {128 [(row 1 "user" "") (row 2 "assistant" "A cat.")]}
               :images {1 [11]}}
    #(let [messages (request chat "" [12])]
       (is (some #{{:role "user" :content [(ref-part 11)]}} messages))
       (is (= {:role "user" :content [(ref-part 12)]} (last messages))))))

(deftest a-chat-with-no-images-sends-the-request-it-sent-before
  (with-reads {:messages {128 [(row 1 "user" "Q?") (row 2 "assistant" "A.")]}}
    #(let [messages (request chat "Next?")]
       (is (every? (comp string? :content) (remove breakpoint? messages)))
       (is (= [] (image-urls messages))))))

(deftest turns-covered-by-a-checkpoint-send-no-images
  (with-reads {:messages {128 [(row 1 "user" "Old picture.") (row 2 "assistant" "Old.")
                               (row 3 "user" "New picture.") (row 4 "assistant" "New.")]}
               :images {1 [11] 3 [12]}
               :checkpoints {[128 "own"] {:summary "A picture of a cat."
                                          :covered_from_message_id 1
                                          :covered_through_message_id 2}}}
    #(is (= ["/api/media/12"] (image-urls (request chat "More?"))))))

(deftest a-compaction-request-carries-the-images-it-summarizes
  (let [snapshot (atom nil)]
    (with-reads {:messages {128 [(row 1 "user" "Look.") (row 2 "assistant" "A cat.")
                                 (row 3 "user" "And this?") (row 4 "assistant" "A dog.")]}
                 :images {1 [11] 3 [12]}}
      #(with-redefs [db/get-assistant-chat (fn [_ _] chat)
                     db/create-assistant-compact-run!
                     (fn [_ {:keys [request-snapshot]}]
                       (reset! snapshot request-snapshot)
                       {:created false})]
         (compact-target! 7 "key" {:entry {:id "m"} :model-fields {:model "m"}} 128
           {:target :own :chat-id 128 :slices [[1 2]]})))
    (is (= ["/api/media/11"] (image-urls (:messages @snapshot)))
      "the slice's image, so the checkpoint can describe it, and no later one")))

(deftest the-compaction-plan-counts-each-image
  (with-reads {:images {1 [11 12]}}
    #(is (= [{:id 1 :chars (+ (count "Look.") (* 2 budget/image-tokens budget/chars-per-token))}
             {:id 2 :chars (count "Two images.")}]
           (sendable-sizes [(row 1 "user" "Look.") (row 2 "assistant" "Two images.")] nil)))))

(deftest a-forks-request-carries-the-images-of-inherited-messages
  (with-reads {:messages {128 [(row 1 "user" "Look.") (row 2 "assistant" "A cat.")
                               (row 3 "user" "Not inherited.") (row 4 "assistant" "No.")]
                          129 [(row 5 "user" "In the fork.") (row 6 "assistant" "Yes.")]}
               :images {1 [11] 3 [13] 5 [12]}}
    #(is (= ["/api/media/11" "/api/media/12"] (image-urls (request fork "Next?"))))))

(deftest the-previous-request-starts-the-next-one-with-images
  (let [!rows (atom [])
        !images (atom {})
        say! (fn [role content & ids]
               (let [id (inc (count @!rows))]
                 (swap! !rows conj (row id role content))
                 (when (seq ids) (swap! !images assoc id (vec ids)))))
        turn (fn [text ids]
               (with-reads {:messages {128 @!rows} :images @!images}
                 #(request chat text ids)))]
    (let [first-turn (turn "What is it?" [11])]
      (say! "user" "What is it?" 11)
      (say! "assistant" "A cat.")
      (let [second-turn (turn "And this?" [12])]
        (is (= (drop-last first-turn) (take (dec (count first-turn)) second-turn))
          "everything before the new turn is shared")
        (is (= (last first-turn) (nth second-turn (dec (count first-turn))))
          "the earlier turn is sent with its image, as it was sent first")
        (let [marked (first (keep-indexed #(when (breakpoint? %2) %1) second-turn))
              first-image (first (keep-indexed #(when (seq (image-urls [%2])) %1)
                                   second-turn))]
          (is (< marked first-image) "the breakpoint comes before the transcript"))))))

;; ── The outgoing copy ───────────────────────────────────────────────────────

(defn- with-transport
  "Call (f sent stored) with an answer's whole path stubbed down to the
   provider. `sent` holds the request that left the server, `stored` the
   snapshot the run stored."
  [reads f]
  (let [sent (atom nil)
        stored (atom nil)]
    (with-reads reads
      #(with-redefs-fn {#'assistant/model-entry
                        (fn [_ _] {:id "m" :openrouter-model "provider/m"})
                        #'assistant/start-provider-run! @#'assistant/execute-provider-run!
                        #'assistant/charge-run! (fn [& _] nil)}
         (fn [] (with-redefs [db/get-assistant-chat (fn [_ _] chat)
                     settings/get-openrouter-api-key (fn [_] "key")
                     settings/get-assistant-reasoning (fn [_] nil)
                     credits/check-cost-billed-balance! (fn [_] {:ok true})
                     model-context/context-length (fn [_] nil)
                     openrouter/chat-completion-fields (fn [_ _] {:model "provider/m"})
                     commands/bump-channels! (fn [& _] nil)
                     db/create-assistant-answer-run!
                     (fn [_ _ _ {:keys [request-snapshot]}]
                       (reset! stored request-snapshot)
                       {:created true})
                     openrouter/chat-completion-stream!
                     (fn [_ provider-request _ _ _]
                       (reset! sent provider-request)
                       {:text "An answer."})
                     db/append-assistant-run-text! (fn [& _] true)
                     db/update-assistant-run-metadata! (fn [& _] nil)
                     db/complete-assistant-answer-run! (fn [& _] nil)
                     db/fail-assistant-run! (fn [& _] nil)
                     db/get-assistant-run (fn [& _] {:status "completed"})]
         (f sent stored)))))))

(deftest the-stored-request-holds-references-and-the-outgoing-one-data-urls
  (with-transport {:messages {128 [(row 1 "user" "Look.") (row 2 "assistant" "A cat.")]}
                   :images {1 [11]}}
    (fn [sent stored]
      (is (:ok (assistant/start-answer-run! 7 128 42 "And this?" [] "client-1" nil [12])))
      (is (= ["/api/media/11" "/api/media/12"] (image-urls (:messages @stored))))
      (is (= [(data-url 11) (data-url 12)] (image-urls (:messages @sent))))
      (is (str/starts-with? (data-url 12) "data:image/jpeg;base64,"))
      (is (= (map :role (:messages @stored)) (map :role (:messages @sent)))
        "only the image URLs change"))))

(deftest an-image-that-is-gone-or-not-the-readers-is-omitted
  (with-transport {:messages {128 [(row 1 "user" "Look.") (row 2 "assistant" "A cat.")]}
                   :images {1 [99 13]}}
    (fn [sent _]
      (assistant/start-answer-run! 7 128 42 "And this?" [] "client-1" nil [11])
      (is (= [{:type "text" :text "Look."}
              {:type "text" :text "[image omitted]"}
              {:type "text" :text "[image omitted]"}]
            (:content (some #(when (= "Look." (get-in % [:content 0 :text])) %)
                        (:messages @sent)))))
      (is (= [(data-url 11)] (image-urls (:messages @sent)))))))

(deftest a-retry-sends-data-urls-built-from-the-snapshots-references
  (let [snapshot {:model "provider/m" :stream true
                  :messages [{:role "system" :content "Instructions."}
                             {:role "user" :content [{:type "text" :text "Look."}
                                                     (ref-part 12) (ref-part 11)]}]}]
    (with-transport {}
      (fn [sent stored]
        (with-redefs [db/get-assistant-run
                      (fn [_ run-uuid]
                        (if (= "failed" run-uuid)
                          {:kind "answer" :status "failed" :chat_id 128 :user_message_id 1
                           :requested_model "m" :request_snapshot snapshot
                           :source_snapshot []}
                          {:status "completed"}))
                      db/get-assistant-message (fn [_ _] {:content "Look."})
                      db/get-assistant-message-images (fn [_] {1 [12 11]})
                      db/get-assistant-run-evidence (fn [_ _] [])]
          (is (:ok (assistant/retry-answer-run! 7 "failed" "client-2")))
          (is (= snapshot @stored) "the retry stores the snapshot as it was")
          (is (= [(data-url 12) (data-url 11)] (image-urls (:messages @sent)))))))))

(deftest a-side-questions-outgoing-request-carries-data-urls
  (with-transport {:messages {128 [(row 1 "user" "Look.") (row 2 "assistant" "A cat.")]}
                   :images {1 [11]}}
    (fn [sent _]
      (let [!thread (atom (assistant/new-side-thread "A passage." 2))]
          (is (:ok (assistant/ask-side-question! !thread 7 128 42 "Why?")))
          (loop [n 0]
            (when (and (< n 200)
                    (= "streaming" (:status (peek (:turns @!thread)))))
              (Thread/sleep 10)
              (recur (inc n))))
          (is (= [(data-url 11)] (image-urls (:messages @sent))))
          (is (not-any? #(str/includes? % "/api/media/") (image-urls (:messages @sent))))))))

;; ── The request guard (D14, ticket 05) ──────────────────────────────────────

(defn- body-bytes [request]
  (count (.getBytes ^String (cheshire.core/generate-string request) "UTF-8")))

(def ^:private big-media
  "Four images of 3,000 bytes each, of `user 7`: 4,000 base64 characters each."
  (into {} (map (fn [id] [id {:id id :user_id 7 :kind "image" :mime_type "image/png"
                              :bytes (byte-array 3000 (byte id))}]))
    [21 22 23 24]))

(defn- guarded-request []
  {:model "provider/m" :stream true
   :messages [{:role "system" :content "Instructions."}
              {:role "user" :content [{:type "text" :text "First."} (ref-part 21) (ref-part 22)]}
              {:role "assistant" :content "Two."}
              {:role "user" :content [{:type "text" :text "Then."} (ref-part 23)]}
              {:role "assistant" :content "One."}
              {:role "user" :content [(ref-part 24)]}]})

(defn- content-of [request i] (get-in request [:messages i :content]))

(deftest the-limit-names-the-proxys-limit
  (is (= (* 45 1024 1024) assistant/max-request-body-bytes))
  (is (str/includes? (:doc (meta #'assistant/max-request-body-bytes)) "50 MiB")))

(deftest an-oversized-request-omits-its-oldest-images-first
  (let [logs (atom [])]
    (with-redefs [db/get-media (fn [id] (get big-media id))
                  assistant/max-request-body-bytes 10000
                  assistant/log-images-omitted! (fn [m] (swap! logs conj m))]
      (let [stored (guarded-request)
            before (pr-str stored)
            sent (assistant/outgoing-request 7 stored "run-1")
            omitted {:type "text" :text "[image omitted]"}]
        (is (= [{:type "text" :text "First."} omitted omitted] (content-of sent 1))
          "the two earliest images go first")
        (is (str/starts-with? (get-in (content-of sent 3) [1 :image_url :url])
              "data:image/png;base64,")
          "a newer image is kept")
        (is (str/starts-with? (get-in (content-of sent 5) [0 :image_url :url])
              "data:image/png;base64,"))
        (is (<= (body-bytes sent) 10000) "the body fits")
        (is (= before (pr-str stored)) "the stored request is unchanged")
        (is (not (str/includes? before "[image omitted]")))
        (is (= 1 (count @logs)))
        (let [{:keys [run-id omitted bytes-before bytes-after]} (first @logs)]
          (is (= ["run-1" 2] [run-id omitted]))
          (is (> bytes-before 10000))
          (is (= (body-bytes sent) bytes-after)))))))

(deftest a-request-under-the-limit-is-unchanged
  (let [logs (atom [])]
    (with-redefs [db/get-media (fn [id] (get big-media id))
                  assistant/log-images-omitted! (fn [m] (swap! logs conj m))]
      (let [sent (assistant/outgoing-request 7 (guarded-request) "run-1")]
        (is (= 4 (count (image-urls (:messages sent)))))
        (is (every? #(str/starts-with? % "data:") (image-urls (:messages sent))))
        (is (empty? @logs) "the guard did not act, so it logs nothing")))))

(deftest an-answer-run-stores-no-omitted-text-from-the-guard
  (with-redefs [assistant/max-request-body-bytes 5000]
    (with-transport {:messages {128 [(row 1 "user" "Look.") (row 2 "assistant" "A cat.")]}
                     :images {1 [21]}}
      (fn [sent stored]
        (with-redefs [db/get-media (fn [id] (get big-media id))]
          (is (:ok (assistant/start-answer-run! 7 128 42 "And this?" [] "client-1" nil [22])))
          (is (= ["/api/media/21" "/api/media/22"] (image-urls (:messages @stored))))
          (is (not (str/includes? (pr-str @stored) "[image omitted]")))
          (is (str/includes? (pr-str (:messages @sent)) "[image omitted]")))))))

;; ── Body Images (plans/fix-images-uploaded-being-omitted-from-the-context.md
;;    ticket 01) ──────────────────────────────────────────────────────────────

(deftest a-topic-that-is-only-an-image-gives-a-source-turn-with-its-marker
  (with-reads {}
    #(let [r (answer-request 7 chat 50 "What is this?" nil {:model "m"} false true nil [])
           messages (get-in r [:provider-request :messages])
           turns (filter (fn [m] (str/includes? (str (:content m)) "[image not sent]")) messages)
           images (filter (fn [e] (str/includes? (str (:display-label e)) "image 1"))
                    (:evidence r))]
       (is (= 1 (count turns)) "one source turn")
       (is (str/includes? (str (:content (first turns))) "[image not sent] Krebs cycle"))
       (is (= [] (image-urls messages)) "no image bytes are sent in this ticket")
       (is (= 1 (count images)) "one evidence record for the image")
       (is (= "Source image 1 (not sent)" (:display-label (first images))))
       (is (= "Krebs cycle" (:quoted-text (first images))))
       (is (= "[image not sent] Krebs cycle" (:snapshot-content (first images)))))))
