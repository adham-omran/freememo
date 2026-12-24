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
            [freememo.assistant-images :as images]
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
  {1 {:topics/id 1 :topics/kind "repo" :topics/title "atlas"}
   42 {:topics/id 42 :topics/kind "code" :topics/title "ir-spec.md"
       :topics/repo_path "atlas/docs/ir-spec.md" :topics/page_number 37
       :topics/content "<p>My note.</p>"}
   50 {:topics/id 50 :topics/kind "basic" :topics/title "Krebs"
       :topics/content "<p><img src=\"/api/media/42\" alt=\"Krebs cycle\"></p>"}
   51 {:topics/id 51 :topics/kind "basic" :topics/title "Cycle"
       :topics/content "<p><img src=\"/api/media/31\" alt=\"Krebs cycle\"></p>"}
   52 {:topics/id 52 :topics/kind "basic" :topics/title "Cycle"
       :topics/content (str "<p>Before.</p><p><img src=\"/api/media/32\" alt=\"Diagram\"></p>"
                         "<p>After.</p>")}
   53 {:topics/id 53 :topics/kind "basic" :topics/title "Cycle"
       :topics/content "<p>Before.</p>"}
   54 {:topics/id 54 :topics/kind "basic" :topics/title "Unsent"
       :topics/content (str "<p><img src=\"https://example.com/a.png\" alt=\"External\"></p>"
                         "<p><img src=\"data:image/png;base64,AAAA\" alt=\"Inline\"></p>"
                         "<p><img src=\"/api/media/33\" alt=\"Animated\"></p>"
                         "<p><img src=\"/api/media/13\" alt=\"Not yours\"></p>"
                         "<p><img src=\"/api/media/34\" alt=\"Huge\"></p>")}
   60 {:topics/id 60 :topics/kind "epub" :topics/title "Book" :topics/content nil}})

(def ^:private chapters
  "The chapters of EPUB 60: chapter 2 holds a Body Image."
  [{:topics/id 601 :topics/page_number 1 :topics/title "One"
    :topics/content "<p>Chapter one.</p>"}
   {:topics/id 602 :topics/page_number 2 :topics/title "Two"
    :topics/content "<p>See the figure.</p><figure><img src=\"/api/media/32\" alt=\"Figure\"></figure>"}])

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
       :bytes (.getBytes "another reader's image" "UTF-8")}
   31 {:id 31 :user_id 7 :kind "image" :mime_type "image/png" :byte_size 1000
       :bytes (.getBytes "png bytes of 31" "UTF-8")}
   32 {:id 32 :user_id 7 :kind "image" :mime_type "image/webp" :byte_size 1000
       :bytes (.getBytes "webp bytes of 32" "UTF-8")}
   33 {:id 33 :user_id 7 :kind "image" :mime_type "image/gif" :byte_size 1000
       :bytes (.getBytes "gif bytes of 33" "UTF-8")}
   34 {:id 34 :user_id 7 :kind "image" :mime_type "image/png" :byte_size (* 6 1024 1024)
       :bytes (.getBytes "a 6 MiB png" "UTF-8")}})

(def ^:private media-reads
  "Each call of the batched media read, as its ids."
  (atom []))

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
                db/get-media (fn [id] (get media id))
                db/get-media-info-for-user
                (fn [user-id ids]
                  (swap! media-reads conj (vec ids))
                  (into {} (keep (fn [id]
                                   (when-let [m (get media id)]
                                     (when (= user-id (:user_id m))
                                       [id (dissoc m :bytes)]))))
                    ids))
                db/get-epub-reading-chapter (fn [_] 2)
                db/get-epub-chapters (fn [_ start end]
                                       (filterv #(<= start (:topics/page_number %) end)
                                         chapters))]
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
  (is (= (* 18 1024 1024) assistant/max-request-body-bytes)
    "one limit for every model, under Google's 20 MB (D6)")
  (let [doc (:doc (meta #'assistant/max-request-body-bytes))]
    (is (str/includes? doc "50 MiB") "the AI proxy's limit")
    (is (str/includes? doc "20 MB") "Google's limit for a request with inline images")))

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

(deftest an-omitted-image-keeps-the-cache-breakpoint
  (with-redefs [db/get-media (fn [id] (get big-media id))
                assistant/max-request-body-bytes 3000
                assistant/log-images-omitted! (fn [_] nil)]
    (let [breakpoint {:type "ephemeral"}
          stored {:model "provider/m" :stream true
                  :messages [{:role "user"
                              :content [{:type "text" :text "Sources."}
                                        (assoc (ref-part 21) :cache_control breakpoint)]}]}
          sent (assistant/outgoing-request 7 stored "run-1")]
      (is (= [{:type "text" :text "Sources."}
              {:type "text" :text "[image omitted]" :cache_control breakpoint}]
            (content-of sent 0))
        "the guard's text part keeps the breakpoint of the image it replaces (D2)")
      (is (<= (body-bytes sent) 3000))))
  (with-redefs [db/get-media (fn [_] nil)]
    (let [breakpoint {:type "ephemeral"}
          sent (assistant/outgoing-request 7
                 {:model "provider/m"
                  :messages [{:role "user"
                              :content [(assoc (ref-part 99) :cache_control breakpoint)]}]}
                 "run-1")]
      (is (= [{:type "text" :text "[image omitted]" :cache_control breakpoint}]
            (content-of sent 0))
        "a gone media row's text part keeps the breakpoint too"))))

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
       (is (= [] (image-urls messages)) "media 42 has no row, so its image is not sent")
       (is (= 1 (count images)) "one evidence record for the image")
       (is (= "Source image 1 (not sent)" (:display-label (first images))))
       (is (= "Krebs cycle" (:quoted-text (first images))))
       (is (= "[image not sent] Krebs cycle" (:snapshot-content (first images)))))))

;; ── Eligible Body Images reach the model (ticket 02) ─────────────────────────

(defn- page-request
  "The answer request of a new turn on page `page`, with the @ references `refs`."
  ([page] (page-request page nil))
  ([page refs]
   (answer-request 7 chat page "What is this?" refs {:model "m"} false true nil [])))

(defn- source-turns
  "The user turns of `messages` that hold a source header."
  [messages]
  (filterv #(and (= "user" (:role %))
              (str/includes? (pr-str (:content %)) "Source E"))
    messages))

(defn- plain
  "`content` without its cache breakpoint."
  [content]
  (if (sequential? content) (mapv #(dissoc % :cache_control) content) content))

(defn- plain-text [message]
  (let [content (:content message)]
    (if (string? content) content (apply str (map :text content)))))

(deftest a-topic-that-is-one-image-sends-it-in-its-source-turn
  (with-reads {}
    #(let [r (page-request 51)
           [turn :as turns] (source-turns (get-in r [:provider-request :messages]))]
       (is (= 1 (count turns)))
       (is (= [{:type "text" :text "Source E1 — atlas — Source image 1"}
               (ref-part 31)]
             (plain (:content turn)))
         "the header line, then the image part that names its media")
       (is (= "Source image 1" (:display-label (first (:evidence r))))
         "a sent image's label does not say it was not sent")
       (is (= "Krebs cycle" (:snapshot-content (first (:evidence r)))))
       (is (not-any? (fn [e] (some (comp #{"freememo.assistant"} namespace) (keys e)))
             (:evidence r))
         "no private key leaks into the evidence"))))

(deftest text-image-text-keeps-its-order-and-its-text
  (with-reads {}
    #(let [[turn] (source-turns (get-in (page-request 52) [:provider-request :messages]))
           [text-only] (source-turns (get-in (page-request 53) [:provider-request :messages]))]
       (is (= [{:type "text" :text (plain-text text-only)}
               {:type "text" :text "Source E2 — atlas — Source image 1"}
               (ref-part 32)
               {:type "text" :text "Source E3 — atlas — Source excerpt 2\nAfter."}]
             (plain (:content turn)))))))

(deftest a-topic-with-no-image-reads-no-media
  (reset! media-reads [])
  (with-reads {}
    #(let [[turn] (source-turns (get-in (page-request 53) [:provider-request :messages]))]
       (is (= [{:type "text" :text "Source E1 — atlas — Source excerpt 1\nBefore."
                :cache_control {:type "ephemeral"}}]
             (:content turn))
         "a string turn, wrapped by the breakpoint as before")
       (is (= [] @media-reads) "no media read for a request with no image"))))

(deftest an-unsendable-image-keeps-its-marker
  (reset! media-reads [])
  (with-reads {}
    #(let [r (page-request 54)
           messages (get-in r [:provider-request :messages])
           [turn] (source-turns messages)
           content (plain-text turn)]
       (is (= [] (image-urls messages)))
       (doseq [alt ["External" "Inline" "Animated" "Not yours" "Huge"]]
         (is (str/includes? content (str "[image not sent] " alt)) alt))
       (is (= 5 (count (filter (fn [e] (str/ends-with? (:display-label e) " (not sent)"))
                         (:evidence r)))))
       (is (= [[33 13 34]] @media-reads)
         "one read, of the media URLs only"))))

(deftest a-referenced-topic-and-an-epub-window-carry-their-images
  (reset! media-reads [])
  (with-reads {}
    #(let [messages (get-in (page-request 42 [51 60]) [:provider-request :messages])]
       (is (= ["/api/media/31" "/api/media/32"] (image-urls messages)))
       (is (= 1 (count @media-reads)) "one read for the whole request"))))

(deftest the-breakpoint-marks-the-last-part-of-a-parts-turn
  (with-reads {}
    #(let [[turn] (source-turns (get-in (page-request 52) [:provider-request :messages]))
           parts (:content turn)]
       (is (= {:type "ephemeral"} (:cache_control (peek parts))))
       (is (= 1 (count (filter :cache_control parts)))))))

(deftest the-outgoing-copy-of-a-body-image-is-a-data-url
  (with-transport {}
    (fn [sent stored]
      (with-redefs [db/get-assistant-chat (fn [_ _] chat)]
        (is (:ok (assistant/start-answer-run! 7 128 51 "What is it?" [] "client-1" nil [])))
        (is (= ["/api/media/31"] (image-urls (:messages @stored))) "the stored request names it")
        (is (= [(data-url 31)] (image-urls (:messages @sent))))
        (is (str/starts-with? (data-url 31) "data:image/png;base64,"))))))

(deftest a-side-question-sees-the-topics-images
  (with-transport {}
    (fn [sent _]
      (let [!thread (atom (assistant/new-side-thread "A passage." 2))]
        (is (:ok (assistant/ask-side-question! !thread 7 128 52 "Why?")))
        (loop [n 0]
          (when (and (< n 200) (= "streaming" (:status (peek (:turns @!thread)))))
            (Thread/sleep 10)
            (recur (inc n))))
        (is (= [(data-url 32)] (image-urls (:messages @sent))))))))

(deftest a-retry-replays-the-source-images
  (let [snapshot (with-reads {}
                   #(-> (page-request 52) :provider-request (assoc :model "provider/m")))]
    (with-transport {}
      (fn [sent stored]
        (with-redefs [db/get-assistant-run
                      (fn [_ run-uuid]
                        (if (= "failed" run-uuid)
                          {:kind "answer" :status "failed" :chat_id 128 :user_message_id 1
                           :requested_model "m" :request_snapshot snapshot
                           :source_snapshot []}
                          {:status "completed"}))
                      db/get-assistant-message (fn [_ _] {:content "What is this?"})
                      db/get-assistant-message-images (fn [_] {})
                      db/get-assistant-run-evidence (fn [_ _] [])]
          (is (:ok (assistant/retry-answer-run! 7 "failed" "client-2")))
          (is (= ["/api/media/32"] (image-urls (:messages @stored))))
          (is (= [(data-url 32)] (image-urls (:messages @sent)))))))))

;; ── Which Body Images are sent (D4) ─────────────────────────────────────────

(def ^:private png-row {:id 31 :user_id 7 :kind "image" :mime_type "image/png" :byte_size 1000})

(deftest the-eligibility-of-one-body-image
  (let [sent? (fn [src row] (images/body-image-sent? 7 src row))]
    (is (true? (sent? "/api/media/31" png-row)))
    (is (true? (sent? "/api/media/31" (assoc png-row :mime_type "image/jpeg"))))
    (is (true? (sent? "/api/media/31" (assoc png-row :mime_type "image/WEBP"))))
    (is (true? (sent? "/api/media/31" (assoc png-row :byte_size images/body-image-max-bytes)))
      "exactly 5 MiB goes")
    (testing "every other image keeps its marker"
      (is (false? (sent? "https://example.com/a.png" png-row)) "an external URL")
      (is (false? (sent? "data:image/png;base64,AAAA" png-row)) "a data: URL")
      (is (false? (sent? nil png-row)) "no src")
      (is (false? (sent? "/api/media/31" nil)) "a missing row")
      (is (false? (sent? "/api/media/31" (assoc png-row :user_id 8))) "another user's row")
      (is (false? (sent? "/api/media/31" (assoc png-row :id 32))) "a row of another id")
      (is (false? (sent? "/api/media/31" (assoc png-row :kind "video"))) "not kind image")
      (is (false? (sent? "/api/media/31" (assoc png-row :mime_type "image/gif"))) "a GIF")
      (is (false? (sent? "/api/media/31" (assoc png-row :mime_type "image/avif"))) "an AVIF")
      (is (false? (sent? "/api/media/31" (assoc png-row :byte_size (* 6 1024 1024))))
        "a 6 MiB file")
      (is (false? (sent? "/api/media/31" (dissoc png-row :byte_size))) "an unknown size"))
    (is (= 5242880 images/body-image-max-bytes))
    (is (= #{"image/png" "image/jpeg" "image/webp"} images/body-image-mime-types))))

;; ── At most 8 Body Images, each counted against its budget (ticket 03, D5) ──

(defn- img [id alt]
  (str "<p><img src=\"/api/media/" id "\" alt=\"" alt "\"></p>"))

(def ^:private many-media
  "Eligible PNG rows 101 to 130."
  (into {} (map (fn [id] [id {:id id :user_id 7 :kind "image" :mime_type "image/png"
                              :byte_size 1000 :bytes (.getBytes (str "png " id) "UTF-8")}]))
    (range 101 131)))

(def ^:private many-topics
  {70 {:topics/id 70 :topics/kind "basic" :topics/title "Ten"
       :topics/content (apply str "<p>Intro.</p>"
                         (map #(img (+ 100 %) (str "Alt " %)) (range 1 11)))}
   71 {:topics/id 71 :topics/kind "basic" :topics/title "Seven"
       :topics/content (apply str (map #(img (+ 100 %) (str "Seven " %)) (range 1 8)))}
   72 {:topics/id 72 :topics/kind "basic" :topics/title "Four"
       :topics/content (apply str (map #(img (+ 110 %) (str "Four " %)) (range 1 5)))}
   73 {:topics/id 73 :topics/kind "basic" :topics/title "Six"
       :topics/content (apply str (map #(img (+ 100 %) (str "Six " %)) (range 1 7)))}
   80 {:topics/id 80 :topics/kind "epub" :topics/title "Atlas" :topics/content nil}})

(def ^:private atlas-chapters
  "EPUB 80, read at chapter 4: chapter 1 is far and comes first, chapter 4 is
   the center."
  [{:topics/id 801 :topics/page_number 1 :topics/title "Far"
    :topics/content (str "<p>Far text.</p>" (img 121 "Far figure"))}
   {:topics/id 802 :topics/page_number 2 :topics/title "Two" :topics/content "<p>Two.</p>"}
   {:topics/id 803 :topics/page_number 3 :topics/title "Three" :topics/content "<p>Three.</p>"}
   {:topics/id 804 :topics/page_number 4 :topics/title "Center"
    :topics/content (str "<p>Center text.</p>" (img 122 "Center figure"))}])

(defn- with-many-reads
  "`with-reads`, with the topics, media and EPUB of this section, and EPUB 80
   holding `chapters`."
  ([f] (with-many-reads atlas-chapters f))
  ([chapters f]
   (with-reads {}
     (fn []
      (let [reads-media db/get-media-info-for-user]
        (with-redefs [db/get-topic-for-user (fn [_ id] (get (merge topics many-topics) id))
                      db/get-topic (fn [id] (get (merge topics many-topics) id))
                      db/get-media (fn [id] (get (merge media many-media) id))
                      db/get-media-info-for-user
                      (fn [user-id ids]
                        (merge (reads-media user-id ids)
                          (into {} (keep (fn [id] (when-let [m (get many-media id)]
                                                    [id (dissoc m :bytes)])))
                            ids)))
                      db/get-epub-reading-chapter (fn [_] 4)
                      db/get-epub-chapters (fn [_ start end]
                                             (filterv #(<= start (:topics/page_number %) end)
                                               chapters))]
          (f)))))))

(defn- media-urls [ids] (mapv #(str "/api/media/" %) ids))

(deftest the-cap-is-eight
  (is (= 8 images/max-body-images-per-request)))

(deftest a-topic-with-ten-images-sends-the-first-eight
  (with-many-reads
    #(let [r (page-request 70)
           messages (get-in r [:provider-request :messages])
           text (apply str (map plain-text (source-turns messages)))
           label (fn [alt] (:display-label (first (filter (fn [e] (= alt (:quoted-text e)))
                                                    (:evidence r)))))]
       (is (= (media-urls (range 101 109)) (image-urls messages)))
       (is (str/includes? text "[image not sent] Alt 9"))
       (is (str/includes? text "[image not sent] Alt 10"))
       (is (str/ends-with? (label "Alt 9") " (not sent)"))
       (is (str/ends-with? (label "Alt 10") " (not sent)"))
       (is (not (str/ends-with? (label "Alt 8") " (not sent)"))))))

(deftest an-epub-window-past-the-cap-sends-its-center-chapters-images-first
  (with-many-reads
    #(let [r (page-request 71 [80])
           messages (get-in r [:provider-request :messages])
           text (apply str (map plain-text (source-turns messages)))]
       (is (= (media-urls [101 102 103 104 105 106 107 122]) (image-urls messages))
         "the current topic's 7, then the center chapter's, not the far one's")
       (is (str/includes? text "[image not sent] Far figure"))
       (is (str/includes? text "Far text.") "the far chapter keeps its text"))))

(deftest the-current-topics-images-go-before-a-references
  (with-many-reads
    #(let [messages (get-in (page-request 73 [72]) [:provider-request :messages])
           text (apply str (map plain-text (source-turns messages)))]
       (is (= (media-urls [101 102 103 104 105 106 111 112]) (image-urls messages)))
       (is (str/includes? text "[image not sent] Four 3"))
       (is (str/includes? text "[image not sent] Four 4")))))

(deftest a-window-whose-images-pass-its-budget-keeps-its-text
  (testing "three images in a short center chapter: two fit in the window budget"
    (with-many-reads
      [{:topics/id 804 :topics/page_number 4 :topics/title "Center"
        :topics/content (str "<p>Center text.</p>" (img 122 "One") (img 123 "Two")
                          (img 124 "Three") "<p>Closing text.</p>")}]
      #(let [messages (get-in (page-request 53 [80]) [:provider-request :messages])
             text (apply str (map plain-text (source-turns messages)))]
         (is (= (media-urls [122 123]) (image-urls messages)))
         (is (str/includes? text "[image not sent] Three"))
         (is (str/includes? text "Center text."))
         (is (str/includes? text "Closing text.")))))
  (testing "a center chapter whose text fills the budget sends no image"
    (let [long-text (str "<p>" (str/join " " (repeat 6000 "word")) "</p>")]
      (with-many-reads
        [{:topics/id 804 :topics/page_number 4 :topics/title "Center"
          :topics/content (str long-text (img 122 "Late") "<p>The end.</p>")}]
        #(let [messages (get-in (page-request 53 [80]) [:provider-request :messages])
               text (apply str (map plain-text (source-turns messages)))]
           (is (= [] (image-urls messages)))
           (is (str/includes? text "[image not sent] Late"))
           (is (str/includes? text "The end.") "no text is dropped for the image")))))
  (testing "a center chapter past the budget is cut, and a sent image counts in the cut"
    (let [half (str "<p>" (str/join " " (repeat 3000 "<b>word</b>")) "</p>")
          content (str (img 122 "First") half half "<p>Tail.</p>")]
      (with-many-reads
        [{:topics/id 804 :topics/page_number 4 :topics/title "Center"
          :topics/content content}]
        #(let [messages (get-in (page-request 53 [80]) [:provider-request :messages])
               text (apply str (map plain-text (source-turns messages)))]
           (is (< 40000 (count content)) "the chapter alone passes the window budget")
           (is (= (media-urls [122]) (image-urls messages)))
           (is (str/includes? text "is too long to read in one turn"))
           (is (not (str/includes? text "Tail."))
             "its text alone, 30,000 characters, would fit, but the image took the room")))))
  (testing "a sent image counts 16,400 characters, not 16,400 and its tag"
    (let [images (str (img 122 "One") (img 123 "Two"))
          ;; The html length leaves 2 * 16,400 + 20 characters of room. Each
          ;; image's tag is longer than 10, so both fit only when its tag is
          ;; not counted twice.
          length (- 40000 (* 2 16400) -20)
          filler (apply str (repeat (- length (count images) (count "<p></p>")) "x"))
          content (str "<p>" filler "</p>" images)]
      (with-many-reads
        [{:topics/id 804 :topics/page_number 4 :topics/title "Center"
          :topics/content content}]
        #(let [messages (get-in (page-request 53 [80]) [:provider-request :messages])]
           (is (= length (count content)))
           (is (= (media-urls [122 123]) (image-urls messages)))))))
  (testing "a farther chapter does not fit beside the center chapter's images"
    (with-many-reads
      [{:topics/id 803 :topics/page_number 3 :topics/title "Near"
        :topics/content (str "<p>" (str/join " " (repeat 1600 "near")) "</p>")}
       {:topics/id 804 :topics/page_number 4 :topics/title "Center"
        :topics/content (str "<p>Center text.</p>" (img 122 "One") (img 123 "Two"))}]
      #(let [messages (get-in (page-request 53 [80]) [:provider-request :messages])
             text (apply str (map plain-text (source-turns messages)))]
         (is (= (media-urls [122 123]) (image-urls messages)))
         (is (not (str/includes? text "near near")) "8,000 characters do not fit after two images, and would fit without them")))))

(deftest a-source-turn-image-counts-as-image-tokens
  (with-many-reads
    #(let [messages (get-in (page-request 51) [:provider-request :messages])
           without (mapv (fn [m] (if (sequential? (:content m))
                                   (update m :content (fn [c] (filterv (fn [p] (not= "image_url" (:type p))) c)))
                                   m))
                     messages)]
       (is (= ["/api/media/31"] (image-urls messages)))
       (is (= 4100 budget/image-tokens))
       (is (= 4100 (- (budget/request-tokens messages) (budget/request-tokens without)))))))

;; ── The guard drops Body Images before Attached Images (ticket 04, D6) ─────

(defn- answer-sent
  "The request that leaves the server for a new turn on page 51, whose Body
   Image is media 31, with Attached Image 11, under the guard's limit `limit`."
  [limit]
  (with-redefs [assistant/max-request-body-bytes limit
                assistant/log-images-omitted! (fn [_] nil)]
    (let [result (atom nil)]
      (with-transport {}
        (fn [sent _]
          (with-redefs [db/get-media (fn [id]
                                       (assoc (media id) :bytes (byte-array 3000 (byte id))))]
            (is (:ok (assistant/start-answer-run! 7 128 51 "And this?" [] "client-1" nil [11])))
            (reset! result @sent))))
      @result)))

(deftest the-guard-drops-a-body-image-before-an-attached-image
  (let [whole (answer-sent Long/MAX_VALUE)
        [body attached] (image-urls (:messages whole))
        sent (answer-sent (dec (body-bytes whole)))
        messages (:messages sent)
        [source] (source-turns messages)
        urls (image-urls messages)]
    (is (and (str/starts-with? body "data:") (str/starts-with? attached "data:"))
      "under no limit both images leave as data URLs")
    (is (some #{{:type "text" :text "[image omitted]"}} (:content source))
      "the Body Image in the source turn is replaced")
    (is (= [attached] urls) "the reader's Attached Image is kept")
    (is (= "user" (:role (peek messages))))
    (is (some #{attached} (map #(get-in % [:image_url :url]) (:content (peek messages))))
      "in the transcript's new turn")))

(deftest a-branch-turn-text-names-each-attached-image
  (is (= "[image]" images/branch-image-text))
  (is (= "What is this? [image] [image]" (images/branch-turn-text "What is this?" [1 2]))
    "the text, then one marker per image, joined by spaces (D9)")
  (is (= "[image]" (images/branch-turn-text "" [1])) "an image-only turn is the marker alone")
  (is (= "[image]" (images/branch-turn-text nil [1])))
  (is (= "Why?" (images/branch-turn-text "Why?" nil)) "a turn with no image is unchanged")
  (is (= "Why?" (images/branch-turn-text "Why?" []))))
