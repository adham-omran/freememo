(ns freememo.openrouter-test
  "Covers freememo.openrouter/message-content and retryable-cause? — the gate
   between a 200 response and the JSON parser. It also covers the request-field
   seam where registry capabilities become OpenRouter parameters.

   Anchor: a production card generation received a 200 whose
   choices[0].message.content was null, and the parser reported it as
   unreadable structured output. Each cause below must classify distinctly, and the terminal
   one (refusal) must not be retried."
  (:require [cheshire.core :as json]
            [clj-http.client :as http]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.ai-tiers :as ai-tiers]
            [freememo.card-models :as card-models]
            [freememo.config :as config]
            [freememo.db :as db]
            [freememo.llm-json :as llm-json]
            [freememo.ocr-models :as ocr-models]
            [freememo.openrouter :as openrouter]
            [freememo.settings :as settings])
  (:import [java.io ByteArrayInputStream]))

(defn- body
  "A parsed 200 chat-completion body with one choice built from `choice`."
  [choice & {:as extra}]
  (merge {:choices [choice] :usage {:cost 0.001 :completion_tokens 12}} extra))

(defn- cause-of [b]
  (try (openrouter/message-content b)
    (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(deftest returns-content-when-present
  (is (= "[{:q \"a\" :a \"b\"}]"
        (openrouter/message-content (body {:message {:content "[{:q \"a\" :a \"b\"}]"}
                                           :finish_reason "stop"})))))

(deftest classifies-silent-empty
  (testing "the incident: content null, finish_reason stop, no refusal"
    (is (= :freememo.openrouter/empty-content
          (cause-of (body {:message {:content nil} :finish_reason "stop"})))))
  (testing "blank-but-present content is the same cause, not a parse failure"
    (is (= :freememo.openrouter/empty-content
          (cause-of (body {:message {:content "   \n"} :finish_reason "stop"})))))
  (testing "structured (non-string) content cannot leak past the string post-condition"
    (is (= :freememo.openrouter/empty-content
          (cause-of (body {:message {:content [{:type "text" :text "hi"}]}
                           :finish_reason "stop"}))))))

(deftest classifies-refusal
  (testing "OpenAI-family refusal field"
    (is (= :freememo.openrouter/refused
          (cause-of (body {:message {:content nil :refusal "I can't help with that."}
                           :finish_reason "stop"})))))
  (testing "content_filter finish reason"
    (is (= :freememo.openrouter/refused
          (cause-of (body {:message {:content nil} :finish_reason "content_filter"})))))
  (testing "provider-native safety stop"
    (is (= :freememo.openrouter/refused
          (cause-of (body {:message {:content nil} :finish_reason "stop"
                           :native_finish_reason "SAFETY"}))))))

(deftest classifies-truncation
  (testing "reasoning consumed the budget — OpenAI wording"
    (is (= :freememo.openrouter/truncated
          (cause-of (body {:message {:content nil} :finish_reason "length"})))))
  (testing "Gemini native wording"
    (is (= :freememo.openrouter/truncated
          (cause-of (body {:message {:content ""} :finish_reason "error"
                           :native_finish_reason "MAX_TOKENS"}))))))

(deftest classifies-missing-choices
  (testing "no choices at all"
    (is (= :freememo.openrouter/no-choices
          (cause-of {:choices [] :usage {}}))))
  (testing "choice without a message"
    (is (= :freememo.openrouter/no-choices
          (cause-of (body {:finish_reason "error"})))))
  (testing "200 carrying a body-level provider error"
    (is (= :freememo.openrouter/no-choices
          (cause-of (body {:message {:content nil}}
                      :error {:message "upstream provider failed"}))))))

(deftest refusal-outranks-truncation
  (testing "fixed precedence: a refused+truncated response is terminal"
    (is (= :freememo.openrouter/refused
          (cause-of (body {:message {:content nil :refusal "No."}
                           :finish_reason "length"}))))))

(deftest throw-carries-diagnostic-shape
  (testing "the fields the incident report lacked"
    (let [data (try (openrouter/message-content
                      (body {:message {:content nil :refusal "No."}
                             :finish_reason "content_filter"
                             :native_finish_reason "SAFETY"})
                      {:feature :cards :user-id 7})
                 (catch clojure.lang.ExceptionInfo e (ex-data e)))]
      (is (= "content_filter" (:finish-reason data)))
      (is (= "SAFETY" (:native-finish-reason data)))
      (is (= "No." (:refusal data)))
      (is (= 1 (:choices data)))
      (is (= {:cost 0.001 :completion_tokens 12} (:usage data)))
      (is (= :cards (:feature data)))
      (is (= 7 (:user-id data))))))

(deftest retryable-causes-are-retryable
  (doseq [cause [:freememo.openrouter/empty-content
                 :freememo.openrouter/truncated
                 :freememo.openrouter/no-choices
                 :freememo.llm-json/unparseable]]
    (is (true? (openrouter/retryable-cause? (ex-info "x" {:type cause})))
      (str cause " must be retryable"))))

(deftest terminal-and-untyped-failures-are-not-retryable
  (testing "a refusal is deterministic — retrying resends identical input"
    (is (false? (openrouter/retryable-cause?
                  (ex-info "x" {:type :freememo.openrouter/refused})))))
  (testing "transport and precondition failures must not consume attempts"
    (doseq [e [(ex-info "OpenRouter HTTP 401" {:type :freememo.openrouter/api-error
                                               :status 401})
               (ex-info "OpenRouter API key not configured" {})
               (ex-info "No content provided" {})
               (ex-info "out of credits" {:type :freememo.cards/insufficient-credits})
               (Exception. "socket reset")
               nil]]
      (is (false? (openrouter/retryable-cause? e))
        (str "must not retry: " (some-> e ex-message))))))

(deftest parser-cause-is-the-one-the-predicate-names
  (testing "llm-json's typed throw and openrouter's retryable set agree"
    (let [e (try (llm-json/parse-response-field "prose with no payload"
                   :cards :vector)
               (catch clojure.lang.ExceptionInfo ex ex))]
      (is (true? (openrouter/retryable-cause? e))))))

(deftest chat-completion-fields-projects-model-capabilities
  (testing "a supported optional parameter remains"
    (let [entry (card-models/resolve-model "claude-sonnet-5")]
      (is (= {:model "anthropic/claude-sonnet-5"
              :reasoning_effort "low"
              :verbosity "high"}
            (openrouter/chat-completion-fields entry
              {:reasoning_effort "low" :verbosity "high" :temperature 0.2})))))
  (testing "unsupported optional parameters are omitted"
    ;; No current entry lacks both, so the entry is a literal. Claude Haiku 4.5
    ;; was the registry's example until it retired on 2026-09-23.
    (let [entry {:id "json-only" :openrouter-model "example/json-only"
                 :supported-parameters #{:response_format}}]
      (is (= {:model "example/json-only"}
            (openrouter/chat-completion-fields entry
              {:reasoning_effort "low" :verbosity "high"})))))
  (testing "a text-only request gets no structured fields"
    (let [fields (openrouter/chat-completion-fields
                   (card-models/resolve-model "gpt-6.2-sol")
                   {:reasoning_effort "low"})]
      (is (not (contains? fields :response_format)))
      (is (not (get-in fields [:provider :require_parameters]))))))

(deftest a-response-schema-reaches-only-an-entry-with-structured-outputs
  (let [schema {:type "object" :properties {} :required [] :additionalProperties false}
        fields-for #(let [entry (card-models/resolve-model %)]
                      (openrouter/with-response-schema entry
                        (openrouter/structured-chat-completion-fields entry {}) "example" schema))]
    (testing "an entry that records structured outputs gets a strict schema and keeps its routing"
      (is (= {:type "json_schema" :json_schema {:name "example" :strict true :schema schema}}
            (:response_format (fields-for "gemini-3.8-flash"))))
      (is (= {:sort "throughput" :max_price {:prompt 0.15 :completion 0.50} :require_parameters true}
            (:provider (fields-for "glm-5.3-flash")))))
    (testing "an entry with no structured-output provider keeps JSON mode"
      ;; No registry entry lacks structured outputs since Ling retired, so the
      ;; entry is built here.
      (let [entry {:id "json-only" :openrouter-model "example/json-only"
                   :supported-parameters #{:response_format :reasoning_effort}}]
        (is (= {:type "json_object"}
               (:response_format (openrouter/with-response-schema entry
                                   (openrouter/structured-chat-completion-fields entry {})
                                   "example" schema))))))))

(deftest structured-chat-fields-require-json-compatible-routes
  (testing "an unpinned model gets JSON mode and parameter-compatible routing"
    (is (= {:model "openai/gpt-6.2-sol"
            :reasoning_effort "low"
            :response_format {:type "json_object"}
            :provider {:require_parameters true}}
          (openrouter/structured-chat-completion-fields
            (card-models/resolve-model "gpt-6.2-sol")
            {:reasoning_effort "low" :verbosity "high"}))))
  (testing "the GLM provider routing is merged, not replaced"
    (is (= {:model "z-ai/glm-5.3-flash"
            :reasoning_effort "low"
            :response_format {:type "json_object"}
            :provider {:sort "throughput"
                       :max_price {:prompt 0.15 :completion 0.50}
                       :require_parameters true}}
          (openrouter/structured-chat-completion-fields
            (card-models/resolve-model "glm-5.3-flash")
            {:reasoning_effort "low" :verbosity "high"}))))
  (testing "an incompatible registry entry fails before transport"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo
          #"does not support structured JSON"
          (openrouter/structured-chat-completion-fields
            {:id "bad" :openrouter-model "example/bad"
             :supported-parameters #{:reasoning_effort}}
            {})))))

(deftest reasoning-none-is-dropped-only-where-the-provider-refuses-it
  (testing "a mandatory-reasoning entry loses the field"
    ;; Measured 2026-09-08: OpenRouter answers reasoning_effort "none" on these
    ;; with HTTP 400 `Reasoning is mandatory for this endpoint and cannot be
    ;; disabled`. The Settings dropdown offers None, so before this every card
    ;; generation, KG step and assistant turn by such a user failed.
    ;; GPT-6.2 Sol, and GPT-6.1 Sol before it, measured 2026-12-02: the same 400.
    (doseq [id ["gemini-3.8-flash" "gemini-3.5-flash-lite" "glm-5.3-flash"
                "gpt-6.2-sol" "gpt-6.1-sol"]]
      (let [fields (openrouter/chat-completion-fields
                     (card-models/resolve-model id) {:reasoning_effort "none"})]
        (is (not (contains? fields :reasoning_effort)) id))))
  (testing "the same entry keeps every other effort value"
    (is (= "low" (:reasoning_effort
                   (openrouter/chat-completion-fields
                     (card-models/resolve-model "gemini-3.8-flash")
                     {:reasoning_effort "low"})))))
  (testing "an entry that permits none keeps it"
    (doseq [id ["gpt-6-luna" "claude-sonnet-5"]]
      (is (= "none" (:reasoning_effort
                      (openrouter/chat-completion-fields
                        (card-models/resolve-model id)
                        {:reasoning_effort "none"})))
        id)))
  (testing "the flagged set is the one measured against OpenRouter"
    (is (= #{"gemini-3.8-flash" "gemini-3.5-flash-lite" "glm-5.3-flash" "gpt-6.2-sol"}
          (into #{} (comp (filter :reasoning-mandatory?) (map :id))
            card-models/registry))))
  (testing "the OCR registry carries no reasoning flag, because its lane sends
            no reasoning_effort — ocr.clj builds its body from model-fields
            alone. A flag there would be metadata no code reads."
    (is (empty? (filter :reasoning-mandatory? ocr-models/registry)))))

(deftest the-model-retired-on-2026-12-02-leaves-the-picker-and-redirects
  (is (not (some #{"gpt-6.1-sol"} (map :id card-models/registry))))
  (is (= "openai/gpt-6.2-sol"
         (:openrouter-model (card-models/resolve-model "gpt-6.1-sol"))))
  (testing "the default and every Best-level Sol run the new Sol"
    (is (= "gpt-6.2-sol" card-models/default-id))
    (is (= "gpt-6.2-sol" (get-in ai-tiers/presets [:cards "best" "model"])))
    (is (= "gpt-6.2-sol" (get-in ai-tiers/presets [:assistant "best" "assistant_model"])))
    (is (= "gpt-6.2-sol" (get-in ai-tiers/presets [:quiz "best" "kg_grade_model"])))
    (is (= "gpt-6.2-sol" (get-in ai-tiers/presets [:kg "best" "kg_extract_model"])))
    (is (= "gpt-6.2-sol" (get-in ai-tiers/presets [:kg "best" "kg_synthesis_question_model"]))))
  (testing "no level names a retired card model"
    (let [current (set (map :id card-models/registry))]
      (doseq [task [:cards :assistant :quiz :kg]
              [level settings] (get ai-tiers/presets task)
              [k v] settings
              :when (re-find #"model" k)]
        (is (current v) [task level k v])))))

(deftest the-models-retired-on-2026-10-26-leave-the-picker-and-redirect
  (doseq [[old new slug] [["gpt-6-sol" "gpt-6.2-sol" "openai/gpt-6.2-sol"]
                          ["deepseek-v4-flash" "deepseek-v4.1-flash"
                           "deepseek/deepseek-v4.1-flash-1017"]]]
    (is (not (some #{old} (map :id card-models/registry))) old)
    (is (= new (:id (card-models/resolve-model old))) old)
    (is (= slug (:openrouter-model (card-models/resolve-model old))) old))
  (testing "the scanning picker keeps GPT-6 Sol"
    (is (= "openai/gpt-6-sol"
          (:openrouter-model (ocr-models/resolve-model "openai-gpt-6-sol"))))))

(deftest the-models-retired-on-2026-09-23-leave-the-picker-and-redirect
  (let [moves {"gpt-5.1" "gpt-6.2-sol" "gpt-5.6-luna" "gpt-6-luna"
               "gpt-5.6-terra" "gpt-6.2-sol" "gpt-5.6-sol" "gpt-6.2-sol"
               "gemini-3-flash" "gemini-3.8-flash" "gemini-3.6-flash" "gemini-3.8-flash"
               "claude-haiku-4.5" "claude-sonnet-5"}]
    (doseq [[old new] moves]
      (is (not (some #{old} (map :id card-models/registry))) old)
      (is (= new (:id (card-models/resolve-model old))) old))
    (testing "every successor is a current entry, so no redirect needs a second hop"
      (doseq [[registry retired] [[card-models/registry card-models/retired]
                                  [ocr-models/registry ocr-models/retired]]
              {:keys [superseded-by]} retired]
        (is (some #{superseded-by} (map :id registry)) superseded-by))))
  (testing "the scanning picker lost the same models"
    (doseq [[old new] {"openai-gpt-5.1" "openai-gpt-6-sol" "openai-gpt-5.6-luna" "openai-gpt-6-luna"
                       "openai-gpt-5.6-terra" "openai-gpt-6-sol" "openai-gpt-5.6-sol" "openai-gpt-6-sol"
                       "gemini-3-flash" "gemini-3.8-flash" "gemini-3.6-flash" "gemini-3.8-flash"}]
      (is (not (some #{old} (map :id ocr-models/registry))) old)
      (is (= new (:id (ocr-models/resolve-model old))) old))))

(deftest a-retired-id-resolves-to-its-successor-in-both-registries
  (testing "the retired id is gone from the picker"
    (doseq [registry [card-models/registry ocr-models/registry]]
      (is (not (some #{"gemini-3.5-flash"} (map :id registry))))))
  (testing "a stored selection runs the successor, not a fallback default"
    (doseq [[resolve effective] [[card-models/resolve-model card-models/effective-id]
                                 [ocr-models/resolve-model ocr-models/effective-id]]]
      (is (= "gemini-3.8-flash" (effective "gemini-3.5-flash")))
      (is (= "google/gemini-3.8-flash"
            (:openrouter-model (resolve "gemini-3.5-flash"))))))
  (testing "an unknown id still resolves to nil, for the caller to reject"
    (is (nil? (card-models/resolve-model "no-such-model")))
    (is (= "no-such-model" (card-models/effective-id "no-such-model"))))
  (testing "a retired entry names no OpenRouter model"
    ;; The redirect is the only way to call one. An entry that kept its slug
    ;; could still be reached by a path that reads the registry directly.
    (doseq [entry (concat card-models/retired ocr-models/retired)]
      (is (nil? (:openrouter-model entry)) (:id entry))
      (is (some? (:label entry)) (:id entry))
      (is (some? (:superseded-by entry)) (:id entry)))))

(deftest every-card-model-supports-json-object-output
  (doseq [entry card-models/registry]
    (is (contains? (:supported-parameters entry) :response_format)
      (:id entry))))

(deftest model-fields-carries-the-pin-only-when-the-entry-has-one
  (testing "an entry without :provider yields the slug alone"
    (is (= {:model "google/gemini-3-flash-preview"}
          (openrouter/model-fields {:id "gemini-3-flash"
                                    :openrouter-model "google/gemini-3-flash-preview"}))))
  (testing "a routed entry passes its provider object verbatim"
    (is (= {:model "z-ai/glm-5.3-flash"
            :provider {:sort "price" :max_price {:prompt 0.15 :completion 0.50}}}
          (openrouter/model-fields
            {:id "glm-5.3-flash"
             :openrouter-model "z-ai/glm-5.3-flash"
             :provider {:sort "price"
                        :max_price {:prompt 0.15 :completion 0.50}}})))))

(deftest every-chat-registry-entry-yields-a-slug
  (testing "both registries, every entry that names an OpenRouter model"
    (doseq [entry (concat card-models/registry ocr-models/registry)
            :when (:openrouter-model entry)]
      (is (string? (:model (openrouter/model-fields entry))) (:id entry)))))

(deftest stream-chunk-metadata-keeps-only-reported-facts
  (is (= {:generation-id "gen-1"
          :resolved-model "provider/model"
          :provider-name "Provider"
          :input-tokens 120
          :output-tokens 35
          :reasoning-tokens 9
          :cached-tokens 80
          :cache-write-tokens 12
          :web-search-requests 1
          :cost-usd 0.0042}
        (openrouter/stream-chunk-metadata
          {:id "gen-1"
           :model "provider/model"
           :provider "Provider"
           :usage {:prompt_tokens 120
                   :completion_tokens 35
                   :cost 0.0042
                   :server_tool_use {:web_search_requests 1}
                   :prompt_tokens_details {:cached_tokens 80
                                           :cache_write_tokens 12}
                   :completion_tokens_details {:reasoning_tokens 9}}})))
  (is (= {} (openrouter/stream-chunk-metadata {:choices []}))))

(deftest usage-tokens-reads-every-openrouter-count
  (testing "a full usage object"
    (is (= {:input-tokens 1200 :cached-tokens 1024
            :output-tokens 300 :reasoning-tokens 120}
          (openrouter/usage-tokens
            {:prompt_tokens 1200 :completion_tokens 300 :cost 0.004
             :prompt_tokens_details {:cached_tokens 1024}
             :completion_tokens_details {:reasoning_tokens 120}}))))
  (testing "an unreported count stays absent, never zero"
    (is (= {:input-tokens 10 :output-tokens 0}
          (openrouter/usage-tokens {:prompt_tokens 10 :completion_tokens 0})))
    (is (= {} (openrouter/usage-tokens {:cost 0.01})))
    (is (= {} (openrouter/usage-tokens nil)))))

(deftest native-web-search-support-and-sources-are-explicit
  (is (card-models/native-web-search-supported? "gpt-6.2-sol"))
  (is (not (card-models/native-web-search-supported? "glm-5.3-flash")))
  (is (every? (comp card-models/web-search-supported? :id)
        card-models/registry))
  (is (= {:tools [{:type "openrouter:web_search"
                   :parameters {:engine "exa"}}]
          :tool_choice "required"}
        (openrouter/web-search-fields "exa")))
  (testing "Gemini searches with Exa: its native search ends every required
            search with finish_reason error and no text (measured 2026-11-11)"
    (is (= "exa" (card-models/web-search-engine "gemini-3.8-flash")))
    (is (= "exa" (card-models/web-search-engine "gemini-3.5-flash-lite")))
    (is (= "exa" (card-models/web-search-engine "gemini-3-flash"))
      "a retired Gemini id resolves to its successor's engine"))
  (testing "other models keep OpenRouter's automatic choice"
    (is (= "auto" (card-models/web-search-engine "gpt-6.2-sol")))
    (is (= "auto" (card-models/web-search-engine "claude-sonnet-5"))))
  (is (nil? (card-models/web-search-engine "no-such-model"))
    "an unknown model gets no search")
  (is (= [{:title "OpenRouter docs" :url "https://openrouter.ai/docs"}]
        (openrouter/web-source-links
          [{:type "url_citation"
            :url_citation {:title "OpenRouter docs"
                           :url "https://openrouter.ai/docs"}}
           {:type "url_citation"
            :url_citation {:title "Duplicate"
                           :url "https://openrouter.ai/docs"}}
           {:type "file_citation"
            :file_citation {:file_id "ignored"}}]))))

(deftest streaming-preserves-whitespace-and-publishes-early-metadata
  (let [sse (str "data: {\"id\":\"gen-1\",\"model\":\"provider/model\","
              "\"choices\":[{\"delta\":{\"content\":\"Hello\"}}]}\n\n"
              "data: {\"choices\":[{\"delta\":{\"content\":\" \"}}]}\n\n"
              "data: {\"choices\":[{\"delta\":{\"content\":\"world\"}}],"
              "\"usage\":{\"prompt_tokens\":7,\"completion_tokens\":3,"
              "\"cost\":0.001}}\n\n"
              "data: [DONE]\n\n")
        deltas (atom [])
        metadata (atom [])]
    (with-redefs [http/post
                  (fn [_ _]
                    {:status 200 :headers {}
                     :body (ByteArrayInputStream. (.getBytes sse "UTF-8"))})]
      (let [result (openrouter/chat-completion-stream!
                     "key" {:stream true :messages []} {:feature :test}
                     #(swap! deltas conj %)
                     #(swap! metadata conj %))]
        (is (= ["Hello" " " "world"] @deltas))
        (is (= "Hello world" (:text result)))
        (is (= "gen-1" (:generation-id (first @metadata))))
        (is (= 7 (:input-tokens (:metadata result))))
        (is (= 3 (:output-tokens (:metadata result))))
        (is (= 0.001 (:cost-usd (:metadata result))))))))

(deftest a-stream-that-finishes-with-error-fails-with-the-provider-error
  ;; The chunks Gemini 3.8 Flash sent on 2026-11-11 when its native web search
  ;; failed: reasoning, then finish_reason "error" with no text, then usage.
  (let [sse (str "data: {\"id\":\"gen-9\",\"choices\":[{\"delta\":"
              "{\"role\":\"assistant\",\"reasoning\":\"Searching\"}}]}\n\n"
              "data: {\"id\":\"gen-9\",\"choices\":[{\"delta\":{\"content\":\"\"},"
              "\"finish_reason\":\"error\",\"native_finish_reason\":null}]}\n\n"
              "data: {\"id\":\"gen-9\",\"choices\":[{\"delta\":{\"content\":\"\"},"
              "\"finish_reason\":\"error\"}],"
              "\"usage\":{\"prompt_tokens\":366,\"completion_tokens\":3364,"
              "\"cost\":0}}\n\n"
              "data: [DONE]\n\n")
        metadata (atom [])]
    (with-redefs [http/post
                  (fn [_ _]
                    {:status 200 :headers {}
                     :body (ByteArrayInputStream. (.getBytes sse "UTF-8"))})]
      (let [error (try (openrouter/chat-completion-stream!
                         "key" {:stream true :messages []} {:feature :test}
                         (fn [_]) #(swap! metadata conj %))
                       nil
                       (catch clojure.lang.ExceptionInfo e e))]
        (is (some? error) "the stream must not return as an empty answer")
        (is (= "The model's provider ended the reply with an error."
              (ex-message error)))
        (is (= 0 (some :cost-usd @metadata))
          "the usage after the error still reaches the caller, for billing")))))

(deftest glm-5-3-flash-is-price-capped-in-both-registries
  (testing "the cap is the reason the entry exists at its price"
    (doseq [resolve [card-models/resolve-model ocr-models/resolve-model]]
      (is (= {:model "z-ai/glm-5.3-flash"
              :provider {:sort "throughput"
                         :max_price {:prompt 0.15 :completion 0.50}}}
            (openrouter/model-fields (resolve "glm-5.3-flash"))))))
  (testing "the cap reaches the wire as max_price, not max-price"
    ;; A hyphen is not a silent overcharge — OpenRouter answers an unknown
    ;; provider key with HTTP 400 `Unrecognized key: "max-price"` (measured
    ;; 2026-09-08). It is loud, but it takes both lanes down at once, and no
    ;; equality assertion above can see it: the map compares equal either way.
    ;; Only the encoded name can.
    (doseq [resolve [card-models/resolve-model ocr-models/resolve-model]]
      (let [encoded (json/generate-string
                      (openrouter/model-fields (resolve "glm-5.3-flash")))]
        (is (str/includes? encoded "\"max_price\"") encoded)
        (is (not (str/includes? encoded "max-price")) encoded)))))

(deftest api-error-carries-the-throttling-facts
  (testing "a 429 reports when a retry may work, not prose alone"
    (let [data (ex-data (openrouter/api-error
                          {:status 429
                           :headers {"Retry-After" "30"
                                     "x-ratelimit-remaining" "0"
                                     "X-RateLimit-Reset" "1788856800"}
                           :body "{\"error\":{\"message\":\"Provider returned error\"}}"}))]
      (is (= 429 (:status data)))
      (is (= 30 (:retry-after-s data)))
      (is (= "0" (get-in data [:rate-limit :remaining])))
      (is (= "1788856800" (get-in data [:rate-limit :reset])))))
  (testing "an HTTP-date Retry-After keeps its raw value and reports no seconds"
    (let [data (ex-data (openrouter/api-error
                          {:status 429
                           :headers {"retry-after" "Wed, 08 Sep 2026 08:41:00 GMT"}
                           :body ""}))]
      (is (nil? (:retry-after-s data)))
      (is (= "Wed, 08 Sep 2026 08:41:00 GMT" (get-in data [:rate-limit :retry-after])))))
  (testing "a response with no throttling headers carries no :rate-limit key"
    (let [data (ex-data (openrouter/api-error {:status 401 :headers {} :body ""}))]
      (is (= 401 (:status data)))
      (is (not (contains? data :rate-limit)))
      (is (not (contains? data :retry-after-s))))))

(deftest the-assistant-offers-only-models-that-read-images
  ;; ADR 0008, spec plans/assistant-enable-attaching-images.md D5 and D6.
  (testing "the seven models that list image input on OpenRouter (2026-12-04)"
    (is (= #{"gpt-6.2-sol" "gpt-6-luna" "gemini-3.8-flash" "gemini-3.5-flash-lite"
             "claude-sonnet-5" "deepseek-v4.1-flash" "glm-5.3-flash"}
           card-models/image-input-model-ids)))
  (testing "a retired id resolves to its successor before the check"
    (is (card-models/image-input? "gpt-6.1-sol"))
    (is (not (card-models/image-input? "no-such-model")))
    (is (not (card-models/image-input? nil))))
  (with-redefs [config/credits-enabled? (constantly false)
                db/get-setting (constantly nil)
                db/get-settings (constantly {})]
    (testing "every id the assistant offers reads images"
      (is (seq (settings/assistant-model-ids)))
      (is (every? card-models/image-input? (settings/assistant-model-ids))))
    (testing "a text-only model that joins the registry stays out of the assistant"
      (with-redefs [card-models/image-input-model-ids
                    (disj card-models/image-input-model-ids "claude-sonnet-5")]
        (is (some #{"claude-sonnet-5"} (settings/card-model-ids)))
        (is (not (some #{"claude-sonnet-5"} (settings/assistant-model-ids))))))))

(deftest a-saved-assistant-model-that-cannot-read-images-falls-to-the-default
  (with-redefs [config/credits-enabled? (constantly false)
                card-models/image-input-model-ids
                (disj card-models/image-input-model-ids "claude-sonnet-5")
                db/get-settings (constantly {settings/ASSISTANT_MODEL "claude-sonnet-5"})
                db/get-setting (fn [_ k] (get {settings/ASSISTANT_MODEL "claude-sonnet-5"} k))]
    (is (= settings/assistant-default-model-id (settings/get-assistant-model 1)))))
