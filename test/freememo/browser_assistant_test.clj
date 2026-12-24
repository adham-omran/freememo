(ns freememo.browser-assistant-test
  "The Assistant of the app at `/app/`, through the routes: one run for each job id,
   the partial text of a run, Stop, a server that restarts, and the chat that a
   document had open last. The provider is a stand-in. Needs PostgreSQL with the
   server schema; the tests skip when it is down."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.api :as api]
            [freememo.assistant :as assistant]
            [freememo.browser-jobs :as jobs]
            [freememo.config :as config]
            [freememo.db :as db]
            [freememo.model-context :as model-context]
            [freememo.openrouter :as openrouter]
            [freememo.settings :as settings]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import (java.io ByteArrayInputStream)
           (java.util.concurrent CountDownLatch TimeUnit)))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})
(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))
(defn- rows [sql & params] (jdbc/execute! db/ds (into [sql] params) opts))

(defn- db-up? []
  (try (one "SELECT 1 FROM browser_jobs LIMIT 1") true (catch Exception _ false)))

(defn- user! []
  (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "ask-" (System/nanoTime)))))

(defn- topic! [user-id text & [parent]]
  (:id (one "INSERT INTO topics (user_id, parent_id, title, kind, content, content_text) VALUES (?, ?, 'A text', 'basic', ?, ?) RETURNING id"
         user-id parent (str "<p>" text "</p>") text)))

(defn- call
  "The answer of the app's routes to one request of `user-id`, with its JSON body read."
  [user-id method uri & {:keys [query body]}]
  (let [response (api/api-routes
                   {:request-method method :uri uri :query-string query
                    :session (when user-id {:user-id user-id})
                    :headers {"content-type" "application/json"}
                    :body (some-> body json/generate-string (.getBytes "UTF-8") ByteArrayInputStream.)})]
    (assoc response :json (json/parse-string (:body response) true))))

(defn- new-id [] (str (random-uuid)))

(defn- ask! [user-id id topic & [more]]
  (call user-id :post "/api/web/assistant/ask"
    :body (merge {:job id :topic topic :chat nil :text "What is a heap?" :mode "tutor" :webSearch false} more)))

(defn- state-of
  "What the run-state route says about one job: {:job :chat :rows}."
  [user-id id]
  (let [{:keys [jobs turns]} (:json (call user-id :get "/api/web/assistant/runs" :query (str "ids=" id)))]
    (assoc (first turns) :job (first jobs))))

(defn- chat-of [user-id topic]
  (:json (call user-id :get "/api/web/assistant/chat" :query (str "topic=" topic))))

(defn- until
  "The first value of `read` that `good?` takes, or the last one after 5 s."
  [good? read]
  (loop [n 0]
    (let [value (read)]
      (if (or (good? value) (= n 200)) value (do (Thread/sleep 25) (recur (inc n)))))))

(defn- ended [user-id id]
  (until #(not= "running" (:state (:job %))) #(state-of user-id id)))

(defn- provider
  "A provider that sends `parts` one by one. Before each part after the first it waits for one `:go!`.
   `:asked` has the requests."
  [& parts]
  (let [asked (atom [])
        gates (mapv (fn [_] (CountDownLatch. 1)) (rest parts))
        !next (atom 0)]
    {:asked asked
     :go! #(when-let [gate (get gates (dec (swap! !next inc)))] (.countDown ^CountDownLatch gate))
     :stream (fn [_key body _ctx on-delta on-metadata]
               (swap! asked conj body)
               (doseq [[i part] (map-indexed vector parts)]
                 (when (pos? i) (.await ^CountDownLatch (gates (dec i)) 5 TimeUnit/SECONDS))
                 (if (instance? Throwable part) (throw part) (on-delta part)))
               (on-metadata {:cost-usd 0.001 :provider-name "Stand-in"})
               {:text (str/join parts) :metadata {:cost-usd 0.001 :provider-name "Stand-in"}})}))

(defn- with-provider [{:keys [stream]} work]
  (with-redefs [settings/get-openrouter-api-key (constantly "no-key")
                settings/get-learning-goal (constantly nil)
                config/credits-enabled? (constantly false)
                model-context/context-length (constantly nil)
                openrouter/chat-completion-stream! stream]
    (work)
    (until zero? #(:n (one "SELECT count(*) AS n FROM browser_jobs WHERE state = 'running' AND kind = 'assistant'")))))

(defn- answer-of [state] (last (:rows state)))
(defn- html-has? [state text] (str/includes? (or (:html (answer-of state)) "") text))

;; ── One run for each id ────────────────────────────────────────────

(deftest a-turn-runs-one-time-and-its-answer-grows
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") id (new-id)
          {:keys [asked go!] :as stand-in} (provider "A heap is " "a **tree**.")]
      (with-provider stand-in
        #(let [together (doall (repeatedly 6 (fn [] (future (ask! user id topic)))))]
           (is (= #{[200 "running"]}
                 (into #{} (map (fn [answer] [(:status @answer) (:state (first (:jobs (:json @answer))))])) together)))
           (let [partial (until (fn [state] (html-has? state "A heap is")) (fn [] (state-of user id)))]
             (is (= "running" (:state (:job partial))))
             (is (= {:id (:id (:chat partial)) :title "What is a heap?" :mode "tutor" :webSearch false} (:chat partial)))
             (is (= [["user" "What is a heap?"] ["assistant" nil]] (map (juxt :role :text) (:rows partial))))
             (is (= "streaming" (:status (answer-of partial))))
             (is (not (html-has? partial "tree"))))
           (go!)
           (let [whole (ended user id)]
             (is (= {:id id :state "done" :message nil :reason nil} (:job whole)))
             (is (= "completed" (:status (answer-of whole))))
             (is (html-has? whole "a <strong>tree</strong>.")))
           (testing "also after its end"
             (is (= "done" (:state (first (:jobs (:json (ask! user id topic))))))))
           (is (= 1 (count @asked)))))
      (is (= [id] (map :client_id (rows "SELECT m.client_id FROM assistant_messages m JOIN assistant_chats c ON c.id = m.chat_id
                                          WHERE c.user_id = ? AND m.role = 'user'" user)))
        "the job id is the client id of the message"))))

(deftest the-server-builds-the-request-from-the-topic
  (when (db-up?)
    (let [user (user!) root (topic! user "The document") page (topic! user "Only this page has marmots." root)
          {:keys [asked] :as stand-in} (provider "Yes.")]
      (with-provider stand-in
        #(let [id (new-id)]
           (ask! user id page)
           (let [{:keys [chat]} (ended user id) again (new-id)]
             (is (= [root] (map :root_topic_id (rows "SELECT root_topic_id FROM assistant_chats WHERE id = ?" (:id chat))))
               "a chat belongs to the document")
             (ask! user again page {:chat (:id chat) :text "And now?" :mode "general" :webSearch true})
             (is (= {:id (:id chat) :title "What is a heap?" :mode "general" :webSearch true} (:chat (ended user again)))))))
      (let [[first-body second-body] (map json/generate-string @asked)]
        (is (str/includes? first-body "Only this page has marmots."))
        (is (str/includes? second-body "What is a heap?") "the second request has the first turn")
        (is (str/includes? second-body "web_search"))
        (is (not (str/includes? first-body "web_search")))))))

(deftest the-request-names-a-job-a-topic-and-a-text
  (let [id (new-id)]
    (is (= 401 (:status (ask! nil id 1))))
    (is (= 401 (:status (call nil :get "/api/web/assistant/runs" :query (str "ids=" id)))))
    (is (= 401 (:status (call nil :get "/api/web/assistant/chat" :query "topic=1"))))
    (is (= 400 (:status (ask! 1 "7" 1))))
    (is (= 400 (:status (ask! 1 id "1"))))
    (is (= 400 (:status (ask! 1 id 1 {:chat "1"}))))
    (is (= 400 (:status (ask! 1 id 1 {:text nil}))))
    (is (= 400 (:status (ask! 1 id 1 {:mode "pirate"}))))
    (is (= 400 (:status (ask! 1 id 1 {:webSearch nil}))))
    (is (= 400 (:status (call 1 :get "/api/web/assistant/runs" :query "ids=1"))))
    (is (= 400 (:status (call 1 :get "/api/web/assistant/chat" :query "topic=x"))))))

(deftest a-turn-that-cannot-start-says-why
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") other (topic! user "Another document")
          {:keys [asked] :as stand-in} (provider "Yes.")
          outcome (fn [topic & [more]] (let [id (new-id)] (ask! user id topic more) ((juxt :state :message :reason) (:job (state-of user id)))))]
      (with-provider stand-in
        #(let [id (new-id)
               _ (ask! user id topic)
               chat (:id (:chat (ended user id)))
               gone ["failed" "This topic is not on the server any more." nil]]
           (is (= [gone gone] (map outcome [(topic! (user!) "Of another account") Integer/MAX_VALUE])))
           (is (= ["failed" "This chat is not on the server any more." nil] (outcome other {:chat chat})))
           (is (= ["failed" "Message is empty." nil] (outcome topic {:text " "})))
           (is (= ["failed" "/compact is not yet available in this app." nil] (outcome topic {:chat chat :text "/compact"})))
           (is (= ["failed" "/fork is not yet available in this app." nil] (outcome topic {:chat chat :text "/fork Why?"})))))
      (is (= 1 (count @asked)) "the provider gets only the turn that started")
      (is (= 1 (:n (one "SELECT count(*) AS n FROM assistant_chats WHERE user_id = ?" user))) "a turn that did not start leaves no chat"))))

(deftest a-chat-has-one-turn-at-a-time
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") id (new-id) second-id (new-id)
          {:keys [go! asked] :as stand-in} (provider "One " "two.")]
      (with-provider stand-in
        #(do (ask! user id topic)
             (let [chat (:id (:chat (state-of user id)))]
               (ask! user second-id topic {:chat chat :mode "general"})
               (is (= ["failed" "This chat already has an active operation."] ((juxt :state :message) (:job (state-of user second-id)))))
               (is (= "tutor" (:mode (:chat (state-of user id)))) "a turn that did not start changes nothing"))
             (go!)
             (is (= "done" (:state (:job (ended user id)))))))
      (is (= 1 (count @asked))))))

;; ── The end of a run ───────────────────────────────────────────────

(deftest a-provider-that-fails-ends-the-turn-with-its-error
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") id (new-id)]
      (with-provider (provider (ex-info "The model is down." {}))
        #(do (ask! user id topic)
             (let [state (ended user id)]
               (is (= {:id id :state "failed" :message "The model is down." :reason nil} (:job state)))
               (is (= ["failed" "The model is down."] ((juxt :status :error) (answer-of state))))))))))

(deftest a-request-that-was-too-long-stays-the-same-turn
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") id (new-id) go (CountDownLatch. 1) requests (atom 0)
          stand-in {:stream (fn [_key _body _ctx on-delta _on-metadata]
                              (case (long (swap! requests inc))
                                1 (throw (ex-info "This endpoint's maximum context length is 10 tokens." {:status 400}))
                                2 {:text "A summary of the chat." :metadata {}}
                                (do (on-delta "A shorter ")
                                    (.await go 5 TimeUnit/SECONDS)
                                    (on-delta "request.")
                                    {:text "A shorter request." :metadata {}})))}]
      (with-provider stand-in
        #(do (ask! user id topic)
             (let [state (until (fn [state] (html-has? state "A shorter")) (fn [] (state-of user id)))]
               (is (= "running" (:state (:job state))) "the first run failed, and the second one answers"))
             (jobs/beat!)
             (.countDown go)
             (let [state (ended user id)]
               (is (= "done" (:state (:job state))))
               (is (html-has? state "A shorter request.")))))
      (is (= 3 @requests)))))

(deftest an-account-with-no-credits-gets-a-reason
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") id (new-id) {:keys [asked] :as stand-in} (provider "Yes.")]
      (with-provider stand-in
        #(with-redefs [config/credits-enabled? (constantly true) config/fx-iqd-per-usd (constantly 1500)]
           (ask! user id topic)
           (is (= ["failed" "insufficient-credits"] ((juxt :state :reason) (:job (state-of user id)))))))
      (is (= [] @asked)))))

(deftest a-turn-ends-with-no-browser-that-asks
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") id (new-id)
          state #(:state (one "SELECT state FROM browser_jobs WHERE id = ?::uuid" id))]
      (with-provider (provider "Yes.")
        #(do (ask! user id topic)
             (until #{"completed"} (fn [] (:status (one "SELECT r.status FROM assistant_runs r JOIN assistant_chats c ON c.id = r.chat_id WHERE c.user_id = ?" user))))
             (jobs/beat!)
             (is (= "done" (state)))
             (is (nil? (get @@#'jobs/!live [user id])) "the heartbeat of the job ended too"))))))

;; ── Stop ───────────────────────────────────────────────────────────

(defn- stop! [user-id id]
  (-> (call user-id :post "/api/web/jobs/cancel" :body {:job id}) :json :jobs first))

(deftest stop-keeps-the-partial-text
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") id (new-id)
          {:keys [go!] :as stand-in} (provider "A heap is " "a tree.")]
      (with-provider stand-in
        #(do (ask! user id topic)
             (until (fn [state] (html-has? state "A heap is")) (fn [] (state-of user id)))
             (is (= {:id id :state "cancelled" :message nil :reason nil} (stop! user id)))
             (go!)
             (let [state (state-of user id)]
               (is (= "stopped" (:status (answer-of state))))
               (is (html-has? state "A heap is"))
               (is (not (html-has? state "tree")) "the late text of the provider changes nothing"))
             (testing "the chat takes the next turn"
               (let [again (new-id)]
                 (ask! user again topic {:chat (:id (:chat (state-of user id)))})
                 (is (= "done" (:state (:job (ended user again))))))))))))

(deftest stop-after-the-end-changes-nothing
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") id (new-id)]
      (with-provider (provider "Yes.")
        #(do (ask! user id topic)
             (until #{"completed"} (fn [] (:status (one "SELECT r.status FROM assistant_runs r JOIN assistant_chats c ON c.id = r.chat_id WHERE c.user_id = ?" user))))
             (is (= "done" (:state (stop! user id)))))))))

(deftest the-electric-app-can-stop-it-too
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") id (new-id)
          {:keys [go!] :as stand-in} (provider "A heap is " "a tree.")]
      (with-provider stand-in
        #(do (ask! user id topic)
             (assistant/stop-active-run! user (:id (:chat (state-of user id))))
             (is (= "cancelled" (:state (:job (state-of user id)))))
             (go!))))))

;; ── A server that restarts ─────────────────────────────────────────

(deftest a-turn-with-no-process-is-stopped-and-its-run-ends
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") id (new-id)
          {:keys [go!] :as stand-in} (provider "A heap is " "a tree.")]
      (with-provider stand-in
        #(do (ask! user id topic)
             (until (fn [state] (html-has? state "A heap is")) (fn [] (state-of user id)))
             (swap! @#'jobs/!live dissoc [user id])
             (one "UPDATE browser_jobs SET alive_at = now() - interval '1 minute' WHERE id = ?::uuid RETURNING id" id)
             (let [state (state-of user id)]
               (is (= "stopped" (:state (:job state))))
               (is (= "failed" (:status (answer-of state))) "no run stays active, so the chat takes the next turn")
               (is (html-has? state "A heap is")))
             (go!))))))

(deftest a-run-that-the-restart-failed-is-a-stopped-turn
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") id (new-id)
          {:keys [go!] :as stand-in} (provider "A heap is " "a tree.")]
      (with-provider stand-in
        #(do (ask! user id topic)
             (swap! @#'jobs/!live dissoc [user id])
             (db/fail-assistant-run! (:run_uuid (one "SELECT r.run_uuid FROM assistant_runs r JOIN assistant_chats c ON c.id = r.chat_id WHERE c.user_id = ?" user))
               db/interrupted-by-restart)
             (is (= "stopped" (:state (:job (state-of user id)))) "the browser hears it before the heartbeat is old")
             (go!))))))

;; ── The open chat of a document ────────────────────────────────────

(deftest a-document-has-the-chat-that-it-had-open-last
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps") page (topic! user "A page" topic) id (new-id)]
      (is (= {:chat nil :rows [] :more false :before nil :running false} (chat-of user topic)))
      (with-provider (provider "Read [evidence:E1] and \\(x < y\\).")
        #(do (ask! user id topic)
             (ended user id)))
      (let [{:keys [chat rows running more]} (chat-of user topic)
            [question answer] rows]
        (is (= ["What is a heap?" "tutor" false false false] [(:title chat) (:mode chat) (:webSearch chat) running more]))
        (is (= {:role "user" :inherited false :text "What is a heap?" :job id :images []} (dissoc question :id)))
        (is (str/includes? (:html answer) "title=\"evidence:E1\""))
        (is (str/includes? (:html answer) "\\(x &lt; y\\)"))
        (is (= ["E1"] (map :key (:sources answer))))
        (is (every? string? ((juxt :label :title) (first (:sources answer)))))
        (is (= chat (:chat (chat-of user page))) "each page of the document has the same chat"))
      (is (= {:chat nil :rows [] :more false :before nil :running false} (chat-of (user!) topic)) "not for another account"))))

(deftest a-run-of-the-electric-app-shows-as-running
  (when (db-up?)
    (let [user (user!) topic (topic! user "Heaps")
          {:keys [go!] :as stand-in} (provider "A heap is " "a tree.")]
      (with-provider stand-in
        #(do (assistant/submit-chat-input! user topic nil nil "tutor" false "What is a heap?" [] "electric-1")
             (is (true? (:running (chat-of user topic))))
             (go!)
             (is (false? (:running (until (complement :running) (fn [] (chat-of user topic)))))))))))
