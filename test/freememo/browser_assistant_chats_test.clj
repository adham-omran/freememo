(ns freememo.browser-assistant-chats-test
  "The chats of a document in the app at `/app/`, through the routes: the list and its search,
   the older pages of a chat, a rename, a pin and a delete, Retry, the `@` references and the
   cards from a reply. The provider is a stand-in. Needs PostgreSQL with the server schema;
   the tests skip when it is down."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.api :as api]
            [freememo.cards :as cards]
            [freememo.config :as config]
            [freememo.content-toolbar-helpers :as helpers]
            [freememo.db :as db]
            [freememo.model-context :as model-context]
            [freememo.openrouter :as openrouter]
            [freememo.settings :as settings]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import (java.io ByteArrayInputStream)))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})
(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))
(defn- rows [sql & params] (jdbc/execute! db/ds (into [sql] params) opts))

(defn- db-up? []
  (try (one "SELECT 1 FROM browser_jobs LIMIT 1") true (catch Exception _ false)))

(defn- user! []
  (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "chats-" (System/nanoTime)))))

(defn- topic! [user-id title text & [parent]]
  (:id (one "INSERT INTO topics (user_id, parent_id, title, kind, content, content_text) VALUES (?, ?, ?, 'basic', ?, ?) RETURNING id"
         user-id parent title (str "<p>" text "</p>") text)))

(defn- chat! [user-id topic title]
  (db/create-assistant-chat! user-id topic title "tutor"))

(defn- messages!
  "Add the messages of [role content] to a chat. Post: their ids."
  [chat messages]
  (mapv (fn [[role content]]
          (:id (one "INSERT INTO assistant_messages (chat_id, role, content) VALUES (?, ?, ?) RETURNING id" chat role content)))
    messages))

(defn- fork!
  "Make `child` a fork of `parent` at its message `at`, or at a new one."
  [parent child & [at]]
  (one "UPDATE assistant_chats SET parent_chat_id = ?, fork_message_id = ? WHERE id = ? RETURNING id"
    parent (or at (first (messages! parent [["user" "Why?"]]))) child))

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

(defn- list-of [user-id topic & [more]]
  (:json (call user-id :get "/api/web/assistant/chats" :query (str "topic=" topic more))))

(defn- change! [user-id chat op & [more]]
  (:json (call user-id :post "/api/web/assistant/chats" :body (merge {:chat chat :op op} more))))

(defn- chat-of [user-id topic & [more]]
  (:json (call user-id :get "/api/web/assistant/chat" :query (str "topic=" topic more))))

(defn- ask! [user-id id topic & [more]]
  (call user-id :post "/api/web/assistant/ask"
    :body (merge {:job id :topic topic :chat nil :text "What is a heap?" :mode "tutor" :webSearch false} more)))

(defn- retry! [user-id id topic chat answer]
  (call user-id :post "/api/web/assistant/retry" :body {:job id :topic topic :chat chat :answer answer}))

(defn- generate! [user-id id topic & [more]]
  (call user-id :post "/api/web/jobs/generate-cards" :body (merge {:job id :topic topic :kind "basic" :count 2} more)))

(defn- until
  "The first value of `read` that `good?` takes, or the last one after 5 s."
  [good? read]
  (loop [n 0]
    (let [value (read)]
      (if (or (good? value) (= n 200)) value (do (Thread/sleep 25) (recur (inc n)))))))

(defn- turn-of [user-id id]
  (let [{:keys [jobs turns]} (:json (call user-id :get "/api/web/assistant/runs" :query (str "ids=" id)))]
    (assoc (first turns) :job (first jobs))))

(defn- ended [user-id id]
  (until #(not= "running" (:state (:job %))) #(turn-of user-id id)))

(defn- job-of [user-id id]
  (until #(not= "running" (:state %)) #(first (:jobs (:json (call user-id :get "/api/web/jobs" :query (str "ids=" id)))))))

(defn- with-answers
  "Run `work` while a stand-in answers each request with the next of `answers`: a text, or an exception
   to throw. Post: the requests."
  [answers work]
  (let [asked (atom [])]
    (with-redefs [settings/get-openrouter-api-key (constantly "no-key")
                  settings/get-learning-goal (constantly nil)
                  config/credits-enabled? (constantly false)
                  model-context/context-length (constantly nil)
                  openrouter/chat-completion-stream!
                  (fn [_key body _ctx on-delta _on-metadata]
                    (let [answer (nth answers (dec (count (swap! asked conj (json/generate-string body)))))]
                      (if (instance? Throwable answer)
                        (throw answer)
                        (do (on-delta answer) {:text answer :metadata {}}))))]
      (work)
      (until zero? #(:n (one "SELECT count(*) AS n FROM browser_jobs WHERE state = 'running' AND kind = 'assistant'"))))
    @asked))

;; ── The list ───────────────────────────────────────────────────────

(deftest a-document-lists-its-chats
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps") page (topic! user "A page" "Heaps" topic) other (topic! user "Other" "Text")
          first-chat (chat! user topic "What is a heap?") second-chat (chat! user topic "Why 100% full?")]
      (chat! user other "Of another document")
      (one "UPDATE assistant_chats SET pinned_at = now() WHERE id = ? RETURNING id" first-chat)
      (fork! first-chat second-chat)
      (let [{:keys [chats more]} (list-of user topic)]
        (is (= [[first-chat "What is a heap?" true nil] [second-chat "Why 100% full?" false first-chat]]
              (map (juxt :id :title :pinned :parent) chats)) "the pinned ones come first")
        (is (every? integer? (map :activity chats)))
        (is (false? more)))
      (is (= 2 (count (:chats (list-of user page)))) "each page of the document has the same chats")
      (is (= {:chats [] :more false} (list-of (user!) topic)) "not for another account"))))

(deftest the-server-searches-the-titles
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps")
          found (fn [search] (map :title (:chats (list-of user topic (str "&search=" (java.net.URLEncoder/encode ^String search "UTF-8"))))))]
      (doseq [title ["What is a heap?" "Why 100% full?" "A leaf"]] (chat! user topic title))
      (is (= ["What is a heap?"] (found "HEAP")) "upper case is not different")
      (is (= ["Why 100% full?"] (found "100% f")) "a % is a character")
      (is (= [] (found "nothing"))))))

(deftest the-list-has-pages
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps")]
      (dotimes [n 53] (chat! user topic (str "Chat " n)))
      (let [{newest :chats :as page} (list-of user topic)
            {older :chats :as rest-of-it} (list-of user topic "&offset=50")]
        (is (= [50 true 3 false] [(count newest) (:more page) (count older) (:more rest-of-it)]))
        (is (= 53 (count (set (map :id (concat newest older))))))))))

;; ── One chat ───────────────────────────────────────────────────────

(deftest a-chat-has-older-pages
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps") chat (chat! user topic "Long")
          ids (map str (messages! chat (map (fn [n] ["user" (str "Question " n)]) (range 120))))
          pages (loop [pages [] before nil]
                  (let [page (chat-of user topic (str "&chat=" chat (when before (str "&before=" before))))]
                    (if (and (:more page) (< (count pages) 5))
                      (recur (conj pages page) (:before page))
                      (conj pages page))))]
      (is (= [50 50 20] (map (comp count :rows) pages)))
      (is (= [true true false] (map :more pages)))
      (is (= ids (map :id (mapcat :rows (reverse pages))))))))

(deftest a-browser-names-the-chat-that-it-shows
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps") other (topic! user "Other" "Text")
          old (chat! user topic "Old") opened (chat! user topic "Opened")
          title #(:title (:chat (chat-of user topic %)))]
      (change! user opened "open")
      (is (= "Opened" (title nil)))
      (is (= "Old" (title (str "&chat=" old))) "not the chat that was open last")
      (is (= {:chat nil :rows [] :more false :before nil :running false}
            (chat-of user other (str "&chat=" old))
            (chat-of (user!) topic (str "&chat=" old))) "a chat belongs to its document and to its account")
      (change! user old "delete")
      (is (nil? (title (str "&chat=" old)))))))

(deftest a-fork-shows-what-it-inherited
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps") parent (chat! user topic "Parent") child (chat! user topic "Child")
          [_ answer] (messages! parent [["user" "Why?"] ["assistant" "So."]])]
      (messages! child [["user" "And?"]])
      (fork! parent child answer)
      (is (= [["user" true] ["assistant" true] ["event" false] ["user" false]]
            (map (juxt :role :inherited) (:rows (chat-of user topic (str "&chat=" child)))))))))

;; ── A change of a chat ─────────────────────────────────────────────

(deftest a-chat-takes-a-title-and-a-pin
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps") chat (chat! user topic "What is a heap?")]
      (is (= ["Heaps" false] ((juxt :title :pinned) (:chat (change! user chat "rename" {:title "  Heaps "})))))
      (is (= 200 (count (:title (:chat (change! user chat "rename" {:title (apply str (repeat 300 "x"))}))))))
      (is (= 200 (count (:title (:chat (change! user chat "rename" {:title "  "}))))) "a blank title changes nothing")
      (is (true? (:pinned (:chat (change! user chat "pin" {:pinned true})))))
      (is (false? (:pinned (:chat (change! user chat "pin" {:pinned false})))))
      (is (= chat (:id (first (:chats (list-of user topic)))))))))

(deftest a-delete-takes-the-forks-too
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps") chat (chat! user topic "Parent") fork (chat! user topic "Fork") other (chat! user topic "Other")]
      (fork! chat fork)
      (is (= {:chat nil :error nil} (change! user chat "delete")))
      (is (= [other] (map :id (:chats (list-of user topic)))))
      (is (= {:chat nil :error "This chat is not on the server any more."} (change! user chat "pin" {:pinned true})))
      (is (= {:chat nil :error "This chat is not on the server any more."} (change! (user!) other "delete")) "not for another account")
      (is (= [other] (map :id (:chats (list-of user topic))))))))

(deftest a-request-about-chats-has-a-shape
  (let [status (comp :status call)
        change #(status 1 :post "/api/web/assistant/chats" :body %)]
    (is (= 401 (status nil :get "/api/web/assistant/chats" :query "topic=1")))
    (is (= 401 (status nil :post "/api/web/assistant/chats" :body {:chat 1 :op "open"})))
    (is (= 401 (status nil :post "/api/web/assistant/retry" :body {:job (new-id) :topic 1 :chat 1 :answer 1})))
    (is (= [400 400 400] (map #(status 1 :get "/api/web/assistant/chats" :query %) ["topic=x" "topic=1&offset=x" "topic=1&offset=-1"])))
    (is (= [400 400 400] (map #(status 1 :get "/api/web/assistant/chat" :query %) ["topic=1&chat=x" "topic=1&chat=1&before=1,2" "topic=1&before=1,2,3,4"])))
    (is (= [400 400 400 400] (map change [{:chat "1" :op "open"} {:chat 1 :op "exclude"} {:chat 1 :op "rename"} {:chat 1 :op "pin" :pinned "yes"}])))
    (is (= [400 400] (map #(:status (retry! 1 (new-id) 1 (first %) (second %))) [[nil 1] [1 "1"]])))
    (is (= [400 400] (map #(:status (ask! 1 (new-id) 1 {:references %})) ["1" ["1"]])))
    (is (= 400 (:status (generate! 1 (new-id) 1 {:reply "1"}))))))

;; ── Retry ──────────────────────────────────────────────────────────

(deftest retry-sends-the-turn-again
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Only this text has marmots.") id (new-id) again (new-id)
          asked (with-answers [(ex-info "The model is down." {}) "A tree."]
                  #(do (ask! user id topic)
                       (let [{:keys [chat rows job]} (ended user id)]
                         (is (= "failed" (:state job)))
                         (let [answers (doall (repeatedly 3 (fn [] (future (retry! user again topic (:id chat) (parse-long (:id (last rows))))))))]
                           (run! deref answers))
                         (let [turn (ended user again)]
                           (is (= ["done" (:id chat)] [(:state (:job turn)) (:id (:chat turn))]))
                           (is (= [["What is a heap?" again]] (map (juxt :text :job) (butlast (:rows turn)))))
                           (is (str/includes? (:html (last (:rows turn))) "A tree."))))
                       (is (= [["user" nil] ["assistant" "failed"] ["user" nil] ["assistant" "completed"]]
                             (map (juxt :role :status) (:rows (chat-of user topic)))) "the failed turn stays")))]
      (is (= 2 (count asked)) "a request that comes three times starts one run")
      (is (apply = (map json/parse-string asked)) "the provider gets the same request")
      (is (str/includes? (second asked) "marmots")))))

(deftest only-a-failed-answer-of-this-chat-has-a-retry
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps") other (topic! user "Other" "Text") id (new-id)]
      (with-answers ["A tree."]
        #(let [_ (ask! user id topic)
               {:keys [chat rows]} (ended user id)
               answer (parse-long (:id (last rows)))
               outcome (fn [user topic chat answer] (let [id (new-id)] (retry! user id topic chat answer) ((juxt :state :message) (:job (turn-of user id)))))]
           (is (= ["failed" "Only failed answers can be retried."] (outcome user topic (:id chat) answer)))
           (is (= ["failed" "This answer is not on the server any more."]
                 (outcome user topic (chat! user topic "Another") answer)
                 (outcome user topic (:id chat) Integer/MAX_VALUE)))
           (is (= ["failed" "This chat is not on the server any more."] (outcome user other (:id chat) answer)))
           (is (= ["failed" "This topic is not on the server any more."] (outcome (user!) topic (:id chat) answer))))))))

;; ── The references ─────────────────────────────────────────────────

(deftest the-server-reads-each-reference-by-its-id
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps") marmots (topic! user "Marmots" "A marmot sleeps in winter.")
          foreign (topic! (user!) "Foreign" "A secret of another account.") id (new-id) refused (new-id)
          asked (with-answers ["Yes."]
                  #(do (ask! user id topic {:text "Do @Marmots sleep?" :references [marmots]})
                       (is (= "done" (:state (:job (ended user id)))))
                       (ask! user refused topic {:references [marmots foreign]})
                       (is (= ["failed" "A document of this message is not on the server any more. Remove its reference and send the message again."]
                             ((juxt :state :message) (:job (turn-of user refused)))))))]
      (is (= 1 (count asked)))
      (is (str/includes? (first asked) "A marmot sleeps in winter.")))))

;; ── The cards from a reply ─────────────────────────────────────────

(defn- with-card-model
  "Run `work` while a stand-in makes the cards. Post: the options of its calls."
  [work]
  (let [called (atom [])]
    (with-redefs [settings/get-learning-goal (constantly nil)
                  helpers/resolve-gen-content (fn [& _] (throw (ex-info "The facts of the document take no part." {})))
                  cards/generate-basic-cards
                  (fn [opts]
                    (swap! called conj opts)
                    {:success true :cards (mapv (fn [n] {:q (str "Q" n) :a "A"}) (range (:card-count opts)))})]
      (work))
    @called))

(defn- cards-of [topic-id]
  (map :question (rows "SELECT question FROM flashcards WHERE topic_id = ? ORDER BY question" topic-id)))

(deftest a-reply-makes-cards
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps") page (topic! user "A page" "Leaves" topic) chat (chat! user topic "Chat") id (new-id)
          [question answer] (messages! chat [["user" "What?"] ["assistant" "A heap is a **tree** [evidence:E1]."]])
          called (with-card-model
                   #(do (generate! user id page {:reply answer})
                        (is (= {:id id :state "done" :message "Added 2 cards." :reason nil} (job-of user id)))))]
      (is (= [["A heap is a **tree** ." nil 2]] (map (juxt :content :context :card-count) called)) "the reply alone is the text")
      (is (= ["Q0" "Q1"] (cards-of page)))
      (testing "but only an answer of this account that has ended"
        (let [message (fn [user topic reply] (let [id (new-id)] (generate! user id topic {:reply reply}) (:message (job-of user id))))
              stranger (user!)]
          (is (empty? (with-card-model
                        #(do (is (= "This reply is not on the server any more." (message user page question)))
                             (is (= "This reply is not on the server any more." (message stranger (topic! stranger "Own" "Text") answer)))
                             (is (= "This topic is not on the server any more." (message stranger page answer))))))))))))

(deftest a-socratic-reply-gives-its-feedback-and-not-its-question
  (when (db-up?)
    (let [user (user!) topic (topic! user "Trees" "Heaps") chat (chat! user topic "Chat") id (new-id) empty-id (new-id)
          [both question] (messages! chat [["assistant" "**Where you are**\nYou know heaps.\n\n**Consider next**\nWhat is a leaf?"]
                                           ["assistant" "**Where you are**\n\n**Consider next**\nWhat is a leaf?"]])
          called (with-card-model
                   #(do (generate! user id topic {:reply both})
                        (job-of user id)
                        (generate! user empty-id topic {:reply question})
                        (is (= ["failed" "No feedback to capture yet — the reply is only a question."]
                              ((juxt :state :message) (job-of user empty-id))))))]
      (is (= ["You know heaps."] (map :content called))))))

(deftest a-pdf-takes-the-cards-of-a-reply
  (when (db-up?)
    (let [user (user!) pdf (:id (one "INSERT INTO topics (user_id, title, kind) VALUES (?, 'A PDF', 'pdf') RETURNING id" user))
          chat (chat! user pdf "Chat") id (new-id) [answer] (messages! chat [["assistant" "A heap."]])]
      (with-card-model #(do (generate! user id pdf {:reply answer}) (is (= "done" (:state (job-of user id))))))
      (is (= ["Q0" "Q1"] (cards-of pdf))))))
