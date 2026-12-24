(ns freememo.browser-jobs-test
  "The jobs that a browser starts with an id of its own, through the routes: one
   run for each id, the state of a job and the credit balance, Cancel, and a server
   that restarts. The model call is a stand-in. Needs PostgreSQL with the server
   schema; the tests skip when it is down."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.api :as api]
            [freememo.browser-jobs :as jobs]
            [freememo.cards :as cards]
            [freememo.config :as config]
            [freememo.content-toolbar-helpers :as helpers]
            [freememo.db :as db]
            [freememo.generation-queue :as queue]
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
  (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "jobs-" (System/nanoTime)))))

(defn- topic! [user-id text]
  (:id (one "INSERT INTO topics (user_id, title, kind, content, content_text) VALUES (?, 'A text', 'basic', ?, ?) RETURNING id"
         user-id text text)))

(defn- cards-of [topic-id]
  (mapv :question (rows "SELECT question FROM flashcards WHERE topic_id = ? ORDER BY question" topic-id)))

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

(defn- generate! [user-id id topic-id & [more]]
  (call user-id :post "/api/web/jobs/generate-cards"
    :body (merge {:job id :topic topic-id :kind "basic" :count 1} more)))

(defn- status [user-id & ids]
  (:json (call user-id :get "/api/web/jobs" :query (str "ids=" (str/join "," ids)))))

(defn- job [user-id id] (first (:jobs (status user-id id))))

(defn- ended
  "The job after its end. The answer is the last one that came, after 5 s at most."
  [user-id id]
  (loop [n 0]
    (let [found (job user-id id)]
      (if (and (= "running" (:state found)) (< n 200))
        (do (Thread/sleep 25) (recur (inc n)))
        found))))

(defn- idle!
  "Wait until the card generation has no work."
  []
  (loop [n 0]
    (when (and (pos? (:items (queue/snapshot helpers/card-gen-queue))) (< n 200))
      (Thread/sleep 25)
      (recur (inc n)))))

(defn- with-model
  "Run `work` while `model` answers for the model call. It gets the options of the call."
  [model work]
  (with-redefs [settings/get-learning-goal (constantly nil)
                helpers/resolve-gen-content (fn [content & _] {:content content})
                cards/generate-basic-cards model]
    (try (work) (finally (idle!)))))

(defn- cards-for [opts]
  {:success true
   :cards (mapv (fn [n] {:q (str (:content opts) " " n) :a "A"}) (range 1 (inc (:card-count opts))))})

(defn- model-that-waits
  "A model that answers after `:go!`. `:called` opens at its first call, and `:calls` counts them."
  []
  (let [called (CountDownLatch. 1) go (CountDownLatch. 1) calls (atom 0)]
    {:called called :calls calls :go! #(.countDown go)
     :model (fn [opts]
              (swap! calls inc)
              (.countDown called)
              (.await go 5 TimeUnit/SECONDS)
              (cards-for opts))}))

(defn- await! [latch] (is (.await ^CountDownLatch latch 5 TimeUnit/SECONDS)))

;; ── One run for each id ────────────────────────────────────────────

(deftest a-job-generates-the-cards-of-a-topic
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") id (new-id)]
      (with-model cards-for
        #(let [started (generate! user id topic {:count 3})]
           (is (= 200 (:status started)))
           (is (= [id] (map :id (:jobs (:json started)))))
           (is (= {:id id :state "done" :message "Added 3 cards." :reason nil} (ended user id)))
           (is (= ["Cells 1" "Cells 2" "Cells 3"] (cards-of topic))))))))

(deftest a-second-request-with-the-same-id-runs-nothing
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") id (new-id)
          {:keys [model called calls go!]} (model-that-waits)]
      (with-model model
        #(let [together (doall (repeatedly 8 (fn [] (future (generate! user id topic)))))]
           (is (= #{[200 "running"]}
                  (into #{} (map (fn [answer] [(:status @answer) (:state (first (:jobs (:json @answer))))])) together)))
           (await! called)
           (go!)
           (is (= "done" (:state (ended user id))))
           (testing "also after its end, and with another topic"
             (is (= "Added 1 card." (:message (first (:jobs (:json (generate! user id topic)))))))
             (generate! user id (topic! user "Other"))
             (idle!))
           (is (= 1 @calls))
           (is (= ["Cells 1"] (cards-of topic))))))))

(deftest an-id-belongs-to-one-account
  (when (db-up?)
    (let [ada (user!) bob (user!) id (new-id)
          of-ada (topic! ada "Ada") of-bob (topic! bob "Bob")]
      (with-model cards-for
        #(do (generate! ada id of-ada)
             (ended ada id)
             (is (= [] (:jobs (status bob id))) "the job of another account is not there")
             (generate! bob id of-bob)
             (ended bob id)
             (is (= [["Ada 1"] ["Bob 1"]] [(cards-of of-ada) (cards-of of-bob)])))))))

(deftest the-request-names-a-job-and-a-topic
  (let [id (new-id)]
    (is (= 401 (:status (generate! nil id 1))))
    (is (= 401 (:status (call nil :get "/api/web/jobs" :query (str "ids=" id)))))
    (is (= 401 (:status (call nil :post "/api/web/jobs/cancel" :body {:job id}))))
    (is (= 400 (:status (generate! 1 "7" 1))))
    (is (= 400 (:status (generate! 1 id "1"))))
    (is (= 400 (:status (generate! 1 id 1 {:count nil}))))
    (is (= 400 (:status (call 1 :get "/api/web/jobs" :query "ids=1"))))
    (is (= 400 (:status (call 1 :post "/api/web/jobs/cancel" :body {}))))))

(deftest a-job-that-cannot-start-says-why
  (when (db-up?)
    (let [user (user!)
          pdf (topic! user nil)
          deleted (topic! user "Deleted")
          entry (:id (one "INSERT INTO undo_log (user_id, action_type, entity_type, entity_refs, snapshot)
                             VALUES (?, 'delete-document', 'document', '[]', '{}') RETURNING id" user))
          outcome (fn [topic] (let [id (new-id)] (generate! user id topic) ((juxt :state :message :reason) (job user id))))]
      (one "UPDATE topics SET kind = 'pdf' WHERE id = ? RETURNING id" pdf)
      (one "UPDATE topics SET staged_delete_id = ? WHERE id = ? RETURNING id" entry deleted)
      (with-model (fn [_] (throw (ex-info "The model must not get a question" {})))
        #(do (is (= ["failed" "Extract text first to generate flashcards." nil] (outcome (topic! user " "))))
             (is (= ["failed" "Generate cards from a page of this PDF." nil] (outcome pdf)))
             (is (= (repeat 3 ["failed" "This topic is not on the server any more." nil])
                    (map outcome [deleted (topic! (user!) "Of another account") Integer/MAX_VALUE])))
             (with-redefs [helpers/enqueue-card-gen! (constantly {:ok false :error "Your generation queue is full." :error-type :queue-full})]
               (is (= ["failed" "Your generation queue is full." nil] (outcome (topic! user "Text"))))))))))

(deftest the-browser-chooses-the-kind-and-the-number
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") asked (atom [])]
      (with-model cards-for
        #(with-redefs [cards/generate-cloze-cards (fn [opts] (swap! asked conj (:card-count opts))
                                                    {:success true :cards [{:c "The {{c1::cell}}"}]})]
           (doseq [n [4 99 0]]
             (let [id (new-id)]
               (generate! user id topic {:kind "cloze" :count n})
               (ended user id)
               (when (= 99 n) (is (= "No new cards: they were all duplicates." (:message (job user id)))))))
           (is (= [4 20 1] @asked) "the number has the limits of the Electric app")
           (is (nil? (db/get-setting user "card_count")) "the saved settings of the account stay"))))))

(deftest the-cards-can-be-from-a-passage-of-the-topic
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells and leaves") asked (atom [])
          pdf (topic! user nil)
          run (fn [of passage]
                (let [id (new-id)]
                  (generate! user id of {:passage passage})
                  (ended user id)))]
      (one "UPDATE topics SET kind = 'pdf' WHERE id = ? RETURNING id" pdf)
      (with-model (fn [opts] (swap! asked conj (:content opts)) (cards-for opts))
        #(do (is (= "done" (:state (run topic "<p id=\"x\">leaves<script>x</script></p>"))))
             (is (= "done" (:state (run topic nil))))
             (is (= "done" (:state (run topic ""))) "an empty passage is no passage")
             (testing "a PDF with no text of its own has only the passage"
               (is (= "done" (:state (run pdf "<p>From the file</p>")))))
             (is (= ["<p>leaves</p>" "Cells and leaves" "Cells and leaves" "<p>From the file</p>"] @asked)
               "the server cleans the passage, as it cleans an extract")
             (is (= 400 (:status (generate! user (new-id) topic {:passage 1})))))))))

(deftest a-model-that-fails-ends-the-job-with-its-error
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") id (new-id)]
      (with-model (constantly {:success false :error "The model is down."})
        #(do (generate! user id topic)
             (is (= {:id id :state "failed" :message "The model is down." :reason nil} (ended user id))))))))

;; ── Credits ────────────────────────────────────────────────────────

(deftest the-answer-has-the-credit-balance
  (when (db-up?)
    (let [user (user!)]
      (one "UPDATE users SET credit_balance_iqd = 1240 WHERE id = ? RETURNING id" user)
      (with-redefs [config/credits-enabled? (constantly true)]
        (is (= {:jobs [] :credits 1240} (status user (new-id))))
        (is (= {:jobs [] :credits 1240} (status user)) "a browser can ask for the balance alone"))
      (with-redefs [config/credits-enabled? (constantly false)]
        (is (= {:jobs [] :credits nil} (status user (new-id))))))))

(deftest an-account-with-no-credits-gets-a-reason
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") id (new-id)]
      (one "UPDATE users SET credit_balance_iqd = 0 WHERE id = ? RETURNING id" user)
      (with-redefs [config/credits-enabled? (constantly true)
                    config/fx-iqd-per-usd (constantly 1500)
                    settings/get-openrouter-api-key (constantly "no-key")
                    settings/get-learning-goal (constantly nil)
                    openrouter/chat-completion! (fn [& _] (throw (ex-info "The model must not get a question" {})))]
        (generate! user id topic)
        (is (= ["failed" "insufficient-credits"] ((juxt :state :reason) (ended user id))))
        (idle!))
      (is (= [] (cards-of topic))))))

;; ── Cancel ─────────────────────────────────────────────────────────

(defn- cancel! [user-id id]
  (-> (call user-id :post "/api/web/jobs/cancel" :body {:job id}) :json :jobs first))

(deftest a-cancelled-job-saves-no-cards
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") id (new-id) other (new-id)
          {:keys [model called go!]} (model-that-waits)]
      (with-model model
        #(do (generate! user id topic)
             (await! called)
             (is (= {:id id :state "cancelled" :message nil :reason nil} (cancel! user id)))
             (generate! user other topic {:count 2})
             (go!)
             (testing "the next job of the same topic goes on"
               (is (= "done" (:state (ended user other)))))
             (idle!)
             (is (= "cancelled" (:state (job user id))) "the late answer of the model changes nothing")
             (is (= ["Cells 1" "Cells 2"] (cards-of topic)))
             (is (= "done" (:state (cancel! user other))) "a cancel after the end changes nothing"))))))

(deftest a-job-that-waits-for-its-turn-costs-nothing
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") waits (new-id)
          {:keys [model called calls go!]} (model-that-waits)]
      (with-model model
        #(do (dotimes [_ 3] (generate! user (new-id) (topic! user "Busy")))
             (await! called)
             (generate! user waits topic)
             (is (= "not-started" (:reason (cancel! user waits))))
             (go!)
             (idle!)
             (is (= 3 @calls)))))))

(deftest the-electric-app-can-cancel-it-too
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") id (new-id)
          {:keys [model called go!]} (model-that-waits)]
      (with-model model
        #(do (generate! user id topic)
             (await! called)
             (helpers/cancel-card-generation! helpers/card-gen-queue user topic)
             (is (= "cancelled" (:state (ended user id))))
             (go!))))))

(deftest a-cancel-reaches-the-job-of-another-process
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") id (new-id)
          {:keys [model called go!]} (model-that-waits)]
      (with-model model
        #(do (generate! user id topic)
             (await! called)
             (swap! @#'jobs/!live dissoc [user id])
             (is (= "cancelled" (:state (cancel! user id))))
             (go!)))
      (is (= [] (cards-of topic))))))

(deftest a-cancel-in-another-process-stops-a-job-that-waits
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") waits (new-id)
          {:keys [model called calls go!]} (model-that-waits)]
      (with-model model
        #(do (dotimes [_ 3] (generate! user (new-id) (topic! user "Busy")))
             (await! called)
             (generate! user waits topic)
             (one "UPDATE browser_jobs SET state = 'cancelled' WHERE id = ?::uuid RETURNING id" waits)
             (jobs/beat!)
             (go!)
             (idle!)
             (is (= 3 @calls) "the model gets no question for it"))))))

(deftest the-cards-and-the-end-of-the-job-are-one-write
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") id (new-id)
          write-end! @#'jobs/write-end!]
      (with-model cards-for
        #(with-redefs [jobs/write-end! (fn [connectable user-id id end]
                                         (when (= "done" (:state end)) (throw (ex-info "The database went away" {})))
                                         (write-end! connectable user-id id end))]
           (generate! user id topic)
           (is (= "failed" (:state (ended user id))))
           (idle!)))
      (is (= [] (cards-of topic)) "a second start would add the cards again"))))

;; ── A server that restarts ─────────────────────────────────────────

(deftest a-job-with-no-process-is-stopped
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") id (new-id)
          {:keys [model called go!]} (model-that-waits)
          age! (fn [] (one "UPDATE browser_jobs SET alive_at = now() - interval '1 minute' WHERE id = ?::uuid RETURNING id" id))]
      (with-model model
        #(do (generate! user id topic)
             (await! called)
             (age!)
             (is (= "running" (:state (job user id))) "this process has it")
             (swap! @#'jobs/!live dissoc [user id])
             (is (= "stopped" (:state (job user id))))
             (go!)))
      (is (= "stopped" (:state (job user id))))
      (is (= [] (cards-of topic)) "a browser heard that it stopped, so it saves nothing"))))

(deftest the-heartbeat-keeps-the-job-of-this-process
  (when (db-up?)
    (let [user (user!) topic (topic! user "Cells") id (new-id)
          {:keys [model called go!]} (model-that-waits)]
      (with-model model
        #(do (generate! user id topic)
             (await! called)
             (one "UPDATE browser_jobs SET alive_at = now() - interval '1 minute' WHERE id = ?::uuid RETURNING id" id)
             (jobs/beat!)
             (swap! @#'jobs/!live dissoc [user id])
             (is (= "running" (:state (job user id))) "another process hears that it runs")
             (go!)
             (is (= "done" (:state (ended user id)))))))))

(deftest the-sweep-deletes-the-old-rows
  (when (db-up?)
    (let [user (user!) old (new-id) new (new-id)]
      (doseq [[id days] [[old 8] [new 6]]]
        (one "INSERT INTO browser_jobs (user_id, id, kind, state, created_at)
                VALUES (?, ?::uuid, 'generate-cards', 'done', now() - make_interval(days => CAST(? AS int))) RETURNING id" user id days))
      (jobs/sweep!)
      (is (= [new] (map :id (:jobs (status user old new))))))))
