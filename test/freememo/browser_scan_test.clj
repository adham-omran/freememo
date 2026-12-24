(ns freememo.browser-scan-test
  "The page scan that a browser starts with an id of its own, through the routes.
   The render of the page and the model are stand-ins. The tests need PostgreSQL with
   the server schema. They skip when it is down."
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [freememo.api :as api]
            [freememo.browser-jobs :as jobs]
            [freememo.db :as db]
            [freememo.ocr :as ocr]
            [freememo.ocr-jobs :as ocr-jobs]
            [freememo.user-state :as us]
            [freememo.work-run :as run]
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
  (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "scan-" (System/nanoTime)))))

(defn- document!
  "A PDF of `user-id` with a file and `pages` page topics that have no text, as an import makes it."
  [user-id pages]
  (:topics/id (db/create-pdf-topic! user-id (str "Scan " (System/nanoTime) ".pdf") (byte-array 9) 9 pages)))

(defn- page-id [doc n]
  (:id (one "SELECT id FROM topics WHERE parent_id = ? AND page_number = ?" doc n)))

(defn- texts [doc]
  (mapv (juxt :content :content_text)
    (rows "SELECT content, content_text FROM topics WHERE parent_id = ? ORDER BY page_number" doc)))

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

(defn- scan! [user-id id topic]
  (call user-id :post "/api/web/jobs/scan-page" :body {:job id :topic topic}))

(defn- cancel! [user-id id]
  (-> (call user-id :post "/api/web/jobs/cancel" :body {:job id}) :json :jobs first))

(defn- job [user-id id]
  (first (:jobs (:json (call user-id :get "/api/web/jobs" :query (str "ids=" id))))))

(defn- eventually [done?]
  (loop [n 0]
    (or (done?) (when (< n 400) (Thread/sleep 25) (recur (inc n))))))

(defn- ended
  "The job after its end. The answer is the last one that came, after 10 s at most."
  [user-id id]
  (eventually #(not= "running" (:state (job user-id id))))
  (job user-id id))

(defn- scans [user-id] @(us/get-atom user-id :scan-runs))

(defn- with-ocr
  "Run `work` while `model` answers for the model, and `render`, if there is one, runs in place of the render of the page.
   Both get the page from 1. Then wait for the scans of `user-id`."
  [user-id model work & [render]]
  (with-redefs [ocr/prepare-ocr-page (fn [_ page-idx _ _] (when render (render (inc page-idx))) {:page (inc page-idx)})
                ocr/extract-text-with-model (fn [_ _ {:keys [page]}] (model page))]
    (try (work) (finally (is (eventually #(empty? (scans user-id))) "each scan ends")))))

(defn- text-of [page] {:success true :text (str "<p>Text " page "</p>")})

(defn- model-that-waits
  "An OCR call that answers after `:go!`. `:called` opens at the first call, and `:calls` counts them."
  []
  (let [called (CountDownLatch. 1) go (CountDownLatch. 1) calls (atom 0)]
    {:called called :calls calls :go! #(.countDown go)
     :model (fn [page]
              (swap! calls inc)
              (.countDown called)
              (.await go 10 TimeUnit/SECONDS)
              (text-of page))}))

(defn- await! [latch] (is (.await ^CountDownLatch latch 5 TimeUnit/SECONDS)))

;; ── One scan for each id ───────────────────────────────────────────

(deftest a-scan-writes-the-text-of-one-page
  (when (db-up?)
    (let [user (user!) doc (document! user 3) id (new-id)]
      (with-ocr user text-of
        #(let [started (scan! user id (page-id doc 2))]
           (is (= [200 [id]] [(:status started) (map :id (:jobs (:json started)))]))
           (is (= {:id id :state "done" :message "Scanned page 2." :reason nil} (ended user id)))))
      (is (= [[nil nil] ["<p>Text 2</p>" "Text 2"] [nil nil]] (texts doc))))))

(deftest a-second-request-with-the-same-id-scans-nothing
  (when (db-up?)
    (let [user (user!) doc (document! user 2) id (new-id)
          {:keys [model called calls go!]} (model-that-waits)]
      (with-ocr user model
        #(let [together (doall (repeatedly 8 (fn [] (future (scan! user id (page-id doc 1))))))]
           (is (= #{[200 "running"]}
                  (into #{} (map (fn [answer] [(:status @answer) (:state (first (:jobs (:json @answer))))])) together)))
           (await! called)
           (go!)
           (is (= "done" (:state (ended user id))))
           (testing "also after its end, and with another page"
             (is (= "Scanned page 1." (:message (first (:jobs (:json (scan! user id (page-id doc 2)))))))))
           (is (= 1 @calls))))
      (is (= [["<p>Text 1</p>" "Text 1"] [nil nil]] (texts doc))))))

(deftest the-request-names-a-job-and-a-topic
  (let [id (new-id)]
    (is (= 401 (:status (scan! nil id 1))))
    (is (= 400 (:status (scan! 1 "7" 1))))
    (is (= 400 (:status (scan! 1 id "1"))))
    (is (= 400 (:status (scan! 1 id nil))))))

(deftest a-scan-that-cannot-start-says-why
  (when (db-up?)
    (let [user (user!)
          doc (document! user 1)
          bare (document! user 1)
          deleted (document! user 1)
          entry (:id (one "INSERT INTO undo_log (user_id, action_type, entity_type, entity_refs, snapshot)
                             VALUES (?, 'delete-document', 'document', '[]', '{}') RETURNING id" user))
          note (:id (one "INSERT INTO topics (user_id, parent_id, title, kind, content) VALUES (?, ?, 'A note', 'basic', 'x') RETURNING id"
                      user doc))
          outcome (fn [topic] (let [id (new-id)] (scan! user id topic) ((juxt :state :message :reason) (ended user id))))]
      (one "DELETE FROM topic_files WHERE topic_id = ? RETURNING id" bare)
      (rows "UPDATE topics SET staged_delete_id = ? WHERE id = ? OR parent_id = ? RETURNING id" entry deleted deleted)
      (with-ocr user (fn [_] (throw (ex-info "The model must not get a page" {})))
        #(do (is (= (repeat 3 ["failed" "This page is not on the server any more." nil])
                    (map outcome [(page-id deleted 1) (page-id (document! (user!) 1) 1) Integer/MAX_VALUE])))
             (is (= (repeat 2 ["failed" "Only a page of a PDF can be scanned." nil]) (map outcome [doc note])))
             (is (= ["failed" "This PDF has no file on the server." nil] (outcome (page-id bare 1)))))))))

(deftest a-scan-that-fails-ends-the-job-with-its-error
  (when (db-up?)
    (doseq [[result wanted] [[{:success false :error "Rate limit reached. Wait a moment and try again."}
                              ["failed" "Rate limit reached. Wait a moment and try again." nil]]
                             [{:success false :error "Out of credits." :error-type :insufficient-credits}
                              ["failed" "Out of credits." "insufficient-credits"]]]]
      (let [user (user!) doc (document! user 1) id (new-id)]
        (with-ocr user (constantly result)
          #(do (scan! user id (page-id doc 1))
               (is (= wanted ((juxt :state :message :reason) (ended user id))))))
        (is (= [[nil nil]] (texts doc)))))))

(deftest the-text-and-the-end-of-the-job-are-one-write
  (when (db-up?)
    (let [user (user!) doc (document! user 1) id (new-id)
          write-end! @#'jobs/write-end!]
      (with-ocr user text-of
        #(with-redefs [jobs/write-end! (fn [connectable user-id id end]
                                         (when (= "done" (:state end)) (throw (ex-info "The database went away" {})))
                                         (write-end! connectable user-id id end))]
           (scan! user id (page-id doc 1))
           (is (= "failed" (:state (ended user id))))))
      (is (= [[nil nil]] (texts doc))))))

;; ── Cancel ─────────────────────────────────────────────────────────

(deftest a-cancelled-scan-leaves-the-page-and-the-next-one-goes-on
  (when (db-up?)
    (let [user (user!) doc (document! user 1) id (new-id) other (new-id)
          {:keys [model called go!]} (model-that-waits)
          !first (atom true)]
      (with-ocr user (fn [page] (if (first (reset-vals! !first false)) (do (model page) {:success true :text "<p>Late</p>"}) (text-of page)))
        #(do (scan! user id (page-id doc 1))
             (await! called)
             (is (= {:id id :state "cancelled" :message nil :reason nil} (cancel! user id)))
             (scan! user other (page-id doc 1))
             (is (= "done" (:state (ended user other))) "it does not wait for the answer of the first one")
             (go!)
             (Thread/sleep 200)
             (is (= "cancelled" (:state (job user id))) "the late answer changes nothing")
             (is (= "done" (:state (cancel! user other))) "a cancel after the end changes nothing")))
      (is (= [["<p>Text 1</p>" "Text 1"]] (texts doc))))))

(deftest a-scan-that-waits-for-its-turn-costs-nothing
  (when (db-up?)
    (let [user (user!) doc (document! user 4) waits (new-id)
          {:keys [model called calls go!]} (model-that-waits)]
      (with-ocr user model
        #(do (doseq [n [1 2 3]] (scan! user (new-id) (page-id doc n)))
             (await! called)
             (is (eventually (fn [] (= 3 @calls))) "three scans run at the same time")
             (scan! user waits (page-id doc 4))
             (is (= ["cancelled" "not-started"] ((juxt :state :reason) (cancel! user waits))))
             (go!)))
      (is (= 3 @calls))
      (is (= [nil nil] (last (texts doc)))))))

(deftest the-electric-app-can-cancel-it-too
  (when (db-up?)
    (let [user (user!) doc (document! user 1) id (new-id)
          {:keys [model called go!]} (model-that-waits)]
      (with-ocr user model
        #(do (scan! user id (page-id doc 1))
             (await! called)
             ((get @(us/get-atom user :scan-cancellers) [doc 1]))
             (is (= "cancelled" (:state (ended user id))))
             (go!)))
      (is (= [[nil nil]] (texts doc))))))

(deftest a-page-has-one-scan-at-a-time
  (when (db-up?)
    (let [user (user!) doc (document! user 2) id (new-id) second-id (new-id)
          {:keys [model called calls go!]} (model-that-waits)]
      (with-ocr user model
        #(do (ocr-jobs/start! user doc 1 nil 150) ; the Electric app
             (await! called)
             (scan! user id (page-id doc 1))
             (is (= ["failed" "This page is being scanned already. Wait for the end of that scan."] ((juxt :state :message) (ended user id))))
             (scan! user second-id (page-id doc 2))
             (go!)
             (is (= "done" (:state (ended user second-id))) "another page has its own")))
      (is (= 2 @calls))
      (is (= [["<p>Text 1</p>" "Text 1"] ["<p>Text 2</p>" "Text 2"]] (texts doc)) "the first scan goes on"))))

(deftest a-cancel-before-the-model-has-the-page-costs-nothing
  (when (db-up?)
    (let [user (user!) doc (document! user 1) id (new-id) calls (atom 0)
          {render :model rendering :called go! :go!} (model-that-waits)]
      (with-ocr user (fn [page] (swap! calls inc) (text-of page))
        #(do (scan! user id (page-id doc 1))
             (await! rendering)
             (is (= ["cancelled" "not-started"] ((juxt :state :reason) (cancel! user id))))
             (go!))
        render)
      (is (= 0 @calls))
      (is (= [[nil nil]] (texts doc))))))

(deftest each-end-of-a-cancelled-attempt-has-the-same-reason
  (when (db-up?)
    (let [user (user!)
          ends (fn [asked?]
                 (let [id (new-id)]
                   (jobs/start-run! {:user-id user :id id :kind "scan-page" :attempt (run/start) :asked? (constantly asked?)
                                     :begin! (fn [{:keys [on-settled]}] (on-settled {:success false :cancelled? true}) nil)})
                   ((juxt :state :reason) (job user id))))]
      (is (= [["cancelled" "not-started"] ["cancelled" nil]] [(ends false) (ends true)])
        "also when the work ends before the cancel wrote its end"))))

;; ── A page that goes ───────────────────────────────────────────────

(deftest a-page-that-goes-during-the-scan-does-not-come-back
  (when (db-up?)
    (doseq [what [:page :document]]
      (let [user (user!) doc (document! user 2) id (new-id)
            {:keys [model called go!]} (model-that-waits)]
        (with-ocr user model
          #(do (scan! user id (page-id doc 1))
               (await! called)
               (rows "DELETE FROM topics WHERE id = ? RETURNING id" (if (= what :page) (page-id doc 1) doc))
               (go!)
               (is (= ["failed" "This page is not on the server any more."] ((juxt :state :message) (ended user id))) what)))
        (is (= (if (= what :page) [[nil nil]] []) (texts doc)) what)))))

;; ── The deadline ───────────────────────────────────────────────────

(deftest a-scan-past-its-deadline-asks-no-model
  (when (db-up?)
    (let [user (user!) doc (document! user 1) id (new-id) calls (atom 0)
          {render :model rendering :called go! :go!} (model-that-waits)]
      (with-ocr user (fn [page] (swap! calls inc) (text-of page))
        #(do (binding [ocr-jobs/*timeout-ms* 300] (scan! user id (page-id doc 1)))
             (await! rendering)
             (Thread/sleep 400)
             (go!)
             (is (= ["failed" "Scan timed out after 30 seconds"] ((juxt :state :message) (ended user id)))))
        render)
      (is (= 0 @calls)))))

(deftest a-scan-that-takes-too-long-ends-before-its-answer
  (when (db-up?)
    (let [user (user!) doc (document! user 1) id (new-id) other (new-id)
          {:keys [model called go!]} (model-that-waits)
          !first (atom true)]
      (with-ocr user (fn [page] (if (first (reset-vals! !first false)) (model page) {:success true :text "<p>Second</p>"}))
        #(do (binding [ocr-jobs/*timeout-ms* 300] (scan! user id (page-id doc 1)))
             (await! called)
             (Thread/sleep 400)
             (jobs/beat!)
             (is (= ["failed" "Scan timed out after 30 seconds"] ((juxt :state :message) (job user id))) "the OCR call did not answer yet")
             (scan! user other (page-id doc 1))
             (is (= "done" (:state (ended user other))) "the page is free for the next scan")
             (go!)))
      (is (= [["<p>Second</p>" "Second"]] (texts doc)) "the late answer changes nothing"))))
