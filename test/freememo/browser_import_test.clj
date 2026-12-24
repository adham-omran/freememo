(ns freememo.browser-import-test
  "The imports that a browser starts with an id of its own, through the routes: a
   PDF that the browser uploaded, and a web page by its address. No test asks the
   network. Needs PostgreSQL with the server schema; the tests skip when it is
   down."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.activity-reporter :as reporter]
            [freememo.api :as api]
            [freememo.browser-jobs :as jobs]
            [freememo.db :as db]
            [freememo.image-rehost :as image-rehost]
            [freememo.import-staging :as staging]
            [freememo.ocr :as ocr]
            [freememo.quota :as quota]
            [freememo.wikipedia :as wiki]
            [freememo.youtube-import :as youtube-import]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import (java.io ByteArrayInputStream ByteArrayOutputStream)
           (java.util.concurrent CountDownLatch CyclicBarrier TimeUnit)
           (org.apache.pdfbox.pdmodel PDDocument PDPage)))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})
(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))
(defn- rows [sql & params] (jdbc/execute! db/ds (into [sql] params) opts))

(defn- db-up? []
  (try (one "SELECT 1 FROM browser_jobs LIMIT 1") true (catch Exception _ false)))

(defn- user! []
  (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "import-" (System/nanoTime)))))

(defn- pdf-bytes [pages]
  (with-open [doc (PDDocument.) out (ByteArrayOutputStream.)]
    (dotimes [_ pages] (.addPage doc (PDPage.)))
    (.save doc out)
    (.toByteArray out)))

(defn- upload!
  "What /api/upload-file does with a file: it keeps the bytes for the commit."
  ([user-id filename pages] (staging/stage! user-id (pdf-bytes pages) filename :pdf))
  ([user-id filename flow bytes] (staging/stage! user-id bytes filename flow)))

(defn- call [user-id method uri & {:keys [query body]}]
  (let [response (api/api-routes
                   {:request-method method :uri uri :query-string query
                    :session (when user-id {:user-id user-id})
                    :headers {"content-type" "application/json"}
                    :body (some-> body json/generate-string (.getBytes "UTF-8") ByteArrayInputStream.)})]
    (assoc response :json (json/parse-string (:body response) true))))

(defn- new-id [] (str (random-uuid)))

(defn- import-pdf! [user-id id upload]
  (call user-id :post "/api/web/jobs/import-pdf" :body {:job id :upload upload}))

(defn- import-page! [user-id id url]
  (call user-id :post "/api/web/jobs/import-page" :body {:job id :url url}))

(defn- job [user-id id]
  (first (:jobs (:json (call user-id :get "/api/web/jobs" :query (str "ids=" id))))))

(defn- ended
  "The job after its end. The answer is the last one that came, after 5 s at most."
  [user-id id]
  (loop [n 0]
    (let [found (job user-id id)]
      (if (and (= "running" (:state found)) (< n 200))
        (do (Thread/sleep 25) (recur (inc n)))
        found))))

(defn- documents [user-id]
  (rows "SELECT t.id, t.title, t.kind, t.content, s.title AS source, s.url FROM topics t LEFT JOIN sources s ON s.id = t.source_id
          WHERE t.user_id = ? AND t.parent_id IS NULL ORDER BY t.id" user-id))

(defn- usage [user-id] (:usage_bytes (one "SELECT usage_bytes FROM users WHERE id = ?" user-id)))

;; ── A PDF ──────────────────────────────────────────────────────────

(deftest an-uploaded-pdf-becomes-a-document
  (when (db-up?)
    (let [user (user!) id (new-id)
          answer (import-pdf! user id (upload! user "Coastal Ecology.pdf" 3))
          {:keys [topic] :as done} (first (:jobs (:json answer)))
          [document & more] (documents user)]
      (is (= 200 (:status answer)))
      (is (= {:id id :state "done" :message "Imported." :reason nil :topic topic} done)
        "a small file needs no second question")
      (is (nil? more))
      (is (= {:id topic :kind "pdf" :title "Coastal Ecology" :source "Coastal Ecology"}
            (select-keys document [:id :kind :title :source])))
      (testing "its file and its pages are there, and no page has a text, because an import runs no OCR"
        (is (= {:n 1} (one "SELECT count(*) AS n FROM topic_files WHERE topic_id = ?" topic)))
        (is (= [[1 nil] [2 nil] [3 nil]]
              (map (juxt :page_number :content)
                (rows "SELECT page_number, content FROM topics WHERE parent_id = ? ORDER BY page_number" topic))))))))

(deftest a-second-request-with-the-same-id-imports-nothing
  (when (db-up?)
    (let [user (user!) id (new-id) upload (upload! user "Cells.pdf" 1)
          together (doall (repeatedly 6 #(future (import-pdf! user id upload))))
          states (into #{} (map #(:state (first (:jobs (:json @%))))) together)]
      (is (every? #{"running" "done"} states))
      (is (= "done" (:state (ended user id))))
      (testing "also after its end, and with another file"
        (import-pdf! user id (upload! user "Other.pdf" 1)))
      (is (= ["Cells"] (map :title (documents user)))))))

(deftest a-pdf-that-cannot-be-imported-says-why
  (when (db-up?)
    (let [user (user!)
          outcome (fn [upload] (let [id (new-id)] (import-pdf! user id upload) ((juxt :state :message :reason :topic) (ended user id))))]
      (testing "an upload that is gone, and the upload of another account"
        (is (= (repeat 2 ["failed" "The uploaded file is not on the server any more. Import it again." "no-upload" nil])
              (map outcome ["none" (upload! (user!) "Ada.pdf" 1)]))))
      (testing "another kind of file"
        (is (= ["failed" "This file is not a PDF." "invalid-file-type" nil] (outcome (upload! user "Book.epub" :epub (byte-array 9))))))
      (testing "a file that is damaged"
        (is (= "failed" (first (outcome (upload! user "Damaged.pdf" :pdf (.getBytes "%PDF-1.7 nothing")))))))
      (testing "an account with no space"
        (with-redefs [quota/check-and-bump! (fn [& _] (throw (quota/quota-error :over-quota {:used 9 :limit 9 :incoming 9})))]
          (is (= ["failed" "over-quota"] ((juxt first #(nth % 2)) (outcome (upload! user "Large.pdf" 1)))))))
      (is (= [] (documents user)))
      (is (= [] (rows "SELECT id FROM sources WHERE user_id = ?" user))))))

(deftest an-import-that-takes-long-answers-before-its-end
  (when (db-up?)
    (let [user (user!) id (new-id) go (CountDownLatch. 1) count-pages ocr/get-page-count]
      (with-redefs [ocr/get-page-count (fn [bytes] (.await go 20 TimeUnit/SECONDS) (count-pages bytes))]
        (is (= {:id id :state "running" :message nil :reason nil}
              (first (:jobs (:json (import-pdf! user id (upload! user "Atlas.pdf" 2)))))))
        (is (= [] (documents user)))
        (.countDown go)
        (let [{:keys [state topic]} (ended user id)]
          (is (= ["done" [topic]] [state (map :id (documents user))])))))))

(deftest an-import-whose-job-ended-saves-nothing
  (when (db-up?)
    (let [user (user!) id (new-id) called (CountDownLatch. 1) go (CountDownLatch. 1) count-pages ocr/get-page-count]
      (with-redefs [ocr/get-page-count (fn [bytes] (.countDown called) (.await go 20 TimeUnit/SECONDS) (count-pages bytes))]
        (let [answer (future (import-pdf! user id (upload! user "Atlas.pdf" 2)))]
          (is (.await called 5 TimeUnit/SECONDS))
          (call user :post "/api/web/jobs/cancel" :body {:job id})
          (.countDown go)
          @answer))
      (is (= "cancelled" (:state (job user id))))
      (is (= [[] 0] [(documents user) (usage user)])))))

;; ── A web page ─────────────────────────────────────────────────────

(defn- with-page
  "Run `work` while `answer`, a function of the address, stands in for the fetch of a page."
  [answer work]
  (with-redefs [wiki/fetch-url answer] (work)))

(defn- page [url]
  {:success true :title "Mangrove roots" :html "<p>Roots hold the coast.</p>" :url url :source-type "webpage"})

(deftest a-web-page-becomes-a-document
  (when (db-up?)
    (let [user (user!) id (new-id) url "https://example.test/mangroves"]
      (with-page page
        #(let [answer (import-page! user id (str " " url " "))
               {:keys [topic] :as done} (first (:jobs (:json answer)))]
           (is (= {:id id :state "done" :message "Imported." :reason nil :topic topic} done))
           (is (= [{:id topic :title "Mangrove roots" :kind "web" :content "<p>Roots hold the coast.</p>" :source "Mangrove roots" :url url}]
                 (documents user)))
           (testing "a page that is in the Library already makes no second document"
             (let [again (new-id)]
               (import-page! user again url)
               (is (= {:id again :state "done" :message "This page is already in your Library." :reason nil :topic topic}
                     (ended user again)))
               (is (= 1 (count (documents user)))))))))))

(deftest two-imports-of-one-address-at-the-same-time-make-one-document
  (when (db-up?)
    (let [user (user!) ids [(new-id) (new-id)] url "https://example.test/mangroves"
          both (CyclicBarrier. 2) rehost image-rehost/rehost-html-images!]
      ;; Both imports have looked for the address, and no one has saved a document.
      (with-redefs [image-rehost/rehost-html-images! (fn [html] (.await both 5 TimeUnit/SECONDS) (rehost html))]
        (with-page page
          #(do (run! deref (doall (map (fn [id] (future (import-page! user id url))) ids)))
               (run! (partial ended user) ids))))
      (let [[{:keys [id]} & more :as found] (documents user)]
        (is (= [1 nil] [(count found) more]))
        (is (= [["done" "Imported." id] ["done" "This page is already in your Library." id]]
              (sort-by second (map #((juxt :state :message :topic) (job user %)) ids))))))))

(deftest an-address-that-gives-a-pdf-becomes-a-pdf-document
  (when (db-up?)
    (let [user (user!) id (new-id)]
      (with-page (fn [url] {:success true :dispatch :pdf :bytes (pdf-bytes 2) :filename "Tides.pdf" :url url})
        #(import-page! user id "https://example.test/tides"))
      (is (= "done" (:state (ended user id))))
      (is (= [["pdf" "Tides"]] (map (juxt :kind :title) (documents user)))))))

(deftest a-page-that-cannot-be-imported-says-why
  (when (db-up?)
    (let [user (user!)
          outcome (fn [url] (let [id (new-id)] (import-page! user id url) ((juxt :state :message) (ended user id))))]
      (with-page (constantly {:success false :error "Fetch failed (HTTP 404)"})
        #(is (= ["failed" "Fetch failed (HTTP 404)"] (outcome "https://example.test/gone"))))
      (testing "an address of the network of the server"
        (is (= ["failed" "URL not allowed (only public http/https addresses)"] (outcome "http://127.0.0.1:9/"))))
      (testing "the kinds that this app does not import yet"
        (with-page (fn [url] {:success true :dispatch :epub :bytes (byte-array 9) :filename "Book.epub" :url url})
          #(do (is (= ["failed" "This address gives an EPUB. This app cannot import an EPUB yet."] (outcome "https://example.test/book")))
               (is (= [] (get @@#'staging/!staged user)) "nothing keeps its bytes")))
        (with-redefs [youtube-import/import! (fn [& _] (throw (ex-info "This must not start" {})))]
          (is (= ["failed" "This app cannot import a YouTube video yet."] (outcome "https://youtu.be/dQw4w9WgXcQ")))))
      (is (= [] (documents user))))))

(deftest a-page-whose-job-ended-saves-nothing
  (when (db-up?)
    (let [user (user!) id (new-id)]
      (with-page (fn [url] (jobs/end! user id {:state "stopped"}) (page url))
        #(import-page! user id "https://example.test/mangroves"))
      (is (= "stopped" (:state (job user id))))
      (is (= [] (documents user)))
      (is (= [] (rows "SELECT id FROM sources WHERE user_id = ?" user)))
      (testing "and the Activity monitor shows no failure for it"
        ;; The reporter takes a finished run out of `user-state`, so its row is what a person sees.
        (let [recorded #(do (reporter/open-rows! user)
                            (map (juxt :outcome :error) (rows "SELECT outcome, error FROM activities WHERE user_id = ? AND outcome IS NOT NULL" user)))]
          (is (= [["cancelled" nil]] (loop [left 100]
                                       (or (seq (recorded)) (when (pos? left) (Thread/sleep 20) (recur (dec left))))))))))))

(deftest the-request-names-an-import
  (let [id (new-id)]
    (is (= 401 (:status (import-pdf! nil id "1"))))
    (is (= 401 (:status (import-page! nil id "https://example.test/"))))
    (is (= 400 (:status (import-pdf! 1 "7" "1"))))
    (is (= 400 (:status (import-pdf! 1 id nil))))
    (is (= 400 (:status (import-page! 1 id " "))))
    (is (= 400 (:status (import-page! 1 id 7))))))
