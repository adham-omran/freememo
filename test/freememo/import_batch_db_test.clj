(ns freememo.import-batch-db-test
  "An Import Batch against PostgreSQL: the server half of a batch run, end to
   end (plans/add-ability-to-upload-multiple-files.md, D24, user stories 28
   and 39, ticket 08).

   The browser's runner is replaced by a loop over the same pure parts it
   applies: `batch/step` moves the state, each file goes through the real
   `/api/upload-file` handler, `batch/upload-reply->event` reads its reply,
   and each staged row commits through `commit-on-server!*`, the fn that
   `ImportBatchRunner` calls. Only the transport (XMLHttpRequest, Electric)
   is left out.

   It checks what the reader and the Library see: three files make three root
   topics, the staging area holds at most one file of the batch at a time and
   none at the end, and a batch never adds to the Waiting Imports list. Every
   test skips when the database is down."
  (:require
   [cheshire.core :as json]
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is testing]]
   [freememo.api :as api]
   [freememo.db :as db]
   [freememo.file-selection :as sel]
   [freememo.import-batch :as batch]
   [freememo.import-batch-dialog :as dialog]
   [freememo.import-staging :as staging]
   [freememo.import-waiting :as iw]
   [next.jdbc :as jdbc]
   [next.jdbc.result-set :as rs])
  (:import
   (java.io ByteArrayOutputStream)
   (org.apache.pdfbox.pdmodel PDDocument PDPage)))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(def ^:private opts {:builder-fn rs/as-unqualified-maps})

(defn- create-user! []
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
          (str "import-batch-test-" (random-uuid))
          (str (random-uuid) "@example.test")]
         opts)))

(defmacro ^:private with-user
  "Run `body` with `sym` bound to a new user, then delete the user's topics
   and the user. Topics go first: `topics.user_id` is ON DELETE SET NULL."
  [sym & body]
  `(if-not (db-up?)
     (is true "PostgreSQL is unavailable; integration assertion skipped")
     (let [~sym (create-user!)]
       (try ~@body
         (finally
           (jdbc/execute! db/ds ["DELETE FROM topics WHERE user_id = ?" ~sym])
           (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" ~sym]))))))

(defn- pdf-bytes
  "A valid PDF of `pages` blank pages."
  ^bytes [pages]
  (with-open [doc (PDDocument.)]
    (dotimes [_ pages] (.addPage doc (PDPage.)))
    (let [out (ByteArrayOutputStream.)]
      (.save doc out)
      (.toByteArray out))))

(defn- root-topics [user-id]
  (jdbc/execute! db/ds
    ["SELECT id, kind FROM topics WHERE user_id = ? AND parent_id IS NULL ORDER BY id"
     user-id]
    opts))

(defn- staged-count
  "How many entries the staging area holds for `user-id`, waiting or not.
   The staging area lists only waiting entries, so this reads its atom."
  [user-id]
  (count (get @@#'staging/!staged user-id)))

;; ── The runner, without its transport ──────────────────────────────

(defn- upload!
  "POST `bytes` as the file `filename` to the real `/api/upload-file` handler,
   as `user-id`. Post: [http-status parsed-body]."
  [user-id filename ^bytes bytes]
  (let [tmp (java.io.File/createTempFile "import-batch-test" ".bin")]
    (try
      (io/copy bytes tmp)
      (let [resp (api/upload-file-handler
                   {:session {:user-id user-id}
                    :params {"file" {:filename filename
                                     :content-type "application/octet-stream"
                                     :tempfile tmp
                                     :size (alength bytes)}}})]
        [(:status resp) (json/parse-string (:body resp) true)])
      (finally (.delete tmp)))))

(defn- run-batch!
  "Run the draft `b` to its end as `user-id`, the way the client runner does:
   upload the row the step moved into `:uploading`, apply the reply, commit
   each staged row on the server, apply the result. `bytes-of` maps a file
   name to its bytes. `on-step` gets the batch after each upload reply and
   each commit, and returns the events to apply next (a Cancel, say).

   Post: {:batch <finished batch> :max-staged <the most staging entries the
         user held at once>}."
  [user-id b bytes-of on-step]
  (loop [b (batch/start b)
         max-staged (staged-count user-id)
         guard 0]
    (assert (< guard 100) "the batch never finished")
    (let [uploading (first (filter #(= :uploading (:status %)) (:entries b)))
          commits (batch/server-commits b)]
      (cond
        (seq commits)
        (let [b' (reduce (fn [acc {:keys [id upload-id commit]}]
                           (batch/step acc {:event :committed :id id :upload-id upload-id
                                            :result (dialog/commit-on-server!* user-id commit)}))
                   b commits)
              b'' (reduce batch/step b' (on-step b'))]
          (recur b'' max-staged (inc guard)))

        uploading
        (let [{:keys [id]} uploading
              [status reply] (upload! user-id (:name uploading) (bytes-of (:name uploading)))
              b' (batch/step b (batch/upload-reply->event id status reply))
              b'' (reduce batch/step b' (on-step b'))]
          (recur b'' (max max-staged (staged-count user-id)) (inc guard)))

        :else
        {:batch b :max-staged max-staged}))))

(defn- draft
  "The draft batch that a drop of the files named in `bytes-of` opens."
  [bytes-of]
  (let [entries (mapv (fn [[nm ^bytes bs]] (sel/entry nm (alength bs) 0)) bytes-of)
        plan (batch/plan-drop entries)]
    (assert (= :batch (:action plan)) (pr-str plan))
    (batch/new-batch (:entries plan) plan)))

(def ^:private three-pdfs
  {"Lecture 10.pdf" (pdf-bytes 3)
   "Lecture 2.pdf" (pdf-bytes 2)
   "Lecture 1.pdf" (pdf-bytes 1)})

;; ── Tests ──────────────────────────────────────────────────────────

(deftest a-batch-of-three-pdfs-makes-three-root-documents
  (with-user uid
    (let [{:keys [batch max-staged]} (run-batch! uid (draft three-pdfs) three-pdfs
                                       (constantly []))
          rows (:entries batch)
          roots (root-topics uid)]
      (testing "every file imported, in natural filename order"
        (is (= :finished (:phase batch)))
        (is (= ["Lecture 1.pdf" "Lecture 2.pdf" "Lecture 10.pdf"] (mapv :name rows)))
        (is (= [:done :done :done] (mapv :status rows)) (pr-str (mapv :error rows))))
      (testing "each file is its own root document (D4, story 28)"
        (is (= 3 (count roots)))
        (is (= #{"pdf"} (set (map :kind roots))))
        (is (= (set (map :id roots)) (set (map :topic-id rows)))))
      (testing "each document has the pages of its own file"
        (is (= [1 2 3]
              (mapv (fn [{:keys [topic-id]}]
                      (:n (jdbc/execute-one! db/ds
                            ["SELECT count(*) AS n FROM topics WHERE parent_id = ?" topic-id]
                            opts)))
                rows))))
      (testing "the staging area held one file of the batch at a time, and holds none now (D2)"
        (is (= 1 max-staged))
        (is (zero? (staged-count uid))))
      (testing "the batch left nothing waiting (story 39)"
        (is (= [] (staging/waiting uid)))
        (is (= [] (iw/waiting* @(staging/rev-atom uid) uid)))))))

(deftest a-batch-leaves-a-waiting-import-where-it-was
  (with-user uid
    (let [waiting-id (staging/stage! uid (pdf-bytes 1) "linked.pdf" :pdf)]
      (staging/mark-waiting! uid waiting-id)
      (try
        (let [{:keys [batch]} (run-batch! uid (draft three-pdfs) three-pdfs (constantly []))]
          (is (= [:done :done :done] (mapv :status (:entries batch))))
          (testing "the link click's import still waits, alone, and the batch added none"
            (is (= [waiting-id] (mapv :upload-id (staging/waiting uid))))
            (is (= 1 (staged-count uid))))
          (testing "the waiting file made no topic"
            (is (= 3 (count (root-topics uid))))))
        (finally (staging/claim! uid waiting-id))))))

(deftest a-cancel-during-the-first-file-keeps-one-document
  ;; The commit of a file starts the next upload in the same step, so a Cancel
  ;; that lands after file 1 is done finds file 2 in flight, and file 2 still
  ;; imports. A Cancel while file 1 is in flight leaves only file 1.
  (with-user uid
    (let [cancel-once (fn [b] (if (and (= 1 (:index (batch/summary b)))
                                    (nil? (:stopped b)))
                                [{:event :cancel}]
                                []))
          {:keys [batch]} (run-batch! uid (draft three-pdfs) three-pdfs cancel-once)]
      (testing "the first file stays, the rest read Not imported (D9)"
        (is (= :finished (:phase batch)))
        (is (= :cancelled (:stopped batch)))
        (is (= [:done :not-imported :not-imported] (mapv :status (:entries batch)))))
      (testing "the Library holds one new document"
        (is (= [(:topic-id (first (:entries batch)))] (mapv :id (root-topics uid)))))
      (testing "no upload of the batch stayed in the staging area"
        (is (zero? (staged-count uid)))
        (is (= [] (staging/waiting uid)))))))

(deftest an-unreadable-file-in-the-drop-is-listed-and-never-uploaded
  (with-user uid
    (let [files (assoc three-pdfs "notes.docx" (.getBytes "not a document" "UTF-8"))
          b (draft files)
          {:keys [batch]} (run-batch! uid b files (constantly []))]
      (is (= ["notes.docx"] (mapv :name (:excluded b))))
      (is (= 3 (batch/import-count b)))
      (is (= [:done :done :done] (mapv :status (:entries batch))))
      (is (= 3 (count (root-topics uid)))))))
