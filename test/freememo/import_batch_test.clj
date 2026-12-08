(ns freememo.import-batch-test
  "The Import Batch's pure parts: what a drop means (`plan-drop`) and how the
   state of a running batch moves on each event (`step`). Database-free.
   plans/add-ability-to-upload-multiple-files.md, ticket 02."
  (:require
   [clojure.test :refer [deftest is testing]]
   [freememo.file-selection :as sel]
   [freememo.import-batch :as batch]))

(defn- f
  "An entry for a file named `nm`. Size and time follow the name, so two names
   never share an identity."
  [nm]
  (sel/entry nm (+ 1000 (count nm)) (hash nm)))

(defn- names [entries] (mapv :name entries))

;; ── Drop planner ───────────────────────────────────────────────────

(deftest a-drop-of-nothing-does-nothing
  (is (= {:action :none} (batch/plan-drop []))))

(deftest one-pdf-takes-the-single-file-path
  (let [pdf (f "notes.pdf")]
    (is (= {:action :single :entry pdf} (batch/plan-drop [pdf])))))

(deftest one-archive-takes-the-single-file-path
  (let [zip (f "collection.zip")]
    (is (= {:action :single :entry zip} (batch/plan-drop [zip])))))

(deftest several-pdfs-are-one-batch-in-natural-order
  (let [plan (batch/plan-drop [(f "Lecture 10.pdf") (f "Lecture 2.pdf") (f "lecture 1.pdf")])]
    (is (= :batch (:action plan)))
    (is (= ["lecture 1.pdf" "Lecture 2.pdf" "Lecture 10.pdf"] (names (:entries plan))))))

(deftest pdf-with-audio-is-one-batch
  (let [plan (batch/plan-drop [(f "talk.mp3") (f "slides.pdf")])]
    (is (= :batch (:action plan)))
    (is (= ["slides.pdf" "talk.mp3"] (names (:entries plan))))))

(deftest the-batch-keeps-each-entry-whole
  (testing "the browser's File rides on the entry, so the page can map it back"
    (let [a (assoc (f "a.pdf") :file :file-a)
          b (assoc (f "b.pdf") :file :file-b)]
      (is (= [:file-a :file-b] (mapv :file (:entries (batch/plan-drop [b a]))))))))

(deftest several-videos-open-the-video-import
  (let [vs [(f "c.mp4") (f "a.mkv") (f "b.webm")]]
    (is (= {:action :video :entries vs} (batch/plan-drop vs)))))

(deftest video-with-pdf-is-refused-with-a-message
  (let [plan (batch/plan-drop [(f "clip.mp4") (f "notes.pdf")])]
    (is (= :message (:action plan)))
    (is (re-find #"PDF" (:message plan)))
    (is (re-find #"Video" (:message plan)))))

(deftest an-unreadable-file-refuses-the-drop
  (let [plan (batch/plan-drop [(f "a.pdf") (f "b.docx")])]
    (is (= :message (:action plan)))
    (is (re-find #"\.docx" (:message plan)))))

(deftest a-mix-the-batch-does-not-carry-yet-keeps-the-first-file-rule
  (testing "Markdown is multipart like PDF, but joins a batch only in ticket 03"
    (let [pdf (f "a.pdf")
          plan (batch/plan-drop [pdf (f "b.md")])]
      (is (= :single (:action plan)))
      (is (= pdf (:entry plan)))
      (is (re-find #"b\.md" (:message plan))))))

;; ── Batch state ────────────────────────────────────────────────────

(defn- run-events
  "Start a batch over `entries` and apply `events` in order."
  [entries events]
  (reduce batch/step (batch/start (batch/new-batch entries)) events))

(defn- statuses [b] (mapv :status (:entries b)))

(def ^:private a (f "a.pdf"))
(def ^:private b (f "b.mp3"))
(def ^:private c (f "c.pdf"))
(def ^:private id sel/file-identity)

(deftest a-new-batch-is-a-draft-in-natural-order
  (let [d (batch/new-batch [c a b])]
    (is (= :draft (:phase d)))
    (is (= ["a.pdf" "b.mp3" "c.pdf"] (names (:entries d))))
    (is (= ["PDF" "Audio" "PDF"] (mapv :kind (:entries d))))
    (is (= [:waiting :waiting :waiting] (statuses d)))))

(deftest a-draft-row-can-be-removed
  (let [d (batch/remove-entry (batch/new-batch [a b c]) (id b))]
    (is (= ["a.pdf" "c.pdf"] (names (:entries d))))))

(deftest start-uploads-only-the-first-file
  (let [s (batch/start (batch/new-batch [a b c]))]
    (is (= :running (:phase s)))
    (is (= [:uploading :waiting :waiting] (statuses s)))
    (is (= (id a) (batch/to-upload nil s)))))

(deftest every-file-done
  (let [s (run-events [a b c]
            [{:event :staged :id (id a) :upload-id "u1"}
             {:event :committed :id (id a) :upload-id "u1" :result {:ok true :topic-id 11}}
             {:event :staged :id (id b) :upload-id "u2"}
             {:event :committed :id (id b) :upload-id "u2" :result {:ok true :topic-id 12}}
             {:event :staged :id (id c) :upload-id "u3"}
             {:event :committed :id (id c) :upload-id "u3" :result {:ok true :topic-id 13}}])]
    (is (= :finished (:phase s)))
    (is (= [:done :done :done] (statuses s)))
    (is (= [11 12 13] (mapv :topic-id (:entries s))))))

(deftest a-failed-file-lets-the-next-one-run
  (let [after-fail (run-events [a b]
                     [{:event :error :id (id a) :error "Not a valid PDF"}])]
    (testing "the failed row keeps its error, and the next file starts"
      (is (= [:failed :uploading] (statuses after-fail)))
      (is (= "Not a valid PDF" (:error (first (:entries after-fail)))))
      (is (= (id b) (batch/to-upload nil after-fail))))
    (let [s (reduce batch/step after-fail
              [{:event :staged :id (id b) :upload-id "u2"}
               {:event :committed :id (id b) :upload-id "u2" :result {:ok true :topic-id 7}}])]
      (is (= :finished (:phase s)))
      (is (= [:failed :done] (statuses s))))))

(deftest a-commit-that-fails-fails-its-row
  (let [s (run-events [a b]
            [{:event :staged :id (id a) :upload-id "u1"}
             {:event :committed :id (id a) :upload-id "u1"
              :result {:ok false :error "Storage full"}}])]
    (is (= [:failed :uploading] (statuses s)))
    (is (= "Storage full" (:error (first (:entries s)))))))

(deftest progress-moves-only-its-own-row
  (let [s (run-events [a b c]
            [{:event :progress :id (id a) :sent 400 :total 1000}])]
    (is (= {:sent 400 :total 1000} (select-keys (first (:entries s)) [:sent :total])))
    (is (= (rest (:entries (batch/start (batch/new-batch [a b c]))))
          (rest (:entries s))))
    (testing "a progress event for a row that is not uploading changes nothing"
      (is (= s (batch/step s {:event :progress :id (id c) :sent 1 :total 2}))))))

(deftest a-second-commit-result-changes-nothing
  (testing "a replayed commit cannot turn a done row into a failed one"
    (let [s (run-events [a]
              [{:event :staged :id (id a) :upload-id "u1"}
               {:event :committed :id (id a) :upload-id "u1" :result {:ok true :topic-id 3}}])]
      (is (= s (batch/step s {:event :committed :id (id a) :upload-id "u1"
                              :result {:ok false :error "Upload not found or expired"}}))))))

(deftest to-upload-names-only-a-file-that-just-started
  (let [s0 (batch/start (batch/new-batch [a b]))
        s1 (batch/step s0 {:event :progress :id (id a) :sent 1 :total 2})]
    (is (nil? (batch/to-upload s0 s1)) "a progress event starts nothing")))

(deftest an-upload-reply-becomes-an-event
  (let [i (id a)]
    (is (= {:event :staged :id i :upload-id "u9"}
          (batch/upload-reply->event i 200 {:success true :upload_id "u9" :flow "pdf"})))
    (is (= {:event :committed :id i :result {:ok true :topic-id 5}}
          (dissoc (batch/upload-reply->event i 200 {:success true :doc_id 5 :flow "already-exists"})
            :upload-id)))
    (is (= {:event :error :id i :error "File exceeds 10 bytes"}
          (batch/upload-reply->event i 413 {:success false :error "File exceeds 10 bytes"})))
    (testing "a reply with no body still names a cause"
      (is (= :error (:event (batch/upload-reply->event i 502 nil))))
      (is (re-find #"502" (:error (batch/upload-reply->event i 502 nil)))))))

(deftest the-summary-counts-what-the-dialog-shows
  (let [s (run-events [a b c]
            [{:event :error :id (id a) :error "x"}
             {:event :staged :id (id b) :upload-id "u2"}
             {:event :committed :id (id b) :upload-id "u2" :result {:ok true :topic-id 1}}])]
    (is (= {:index 3 :count 3 :name "c.pdf" :done 1 :failed 1}
          (select-keys (batch/summary s) [:index :count :name :done :failed])))))
