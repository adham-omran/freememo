(ns freememo.import-batch-test
  "The Import Batch's pure parts: what a drop means (`plan-drop`) and how the
   state of a running batch moves on each event (`step`). Database-free.
   plans/add-ability-to-upload-multiple-files.md, tickets 02 to 04."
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

(deftest one-unreadable-file-alone-keeps-todays-message
  (let [plan (batch/plan-drop [(f "b.docx")])]
    (is (= :message (:action plan)))
    (is (re-find #"\.docx" (:message plan)))))

(deftest pdf-with-epub-markdown-and-audio-is-one-batch
  (let [plan (batch/plan-drop [(f "talk.mp3") (f "notes.md") (f "book.epub") (f "slides.pdf")])]
    (is (= :batch (:action plan)))
    (is (= ["book.epub" "notes.md" "slides.pdf" "talk.mp3"] (names (:entries plan))))))

(deftest html-and-markdown-files-are-one-batch
  (let [plan (batch/plan-drop [(f "page 10.html") (f "page 2.htm") (f "README.markdown")])]
    (is (= :batch (:action plan)))
    (is (= ["page 2.htm" "page 10.html" "README.markdown"] (names (:entries plan))))))

(deftest one-html-or-markdown-file-keeps-the-title-review
  (testing "one text file alone takes the single-file path, whose confirm reviews the title"
    (doseq [nm ["page.html" "notes.md"]]
      (let [e (f nm)]
        (is (= {:action :single :entry e} (batch/plan-drop [e])))))))

(deftest one-epub-takes-the-single-file-path
  (let [e (f "book.epub")]
    (is (= {:action :single :entry e} (batch/plan-drop [e])))))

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

;; ── Transport and commit ───────────────────────────────────────────

(deftest each-batch-kind-has-a-transport-and-a-commit
  (is (= {"PDF"      {:transport :multipart    :commit :staged-upload}
          "Audio"    {:transport :multipart    :commit :staged-upload}
          "EPUB"     {:transport :epub-session :commit :epub-session}
          "HTML"     {:transport :multipart    :commit :paste}
          "Markdown" {:transport :multipart    :commit :paste}}
        (into {} (map (juxt identity batch/route)) ["PDF" "Audio" "EPUB" "HTML" "Markdown"])))
  (testing "a kind the batch does not carry has no route"
    (is (nil? (batch/route "Video")))
    (is (nil? (batch/route "ZIP/7z")))))

(defn- staged-batch
  "A running batch over `entries` whose first row has just staged with `ev`."
  ([entries ev] (staged-batch entries ev :reduce))
  ([entries ev image-mode]
   (let [d (batch/set-image-mode (batch/new-batch entries) image-mode)
         s (batch/start d)]
     (batch/step s (assoc ev :id (id (first entries)))))))

(deftest a-pdf-or-audio-file-commits-its-staged-upload-on-the-server
  (doseq [file [(f "a.pdf") (f "a.mp3")]]
    (let [s (staged-batch [file] (batch/upload-reply->event nil 200
                                   {:success true :upload_id "u1" :flow "pdf"}))]
      (is (= [{:id (id file) :upload-id "u1"
               :commit {:commit :staged-upload :upload-id "u1" :image-mode :reduce}}]
            (batch/server-commits s)))
      (is (nil? (batch/to-commit-on-client nil s))))))

(deftest an-epub-commits-its-upload-session-on-the-server
  (let [book (f "book.epub")
        s (staged-batch [book] (batch/session-reply->event nil {:session_id "s7"}))]
    (is (= [{:id (id book) :upload-id "s7"
             :commit {:commit :epub-session :session-id "s7" :image-mode :reduce}}]
          (batch/server-commits s)))))

(deftest an-html-or-markdown-reply-commits-with-its-suggested-title
  (doseq [[nm flow] [["page.html" "html"] ["notes.md" "markdown"]]]
    (let [file (f nm)
          ev (batch/upload-reply->event (id file) 200
               {:success true :flow flow :content "<p>Body</p>"
                :default_title "Suggested" :filename nm})
          s0 (batch/start (batch/new-batch [file]))
          s (batch/step s0 ev)]
      (is (= :staged (:status (first (:entries s)))))
      (is (empty? (batch/server-commits s)) "the text commits from the client")
      (is (= {:id (id file)
              :commit {:commit :paste
                       :url "/api/upload-paste"
                       :params {"format" flow "title" "Suggested" "content" "<p>Body</p>"}}}
            (batch/to-commit-on-client s0 s)))
      (testing "the commit starts once"
        (is (nil? (batch/to-commit-on-client s s)))))))

(deftest a-text-reply-with-no-title-takes-the-file-name
  (let [file (f "lecture notes.md")
        ev (batch/upload-reply->event (id file) 200
             {:success true :flow "markdown" :content "x" :default_title "  "})
        s0 (batch/start (batch/new-batch [file]))]
    (is (= "lecture notes"
          (get-in (batch/to-commit-on-client s0 (batch/step s0 ev)) [:commit :params "title"])))))

(deftest a-text-reply-of-another-flow-fails-the-row
  (is (= :error (:event (batch/upload-reply->event "x" 200
                          {:success true :flow "web" :content "x" :default_title "t"})))))

(deftest a-session-that-names-no-session-fails-the-row
  (is (= :error (:event (batch/session-reply->event "x" {})))))

(deftest a-text-commit-result-ends-its-row
  (let [file (f "page.html")
        s0 (batch/start (batch/new-batch [file (f "z.pdf")]))
        s1 (batch/step s0 (batch/upload-reply->event (id file) 200
                            {:success true :flow "html" :content "c" :default_title "T"}))
        s2 (batch/step s1 (batch/paste-reply->event (id file) {:success true :doc_id 42}))]
    (is (= [:done :uploading] (statuses s2)))
    (is (= 42 (:topic-id (first (:entries s2)))))
    (is (= "Title is required"
          (:error (first (:entries (batch/step s1 (batch/paste-reply->event (id file)
                                                    {:success false :error "Title is required"})))))))))

;; ── The EPUB image choice ──────────────────────────────────────────

(deftest every-epub-commits-with-the-one-image-choice
  (let [books [(f "a.epub") (f "b.epub") (f "c.epub")]
        d (batch/set-image-mode (batch/new-batch books) :strip)
        s (reduce (fn [s [i sid]]
                    (let [s (batch/step s {:event :staged :id (id (nth books i)) :upload-id sid})
                          modes (mapv (comp :image-mode :commit) (batch/server-commits s))]
                      (is (= [:strip] modes))
                      (batch/step s {:event :committed :id (id (nth books i)) :upload-id sid
                                     :result {:ok true :topic-id i}})))
            (batch/start d)
            [[0 "s0"] [1 "s1"] [2 "s2"]])]
    (is (= :finished (:phase s)))))

(deftest the-image-choice-shows-only-for-a-batch-with-an-epub
  (is (false? (batch/holds-epub? (batch/new-batch [(f "a.pdf") (f "b.md")]))))
  (is (true? (batch/holds-epub? (batch/new-batch [(f "a.pdf") (f "b.epub")]))))
  (testing "removing the only EPUB hides the choice"
    (let [book (f "b.epub")]
      (is (false? (batch/holds-epub?
                    (batch/remove-entry (batch/new-batch [(f "a.pdf") book]) (id book))))))))

(deftest the-image-choice-defaults-to-reduce-and-is-fixed-once-running
  (let [d (batch/new-batch [(f "a.epub") (f "b.epub")])]
    (is (= :reduce (:image-mode d)))
    (is (= :strip (:image-mode (batch/set-image-mode d :strip))))
    (is (= :reduce (:image-mode (batch/set-image-mode d :bogus))) "an unknown mode is ignored")
    (is (= :reduce (:image-mode (batch/set-image-mode (batch/start d) :strip))))))

;; ── Exclusions, duplicates and limits (ticket 04) ─────────────────

(def ^:private ceilings
  "A `ceilings*` result: 25 MB for a document, 4 GB for an EPUB."
  {:document (* 25 1024 1024) :audio (* 25 1024 1024) :video 0 :archive 0
   :epub (* 4 1024 1024 1024)})

(defn- sized
  "An entry for `nm` of `size` bytes."
  [nm size]
  (sel/entry nm size 1))

(deftest pdf-with-a-docx-is-a-batch-with-one-excluded-row
  (let [plan (batch/plan-drop [(f "b.docx") (f "a.pdf")] ceilings)]
    (is (= :batch (:action plan)))
    (is (= ["a.pdf"] (names (:entries plan))))
    (is (= ["b.docx"] (names (:excluded plan))))
    (is (re-find #"cannot read" (:reason (first (:excluded plan)))))
    (is (re-find #"\.docx" (:reason (first (:excluded plan)))))
    (testing "Import N files counts only the accepted files"
      (let [d (batch/new-batch (:entries plan) plan)]
        (is (= 1 (batch/import-count d)))
        (is (= ["b.docx"] (names (:excluded d))))))))

(deftest a-pdf-over-its-ceiling-is-an-excluded-row-that-names-the-limit
  (let [big (sized "big.pdf" (* 30 1024 1024))
        plan (batch/plan-drop [big (f "small.pdf")] ceilings)]
    (is (= :batch (:action plan)))
    (is (= ["small.pdf"] (names (:entries plan))))
    (is (= ["big.pdf"] (names (:excluded plan))))
    (is (re-find #"25 MB" (:reason (first (:excluded plan)))))))

(deftest with-no-ceilings-yet-no-file-is-over-a-limit
  (let [plan (batch/plan-drop [(sized "big.pdf" (* 30 1024 1024)) (f "small.pdf")])]
    (is (= ["big.pdf" "small.pdf"] (names (:entries plan))))
    (is (empty? (:excluded plan)))))

(deftest a-drop-with-no-accepted-file-imports-nothing
  (let [plan (batch/plan-drop [(f "a.docx") (f "b.xlsx")] ceilings)]
    (is (= :message (:action plan)))
    (is (re-find #"\.docx" (:message plan)))))

(deftest an-archive-with-a-pdf-is-refused-with-a-message
  (doseq [drop [[(f "collection.zip") (f "notes.pdf")]
                [(f "a.zip") (f "b.7z")]]]
    (let [plan (batch/plan-drop drop ceilings)]
      (is (= :message (:action plan)))
      (is (re-find #"one archive at a time" (:message plan))))))

(defn- many [n] (mapv #(f (str "file " % ".pdf")) (range n)))

(deftest fifty-files-are-one-batch
  (is (= :batch (:action (batch/plan-drop (many 50) ceilings)))))

(deftest fifty-one-files-are-refused-with-a-message-that-names-50
  (let [plan (batch/plan-drop (many 51) ceilings)]
    (is (= :message (:action plan)))
    (is (re-find #"\b50\b" (:message plan)))
    (is (= (batch/limit-message 51) (:message plan)))))

(deftest a-duplicate-is-reported-not-listed
  (let [a (f "a.pdf")
        plan (batch/plan-drop [a (f "b.pdf") a] ceilings)]
    (is (= :batch (:action plan)))
    (is (= ["a.pdf" "b.pdf"] (names (:entries plan))))
    (is (= ["a.pdf"] (:duplicates plan)))
    (testing "the dialog says which file it left out"
      (is (re-find #"a\.pdf" (:notice (batch/new-batch (:entries plan) plan)))))))

(deftest a-same-named-file-with-another-size-is-not-a-duplicate
  (let [plan (batch/plan-drop [(sized "a.pdf" 10) (sized "a.pdf" 20)] ceilings)]
    (is (= 2 (count (:entries plan))))
    (is (empty? (:duplicates plan)))))

;; ── Add files in the dialog ────────────────────────────────────────

(defn- draft [entries]
  (let [plan (batch/plan-drop entries ceilings)]
    (batch/new-batch (:entries plan) plan)))

(deftest added-files-merge-in-natural-order
  (let [d (batch/add-files (draft [(f "Lecture 1.pdf") (f "Lecture 10.pdf")]) ceilings
            [(f "Lecture 2.pdf")])]
    (is (= ["Lecture 1.pdf" "Lecture 2.pdf" "Lecture 10.pdf"] (names (:entries d))))
    (is (nil? (:notice d)))))

(deftest added-files-take-the-exclusion-and-duplicate-rules
  (let [listed (f "a.pdf")
        d (batch/add-files (draft [listed (f "b.pdf")]) ceilings
            [listed (f "c.docx") (sized "d.pdf" (* 30 1024 1024)) (f "e.md")])]
    (is (= ["a.pdf" "b.pdf" "e.md"] (names (:entries d))))
    (is (= ["c.docx" "d.pdf"] (names (:excluded d))))
    (is (re-find #"a\.pdf" (:notice d)))
    (testing "an excluded file added again is a duplicate too"
      (let [d2 (batch/add-files d ceilings [(f "c.docx")])]
        (is (= ["c.docx" "d.pdf"] (names (:excluded d2))))
        (is (re-find #"c\.docx" (:notice d2)))))))

(deftest adding-files-past-50-is-refused-with-the-same-message
  (let [d (draft (many 48))
        d2 (batch/add-files d ceilings [(f "x.pdf") (f "y.pdf") (f "z.pdf")])]
    (is (= (:entries d) (:entries d2)) "nothing is added")
    (is (= (batch/limit-message 51) (:notice d2)))
    (testing "up to 50 is taken"
      (is (= 50 (count (:entries (batch/add-files d ceilings [(f "x.pdf") (f "y.pdf")]))))))))

(deftest adding-a-video-or-an-archive-is-refused
  (let [d (draft [(f "a.pdf") (f "b.pdf")])]
    (doseq [extra [(f "clip.mp4") (f "site.zip")]]
      (let [d2 (batch/add-files d ceilings [extra (f "c.pdf")])]
        (is (= (:entries d) (:entries d2)))
        (is (string? (:notice d2)))))))

(deftest a-running-batch-takes-no-files
  (let [s (batch/start (draft [(f "a.pdf") (f "b.pdf")]))]
    (is (= s (batch/add-files s ceilings [(f "c.pdf")])))))

(deftest an-excluded-row-is-never-uploaded-and-can-be-removed
  (let [doc (f "b.docx")
        d (draft [(f "a.pdf") doc])
        s (batch/start d)]
    (is (= [:uploading] (statuses s)))
    (is (= 1 (:count (batch/summary s))))
    (is (empty? (:excluded (batch/remove-entry d (id doc)))))))

;; ── Cancel and the storage-quota stop (ticket 05) ─────────────────

(def ^:private d (f "d.pdf"))

(deftest over-quota-stops-the-batch-and-marks-the-rest-not-imported
  (testing "an upload refused for the quota"
    (let [s (run-events [a b c]
              [{:event :staged :id (id a) :upload-id "u1"}
               {:event :committed :id (id a) :upload-id "u1" :result {:ok true :topic-id 1}}
               {:event :error :id (id b) :code "over-quota"
                :error "Not enough storage: this file needs 9 MB and only 1 MB is free"}])]
      (is (= :finished (:phase s)))
      (is (= :over-quota (:stopped s)))
      (is (= [:done :failed :not-imported] (statuses s)))
      (is (re-find #"storage" (:error (second (:entries s)))) "its row shows the error")
      (is (nil? (batch/to-upload nil s)) "no further file starts")))
  (testing "a commit refused for the quota"
    (let [s (run-events [a b c]
              [{:event :staged :id (id a) :upload-id "u1"}
               {:event :committed :id (id a) :upload-id "u1"
                :result {:ok false :code "over-quota" :error "Storage quota exceeded"}}])]
      (is (= :over-quota (:stopped s)))
      (is (= [:failed :not-imported :not-imported] (statuses s)))))
  (testing "any other error fails only its row"
    (let [s (run-events [a b]
              [{:event :error :id (id a) :code "file-too-large" :error "Too large"}])]
      (is (nil? (:stopped s)))
      (is (= [:failed :uploading] (statuses s))))))

(deftest cancel-during-a-file-lets-it-finish-and-marks-the-rest-not-imported
  (let [s1 (run-events [a b c d]
             [{:event :staged :id (id a) :upload-id "u1"}
              {:event :committed :id (id a) :upload-id "u1" :result {:ok true :topic-id 1}}
              {:event :progress :id (id b) :sent 10 :total 100}
              {:event :cancel}])]
    (testing "the file in flight goes on, and no row after it will run"
      (is (= :running (:phase s1)))
      (is (= :cancelled (:stopped s1)))
      (is (= [:done :uploading :not-imported :not-imported] (statuses s1))))
    (let [s2 (reduce batch/step s1
               [{:event :staged :id (id b) :upload-id "u2"}
                {:event :committed :id (id b) :upload-id "u2" :result {:ok true :topic-id 2}}])]
      (testing "the file in flight finishes, and the batch ends with no next file"
        (is (= :finished (:phase s2)))
        (is (= [:done :done :not-imported :not-imported] (statuses s2)))
        (is (nil? (batch/to-upload s1 s2))))
      (testing "the summary counts what did not run"
        (is (= {:done 2 :failed 0 :not-imported 2 :stopped :cancelled}
              (select-keys (batch/summary s2) [:done :failed :not-imported :stopped])))))))

(deftest cancel-changes-only-a-running-batch
  (let [dr (batch/new-batch [a b])]
    (is (= dr (batch/step dr {:event :cancel})) "a draft has nothing to cancel"))
  (let [s (run-events [a] [{:event :error :id (id a) :error "x"}])]
    (is (= :finished (:phase s)))
    (is (= s (batch/step s {:event :cancel})) "a finished batch stays as it ended"))
  (testing "a second cancel, or a quota stop after a cancel, keeps the first stop"
    (let [s (run-events [a b] [{:event :cancel} {:event :cancel}
                               {:event :error :id (id a) :code "over-quota" :error "full"}])]
      (is (= :cancelled (:stopped s)))
      (is (= [:failed :not-imported] (statuses s))))))

(deftest the-reply-codes-reach-the-events
  (is (= "over-quota"
        (:code (batch/upload-reply->event (id a) 507
                 {:success false :code "over-quota" :error "Not enough storage"}))))
  (is (= "over-quota"
        (get-in (batch/paste-reply->event (id a)
                  {:success false :code "over-quota" :error "Storage quota exceeded"})
          [:result :code]))))

(deftest the-activity-row-reads-file-k-of-n-and-the-file-name
  (let [s (run-events [a b c] [{:event :error :id (id a) :error "x"}
                               {:event :progress :id (id b) :sent 5 :total 10}])]
    (is (= {:running? true :phase "File 2 of 3: b.mp3" :done 5 :total 10}
          (select-keys (batch/activity-reading s) [:running? :phase :done :total]))))
  (testing "it ends in success, failure or cancelled"
    (let [ok (run-events [a] [{:event :staged :id (id a) :upload-id "u"}
                              {:event :committed :id (id a) :upload-id "u"
                               :result {:ok true :topic-id 1}}])
          quota (run-events [a b] [{:event :error :id (id a) :code "over-quota"
                                    :error "Storage quota exceeded"}])
          failed (run-events [a] [{:event :error :id (id a) :error "Not a PDF"}])
          cancelled (run-events [a b] [{:event :cancel}
                                       {:event :error :id (id a) :error "x"}])]
      (is (= {:running? false :outcome "success" :error nil :summary "Imported 1 of 1 files."}
            (select-keys (batch/activity-reading ok) [:running? :outcome :error :summary])))
      (is (= "failure" (:outcome (batch/activity-reading quota))))
      (is (= "Storage quota exceeded" (:error (batch/activity-reading quota))))
      (is (= "failure" (:outcome (batch/activity-reading failed))))
      (is (re-find #"a.pdf" (:error (batch/activity-reading failed))))
      (is (= "cancelled" (:outcome (batch/activity-reading cancelled))))
      (is (nil? (:error (batch/activity-reading cancelled)))))))

;; ── The Import dialog's file picker (ticket 06) ────────────────────

(deftest the-dialog-picker-takes-several-pdfs-as-one-batch
  (let [plan (batch/plan-pick [(f "c.pdf") (f "a.pdf") (f "b.pdf")] nil)]
    (is (= :batch (:action plan)))
    (is (= ["a.pdf" "b.pdf" "c.pdf"] (names (:entries plan))))))

(deftest one-file-in-the-dialog-picker-keeps-todays-path
  (testing "any one file goes to the dialog's own single-file handler, unread"
    (doseq [nm ["notes.pdf" "b.docx" "clip.mp4" "code.zip"]]
      (let [e (f nm)]
        (is (= {:action :single :entry e} (batch/plan-pick [e] nil)))))))

(deftest nothing-picked-in-the-dialog-does-nothing
  (is (= {:action :none} (batch/plan-pick [] nil))))

(deftest two-picks-of-one-file-take-the-single-path
  (let [e (f "notes.pdf")]
    (is (= {:action :single :entry e} (batch/plan-pick [e e] nil)))))

(deftest several-videos-in-the-dialog-picker-name-the-video-card
  (let [plan (batch/plan-pick [(f "a.mp4") (f "b.mp4")] nil)]
    (is (= :message (:action plan)))
    (is (re-find #"Video card" (:message plan)))))

(deftest the-dialog-picker-keeps-the-planners-refusals
  (is (= :message (:action (batch/plan-pick [(f "a.zip") (f "b.pdf")] nil))))
  (let [plan (batch/plan-pick (mapv #(f (str "f" % ".pdf")) (range 51)) nil)]
    (is (= :message (:action plan)))
    (is (re-find #"50" (:message plan)))))
