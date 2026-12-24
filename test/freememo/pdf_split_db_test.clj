(ns freememo.pdf-split-db-test
  "Seam 1 of plans/pdf-chapter-split-wizard.md: the server split of a PDF into
   chapter PDFs, against a real test database. Needs PostgreSQL; skips when it
   is not reachable."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.account-export :as export]
            [freememo.account-import :as account]
            [freememo.archive :as archive]
            [freememo.db :as db]
            [freememo.pdf-split :as split]
            [freememo.undo :as undo]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import [java.io ByteArrayOutputStream]
           [org.apache.pdfbox Loader]
           [org.apache.pdfbox.pdmodel PDDocument PDPage]))

(defn- one [sql & args]
  (jdbc/execute-one! db/ds (into [sql] args) {:builder-fn rs/as-unqualified-maps}))

(defn- all [sql & args]
  (jdbc/execute! db/ds (into [sql] args) {:builder-fn rs/as-unqualified-maps}))

(defn- pdf-bytes [pages]
  (with-open [doc (PDDocument.) out (ByteArrayOutputStream.)]
    (dotimes [_ pages] (.addPage doc (PDPage.)))
    (.save doc out)
    (.toByteArray out)))

(defn- page-count-of [^bytes bytes]
  (with-open [doc (Loader/loadPDF bytes)] (.getNumberOfPages doc)))

(defn- file-bytes [topic-id]
  (:file_data (one "SELECT file_data FROM topic_files WHERE topic_id=? AND role='main'" topic-id)))

(defn- usage [user] (:usage_bytes (one "SELECT usage_bytes FROM users WHERE id=?" user)))

(defn- roots [user]
  (all "SELECT * FROM topics WHERE user_id=? AND parent_id IS NULL AND kind='pdf' ORDER BY id" user))

(defn- with-book
  "A 10-page PDF with priority 17, a bibliography, text on pages 3 and 8, a
   dismissed extract and a live extract. `test!` gets the user and the book map."
  [test!]
  (when (try (one "SELECT 1") (catch Exception _ nil))
    (db/setup-schema)
    (let [user (:id (one "INSERT INTO users(username) VALUES (?) RETURNING id" (str (random-uuid))))]
      (try
        (let [bytes (pdf-bytes 10)
              root (:topics/id (db/create-pdf-topic! user "Coastal Ecology.pdf" bytes (count bytes) 10))
              _ (one "UPDATE topics SET priority=17 WHERE id=?" root)
              _ (one "UPDATE sources SET csl=?::jsonb, url='https://example.test/book', container_title='Press'
                      WHERE id=(SELECT source_id FROM topics WHERE id=?)"
                  "{\"type\":\"book\",\"title\":\"Coastal Ecology\",\"author\":[{\"family\":\"Reed\"}]}" root)
              _ (db/save-page-text! root 3 "<p>three</p>")
              _ (db/save-page-text! root 8 "<p>eight</p>")
              page4 (:id (one "SELECT id FROM topics WHERE parent_id=? AND page_number=4" root))
              live (:id (one "INSERT INTO topics(user_id,parent_id,kind,title,is_extract)
                              VALUES (?,?,'basic','Live extract',true) RETURNING id" user page4))
              gone (:id (one "INSERT INTO topics(user_id,parent_id,kind,title,is_extract,dismissed)
                              VALUES (?,?,'basic','Dismissed extract',true,true) RETURNING id" user page4))
              version (:source-version (split/source user root))]
          (test! user {:root root :bytes bytes :version version :live live :gone gone
                       :request (fn [& parts]
                                  {:root root :source-version version
                                   :parts (mapv (fn [[from to name]] {:from from :to to :name name}) parts)})}))
        (finally
          (one "DELETE FROM topics WHERE user_id=?" user)
          (one "DELETE FROM sources WHERE user_id=?" user)
          (one "DELETE FROM undo_log WHERE user_id=?" user)
          (one "DELETE FROM users WHERE id=?" user))))))

(deftest split-creates-one-pdf-per-part
  (with-book
    (fn [user {:keys [root bytes request live gone]}]
      (let [before (usage user)
            result (split/split! user (request [3 5 "Coastal Ecology: 01 Tides"]
                                         [8 10 "Coastal Ecology: 02 Dunes"]))
            [a b :as made] (:created result)
            new-roots (remove #(= root (:id %)) (roots user))]
        (is (:ok result) (pr-str result))
        (is (= 2 (count made)))
        (testing "titles, priority, page count and bytes"
          (is (= ["Coastal Ecology: 01 Tides" "Coastal Ecology: 02 Dunes"] (mapv :title new-roots)))
          (is (every? #(= 17.0 (:priority %)) new-roots))
          (is (= [3 3] (mapv #(:n (one "SELECT count(*) n FROM topics WHERE parent_id=? AND kind='page'" %)) made)))
          (is (= [1 2 3] (mapv :page_number (all "SELECT page_number FROM topics WHERE parent_id=? AND kind='page' ORDER BY page_number" a))))
          (is (= [3 3] (mapv #(page-count-of (file-bytes %)) made))))
        (testing "page text is copied to the matching new page"
          (is (= "<p>three</p>" (:content (one "SELECT content FROM topics WHERE parent_id=? AND page_number=1" a))))
          (is (= "three" (:content_text (one "SELECT content_text FROM topics WHERE parent_id=? AND page_number=1" a))))
          (is (= "<p>eight</p>" (:content (one "SELECT content FROM topics WHERE parent_id=? AND page_number=1" b))))
          (is (nil? (:content (one "SELECT content FROM topics WHERE parent_id=? AND page_number=2" b)))))
        (testing "bibliography is cloned, titled by the part, and not marked for the prompt"
          (let [src (one "SELECT s.* FROM sources s JOIN topics t ON t.source_id=s.id WHERE t.id=?" a)
                orig (one "SELECT s.* FROM sources s JOIN topics t ON t.source_id=s.id WHERE t.id=?" root)]
            (is (not= (:id src) (:id orig)))
            (is (= "Press" (:container_title src)))
            (is (= "https://example.test/book" (:url src)))
            (is (= "Coastal Ecology: 01 Tides" (:title src)))
            (is (= (str (:csl orig)) (str (:csl src))))))
        (testing "each new PDF is a root, due now, and in Learn"
          (is (every? #(nil? (:parent_id %)) new-roots))
          (is (every? #(and (nil? (:next_review_at %)) (not (:dismissed %))) new-roots))
          (let [queue (set (map :topics/id (:rows (db/get-learning-queue-ids user))))]
            (is (every? queue made))
            (is (not (queue root)))))
        (testing "the original is dismissed alone"
          (is (true? (:dismissed (one "SELECT dismissed FROM topics WHERE id=?" root))))
          (is (false? (:dismissed (one "SELECT dismissed FROM topics WHERE id=?" live))))
          (is (true? (:dismissed (one "SELECT dismissed FROM topics WHERE id=?" gone))))
          (is (false? (:dismissed (one "SELECT dismissed FROM topics WHERE parent_id=? AND page_number=1" root))))
          (is (= 1 (:n (one "SELECT count(*) n FROM topic_repetitions WHERE topic_id=? AND event_type='dismiss'" root))))
          (is (= 10 (page-count-of (file-bytes root)))))
        (testing "link columns"
          (is (= [[root 3] [root 8]]
                (mapv (juxt :pdf_split_source_id :pdf_split_first_page) new-roots))))
        (testing "storage goes up by the new bytes"
          (is (= (+ before (reduce + (map #(alength ^bytes (file-bytes %)) made))) (usage user))))
        (testing "one undo entry records the split"
          (let [entry (db/get-undo-entry (:undo-id result))]
            (is (= "split-pdf" (:action_type entry)))
            (is (= made (vec (:entity_refs entry))))
            (is (= root (get-in entry [:snapshot :source-topic-id])))
            (is (= made (get-in entry [:snapshot :created-ids])))
            (is (false? (get-in entry [:snapshot :was-dismissed?])))))))))

(deftest split-records-that-the-original-was-already-dismissed
  (with-book
    (fn [user {:keys [root request]}]
      (db/dismiss-topic! user root)
      (let [result (split/split! user (request [1 5 "A"] [6 10 "B"]))
            entry (db/get-undo-entry (:undo-id result))]
        (is (:ok result))
        (is (true? (get-in entry [:snapshot :was-dismissed?])))
        (is (= 1 (:n (one "SELECT count(*) n FROM topic_repetitions WHERE topic_id=? AND event_type='dismiss'" root))))))))

(deftest a-stale-source-version-creates-nothing
  (with-book
    (fn [user {:keys [root request]}]
      (let [before (usage user)
            stale (assoc (request [1 5 "A"] [6 10 "B"]) :source-version "old")
            result (split/split! user stale)]
        (is (false? (:ok result)))
        (is (:stale? result))
        (is (= [root] (mapv :id (roots user))))
        (is (false? (:dismissed (one "SELECT dismissed FROM topics WHERE id=?" root))))
        (is (= before (usage user)))
        (is (nil? (one "SELECT 1 FROM undo_log WHERE user_id=? AND action_type='split-pdf'" user)))))))

(deftest a-page-change-makes-the-version-stale
  (with-book
    (fn [user {:keys [root request]}]
      (one "DELETE FROM topics WHERE parent_id=? AND page_number=10" root)
      (is (:stale? (split/split! user (request [1 5 "A"] [6 10 "B"])))))))

(deftest a-part-that-does-not-fit-fails-the-whole-split
  (with-book
    (fn [user {:keys [root bytes request]}]
      ;; Room for the first part's bytes, not for both.
      (let [first-part (alength ^bytes (with-open [src (Loader/loadPDF ^bytes bytes)] (split/part-bytes src 1 5)))
            used (usage user)]
        (one "UPDATE users SET quota_bytes=? WHERE id=?" (+ used first-part 10) user)
        (let [result (split/split! user (request [1 5 "A"] [6 10 "B"]))]
          (is (false? (:ok result)))
          (is (:over-quota? result))
          (is (string? (:error result)))
          (is (= [root] (mapv :id (roots user))))
          (is (= used (usage user)))
          (is (false? (:dismissed (one "SELECT dismissed FROM topics WHERE id=?" root)))))))))

(deftest a-request-with-bad-ranges-creates-nothing
  (with-book
    (fn [user {:keys [root request]}]
      (doseq [parts [[] [[0 3 "A"]] [[1 11 "A"]] [[5 3 "A"]] [[1 5 "A"] [5 8 "B"]] [[1 5 " "]]]]
        (let [result (split/split! user (apply request parts))]
          (is (false? (:ok result)) (pr-str parts))
          (is (string? (:error result)))))
      (is (= [root] (mapv :id (roots user)))))))

(deftest another-users-pdf-cannot-be-split
  (with-book
    (fn [_ {:keys [root request]}]
      (let [other (:id (one "INSERT INTO users(username) VALUES (?) RETURNING id" (str (random-uuid))))]
        (try
          (is (false? (:ok (split/split! other (request [1 5 "A"] [6 10 "B"])))))
          (is (false? (:dismissed (one "SELECT dismissed FROM topics WHERE id=?" root))))
          (finally (one "DELETE FROM users WHERE id=?" other)))))))

(deftest a-same-named-part-gets-a-unique-title
  (with-book
    (fn [user {:keys [request]}]
      (let [result (split/split! user (request [1 5 "Same"] [6 10 "Same"]))]
        (is (:ok result))
        (is (= #{"Same" "Same (2)"}
              (set (map :title (all "SELECT title FROM topics WHERE id = ANY(?)" (long-array (:created result)))))))))))

(deftest the-link-survives-account-export-and-import
  (with-book
    (fn [user {:keys [root request]}]
      (let [result (split/split! user (request [3 5 "Tides"] [8 10 "Dunes"]))
            target (:id (one "INSERT INTO users(username) VALUES (?) RETURNING id" (str (random-uuid))))]
        (try
          (let [out (ByteArrayOutputStream.)
                _ (export/write-archive! db/ds user out "https://test")
                dir (archive/extract-to-temp-dir! (.toByteArray out) {:prefix "pdf-split"})
                _ (is (:ok (account/import-archive! db/ds target dir nil {})))
                imported (all "SELECT * FROM topics WHERE user_id=? AND parent_id IS NULL AND kind='pdf' ORDER BY id" target)
                by-title (into {} (map (juxt :title identity)) imported)
                book (get by-title "Coastal Ecology")]
            (is (= 3 (count imported)))
            (is (some? book))
            (is (= (:id book) (:pdf_split_source_id (by-title "Tides"))))
            (is (= 3 (:pdf_split_first_page (by-title "Tides"))))
            (is (= (:id book) (:pdf_split_source_id (by-title "Dunes"))))
            (is (= 8 (:pdf_split_first_page (by-title "Dunes")))))
          (finally
            (one "DELETE FROM topics WHERE user_id=?" target)
            (one "DELETE FROM sources WHERE user_id=?" target)
            (one "DELETE FROM users WHERE id=?" target)))))))

(deftest undo-split-deletes-the-chapter-pdfs-and-frees-the-bytes
  (with-book
    (fn [user {:keys [root request live gone]}]
      (let [before (usage user)
            result (split/split! user (request [3 5 "Tides"] [8 10 "Dunes"]))
            made (:created result)
            r (undo/undo-entry! user (:undo-id result))]
        (is (:ok? r) (pr-str r))
        (is (= (set made) (set (:deleted-topic-ids r))))
        (is (= [root] (mapv :id (roots user))))
        (is (= before (usage user)))
        (is (false? (:dismissed (one "SELECT dismissed FROM topics WHERE id=?" root))))
        (is (false? (:dismissed (one "SELECT dismissed FROM topics WHERE id=?" live))))
        (is (true? (:dismissed (one "SELECT dismissed FROM topics WHERE id=?" gone))))
        (is (nil? (one "SELECT 1 FROM sources WHERE id NOT IN (SELECT source_id FROM topics WHERE source_id IS NOT NULL) AND user_id=?" user)))
        (is (some? (:undone_at (db/get-undo-entry (:undo-id result)))))
        (testing "a second undo is a no-op"
          (is (:nothing? (undo/undo-entry! user (:undo-id result)))))))))

(deftest undo-split-does-not-free-the-bytes-of-a-staged-chapter-twice
  (with-book
    (fn [user {:keys [request]}]
      (let [before (usage user)
            result (split/split! user (request [3 5 "Tides"] [8 10 "Dunes"]))
            [a _] (:created result)]
        (is (some? (db/stage-topic-for-deletion! user a)) "staging frees the chapter's bytes")
        (let [r (undo/undo-entry! user (:undo-id result))]
          (is (:ok? r) (pr-str r))
          (is (= before (usage user))
            "the undo frees only the chapter that was not already freed"))))))

(deftest undo-split-keeps-an-original-that-was-dismissed-before
  (with-book
    (fn [user {:keys [root request]}]
      (db/dismiss-topic! user root)
      (let [result (split/split! user (request [1 5 "A"] [6 10 "B"]))
            r (undo/undo-entry! user (:undo-id result))]
        (is (:ok? r) (pr-str r))
        (is (true? (:dismissed (one "SELECT dismissed FROM topics WHERE id=?" root))))
        (is (= [root] (mapv :id (roots user))))))))

(deftest undo-split-refuses-when-a-chapter-pdf-has-new-work
  (doseq [kind [:extract :card]]
    (with-book
      (fn [user {:keys [root request]}]
        (let [before (usage user)
              result (split/split! user (request [3 5 "Tides"] [8 10 "Dunes"]))
              [a b] (:created result)
              after-split (usage user)
              page (:id (one "SELECT id FROM topics WHERE parent_id=? AND page_number=2" a))
              _ (case kind
                  :extract (one "INSERT INTO topics(user_id,parent_id,kind,title,is_extract)
                                 VALUES (?,?,'basic','New',true)" user page)
                  :card (one "INSERT INTO flashcards(kind,topic_id,root_topic_id,question,answer)
                              VALUES ('basic',?,?,'q','a')" page a))
              r (undo/undo-entry! user (:undo-id result))]
          (is (false? (:ok? r)) (pr-str kind))
          (is (re-find #"Tides" (:error r)))
          (is (not (re-find #"Dunes" (:error r))))
          (is (= 3 (count (roots user))))
          (is (some? (one "SELECT 1 FROM topics WHERE id=?" b)))
          (is (= after-split (usage user)))
          (is (> after-split before))
          (is (true? (:dismissed (one "SELECT dismissed FROM topics WHERE id=?" root))))
          (is (nil? (:undone_at (db/get-undo-entry (:undo-id result))))))))))

(deftest undo-split-refuses-after-the-window
  (with-book
    (fn [user {:keys [request]}]
      (let [result (split/split! user (request [1 5 "A"] [6 10 "B"]))]
        (one "UPDATE undo_log SET occurred_at = now() - interval '25 hours' WHERE id=?" (:undo-id result))
        (let [r (undo/undo-entry! user (:undo-id result))]
          (is (false? (:ok? r)))
          (is (= 3 (count (roots user)))))))))

(defn- insert-card [_user topic-id root]
  (:id (one "INSERT INTO flashcards(kind,question,answer,topic_id,root_topic_id)
             VALUES ('basic',?,'a',?,?) RETURNING id" (str (random-uuid)) topic-id root)))

(deftest original-counts-are-per-page-and-leave-out-staged-deletes
  (with-book
    (fn [user {:keys [root live request]}]
      (let [page (fn [n] (:id (one "SELECT id FROM topics WHERE parent_id=? AND page_number=?" root n)))
            nested (:id (one "INSERT INTO topics(user_id,parent_id,kind,title,is_extract)
                              VALUES (?,?,'basic','Nested',true) RETURNING id" user live))
            staged (:id (one "INSERT INTO topics(user_id,parent_id,kind,title,is_extract)
                              VALUES (?,?,'basic','Staged',true) RETURNING id" user (page 4)))
            _ (insert-card user (page 4) root)
            _ (insert-card user nested root)
            _ (insert-card user nested root)
            _ (insert-card user (page 6) root)
            _ (insert-card user root root)
            _ (insert-card user staged root)
            undo-id (:id (one "INSERT INTO undo_log(user_id,action_type,entity_type,entity_refs,snapshot)
                               VALUES (?,'delete-document','document','[]'::jsonb,'{}'::jsonb) RETURNING id" user))
            _ (one "UPDATE topics SET staged_delete_id=? WHERE id=?" undo-id staged)
            counts (split/original-counts user root)]
        (testing "page 4 has the live, dismissed and nested extracts and three cards"
          (is (= {:extracts 3 :cards 3} (get counts 4))))
        (testing "page 6 has one card, and a page with no work is absent"
          (is (= {:extracts 0 :cards 1} (get counts 6)))
          (is (nil? (get counts 5))))
        (testing "cards on the PDF topic have no page"
          (is (= #{4 6} (set (keys counts)))))
        (testing "a chapter PDF reads the counts for its range"
          (let [{[c] :created} (split/split! user (request [4 6 "Ch"]))]
            (is (= {:original-id root :from 4 :to 6 :extracts 3 :cards 4}
                   (split/chapter-note user c)))
            (testing "no note when the original is gone"
              (one "DELETE FROM topics WHERE id=?" root)
              (is (nil? (split/chapter-note user c))))))))))
