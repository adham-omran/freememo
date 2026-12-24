(ns freememo.pdf-split
  "Split a PDF into chapter PDFs.
   Contract: the session user id authorizes every call.
   `split!` runs in one transaction. It locks the original, compares the source
   version that the wizard opened on, then makes one PDF per part, dismisses the
   original PDF topic only and writes one undo entry. An error leaves no row,
   no byte count and no undo entry. See plans/pdf-chapter-split-wizard.md."
  (:require [clojure.string :as str]
            [freememo.commands :as commands]
            [freememo.db :as db]
            [freememo.input-check :as input]
            [freememo.logging :as log]
            [freememo.quota :as quota]
            [freememo.undo-window :as undo-window]
            [freememo.user-state :as us]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import [java.io ByteArrayOutputStream]
           [org.apache.pdfbox Loader]
           [org.apache.pdfbox.pdmodel PDDocument]))

(def ^:private row-options {:builder-fn rs/as-unqualified-maps})

(def ^:private source-sql
  "SELECT t.id, t.title, t.priority, t.dismissed, t.source_id,
          encode(sha256(f.file_data), 'hex') AS digest, f.file_data
   FROM topics t JOIN topic_files f ON f.topic_id = t.id AND f.role = 'main'
   WHERE t.id = ? AND t.user_id = ? AND t.kind = 'pdf' AND t.parent_id IS NULL
     AND t.status IS DISTINCT FROM 'hidden' AND t.staged_delete_id IS NULL
     AND octet_length(f.file_data) > 0")

(def ^:private counts-sql
  "Extracts and cards per page of the PDF root `?`. The walk stops at a staged
   delete, so its subtree is left out. Cards on the PDF topic have no page."
  "WITH RECURSIVE sub AS (
     SELECT id, page_number AS page, false AS extract FROM topics
      WHERE parent_id = ? AND kind = 'page' AND staged_delete_id IS NULL
     UNION ALL
     SELECT c.id, s.page, c.is_extract IS TRUE FROM topics c JOIN sub s ON c.parent_id = s.id
      WHERE c.staged_delete_id IS NULL)
   SELECT page, count(*) FILTER (WHERE extract) AS extracts,
          (SELECT count(*) FROM flashcards f JOIN sub s2 ON s2.id = f.topic_id
            WHERE s2.page = sub.page) AS cards
   FROM sub GROUP BY page HAVING count(*) FILTER (WHERE extract) > 0
      OR EXISTS (SELECT 1 FROM flashcards f JOIN sub s2 ON s2.id = f.topic_id WHERE s2.page = sub.page)")

(defn original-counts
  "{page-number {:extracts n :cards m}} for the pages of PDF `root` that have
   work. Pages with none are absent. Staged deletes are left out."
  [user-id root]
  (if (jdbc/execute-one! db/ds ["SELECT 1 FROM topics WHERE id = ? AND user_id = ?" root user-id])
    (into {}
      (map (fn [{:keys [page extracts cards]}] [page {:extracts extracts :cards cards}]))
      (jdbc/execute! db/ds [counts-sql root] row-options))
    {}))

(defn chapter-note
  "For a chapter PDF with work on its range of a live original:
   {:original-id :from :to :extracts :cards}. Otherwise nil."
  [user-id topic-id]
  (when-let [{:keys [pdf_split_source_id pdf_split_first_page n]}
             (jdbc/execute-one! db/ds
               ["SELECT t.pdf_split_source_id, t.pdf_split_first_page,
                        (SELECT count(*) FROM topics p WHERE p.parent_id = t.id AND p.kind = 'page') AS n
                 FROM topics t JOIN topics o ON o.id = t.pdf_split_source_id
                 WHERE t.id = ? AND t.user_id = ? AND t.pdf_split_first_page IS NOT NULL
                   AND o.user_id = ? AND o.staged_delete_id IS NULL"
                topic-id user-id user-id] row-options)]
    (let [from pdf_split_first_page to (+ from (dec n))
          in-range (filter (fn [[p _]] (<= from p to)) (original-counts user-id pdf_split_source_id))
          extracts (reduce + (map (comp :extracts val) in-range))
          cards (reduce + (map (comp :cards val) in-range))]
      (when (pos? (+ extracts cards))
        {:original-id pdf_split_source_id :from from :to to :extracts extracts :cards cards}))))

(defn- version-of
  "The PDF digest plus a hash of the page inventory. A replaced or renumbered
   page changes it even when the byte length and page count agree."
  [digest pages]
  (let [ids (mapv (juxt :page_number :id) pages)
        hash (.digest (java.security.MessageDigest/getInstance "SHA-256")
               (.getBytes (pr-str ids) "UTF-8"))]
    (str digest "-" (format "%064x" (BigInteger. 1 hash)))))

(defn- page-rows [conn root lock?]
  (jdbc/execute! conn
    [(str "SELECT id, page_number FROM topics WHERE parent_id = ? AND kind = 'page'
           ORDER BY page_number" (when lock? " FOR SHARE"))
     root] row-options))

(defn source
  "What the wizard needs to open on a PDF: {:root :title :total :source-version :digest},
   or {:error msg}. Read only."
  [user-id root]
  (if-let [pdf (jdbc/execute-one! db/ds [source-sql root user-id] row-options)]
    (let [pages (page-rows db/ds root false)]
      (if (and (seq pages) (= (count pages) (apply max (map :page_number pages))))
        {:root root :title (:title pdf) :total (count pages)
         :counts (original-counts user-id root)
         :source-version (version-of (:digest pdf) pages)
         :digest (:digest pdf)}
        {:error "This PDF has no pages to split."}))
    {:error "This PDF is unavailable."}))

(defn part-bytes
  "The bytes of a PDF made from pages `from`..`to` (1-based, inclusive) of the
   open document `src`. The caller loads the source once for all its parts."
  ^bytes [^PDDocument src from to]
  (with-open [out (PDDocument.)
              baos (ByteArrayOutputStream.)]
    (doseq [i (range (dec from) to)]
      (.importPage out (.getPage src (int i))))
    (.save out baos)
    (.toByteArray baos)))

(def ^:private split-channels #{:tree-mutations :queue-mutations :undo-mutations})

(def ^:private split-failed "Could not split the PDF. Nothing was created.")

(defn- invalid [msg] (throw (ex-info msg {:invalid? true})))

(defn- check-parts! [parts total]
  (when-not (seq parts) (invalid "Select at least one part."))
  (let [parts (sort-by :from parts)]
    (doseq [{:keys [from to name]} parts]
      (when-not (and (integer? from) (integer? to) (<= 1 from to total))
        (invalid "A part has pages outside the PDF."))
      (when (str/blank? name)
        (invalid "Every part needs a name.")))
    (doseq [[a b] (partition 2 1 parts)]
      (when (>= (:to a) (:from b)) (invalid "Two parts share a page.")))))

(defn- part-title [name]
  (let [t (input/prettify-title (input/sanitize-title name))]
    (subs t 0 (min input/title-max (count t)))))

(defn- build-part!
  "Make one chapter PDF inside `tx`. Returns its topic id."
  [tx user-id pdf ^PDDocument src {:keys [from to name]}]
  (let [title (part-title name)
        bytes (part-bytes src from to)
        id (:topics/id (db/create-pdf-topic-tx! tx user-id title bytes (alength bytes) (inc (- to from))))]
    ;; The import made a bare bibliography row. Replace it with a copy of the
    ;; original's. This is not a harvest, and nothing marks it for the prompt.
    (when (:source_id pdf)
      (jdbc/execute! tx
        ["UPDATE sources s SET csl_type = o.csl_type, csl = o.csl, url = o.url,
                 container_title = o.container_title
          FROM sources o WHERE o.id = ? AND s.id = (SELECT source_id FROM topics WHERE id = ?)"
         (:source_id pdf) id]))
    (jdbc/execute! tx
      ["UPDATE sources SET title = (SELECT title FROM topics WHERE id = ?)
        WHERE id = (SELECT source_id FROM topics WHERE id = ?)" id id])
    (jdbc/execute! tx
      ["UPDATE topics SET priority = ?, pdf_split_source_id = ?, pdf_split_first_page = ?
        WHERE id = ?" (:priority pdf) (:id pdf) from id])
    ;; Page text only. No OCR and no paid call.
    (jdbc/execute! tx
      ["UPDATE topics n SET content = o.content, content_text = o.content_text
        FROM topics o
        WHERE n.parent_id = ? AND n.kind = 'page'
          AND o.parent_id = ? AND o.kind = 'page' AND o.page_number = n.page_number + ? - 1
          AND o.content IS NOT NULL"
       id (:id pdf) from])
    id))

(defn- split-tx! [tx user-id {:keys [root source-version parts]}]
  (if-let [pdf (jdbc/execute-one! tx [(str source-sql " FOR UPDATE OF t, f") root user-id] row-options)]
    (let [pages (page-rows tx root true)]
      (if (not= source-version (version-of (:digest pdf) pages))
        {:ok false :stale? true
         :error "The PDF changed since you opened the wizard. Open it again."}
        (let [_ (check-parts! parts (count pages))
              created (with-open [src (Loader/loadPDF ^bytes (:file_data pdf))]
                        (mapv #(build-part! tx user-id pdf src %) (sort-by :from parts)))
              was-dismissed? (boolean (:dismissed pdf))]
          (when-not was-dismissed?
            (db/dismiss-topic-only-tx! tx user-id root))
          {:ok true :created created
           :undo-id (db/insert-undo-entry-raw! tx user-id "split-pdf" "document" created
                      {:source-topic-id root :created-ids created
                       :was-dismissed? was-dismissed?})})))
    {:ok false :error "This PDF is unavailable."}))

(defn- run-split! [user-id request]
  (try
    (let [result (jdbc/with-transaction [tx db/ds]
                   (split-tx! tx user-id request))]
      (when (:ok result)
        (try (db/prune-undo-log! db/ds user-id)
             (catch Exception e
               (log/log-error (str "PDF split undo cleanup failed: " (.getMessage e)))))
        (commands/bump-channels! user-id split-channels))
      result)
    (catch clojure.lang.ExceptionInfo e
      (let [data (ex-data e)]
        (cond
          (:invalid? data) {:ok false :error (.getMessage e)}
          (quota/quota-error? data)
          {:ok false :over-quota? true
           :error (if (= :file-too-large (:reason data))
                    "A chapter is larger than your per-file limit."
                    "Storage quota exceeded. Delete documents to free space, then split again.")}
          :else (do (log/log-error (str "PDF split failed: " (.getMessage e)))
                    {:ok false :error split-failed}))))
    (catch Exception e
      (log/log-error (str "PDF split failed: " (.getMessage e)))
      {:ok false :error split-failed})))

(defn- publish! [user-id run-id entry]
  (swap! (us/get-atom user-id :pdf-split-runs) assoc run-id entry)
  (us/work-started! user-id))

(defn split!
  "Pre: user-id comes from the session. request is {:root id :source-version v
   :parts [{:from :to :name}]}, pages 1-based and inclusive.
   Post: {:ok true :created [ids in part order] :undo-id id}, or
   {:ok false :error msg} with :stale? or :over-quota? when that is the cause.
   Invariant: an error creates nothing. The split shows in Activity while it runs."
  [user-id request]
  (let [run-id (str (random-uuid))]
    (publish! user-id run-id {:phase "Splitting"})
    (let [result (try (run-split! user-id request)
                      (catch Throwable t
                        (publish! user-id run-id {:phase "Splitting" :outcome "failure"
                                                  :error (.getMessage t)})
                        (throw t)))]
      (publish! user-id run-id
        (cond-> {:phase "Splitting" :outcome (if (:ok result) "success" "failure")}
          (not (:ok result)) (assoc :error (:error result))))
      result)))

(defn- new-work-title
  "The title of the first chapter PDF in `ids` that holds a card or an extract,
   or nil. Every extract and card counts: a chapter PDF starts with none."
  [tx ids]
  (:title
    (jdbc/execute-one! tx
      ["WITH RECURSIVE sub AS (
          SELECT id, id AS root FROM topics WHERE id = ANY(?)
          UNION ALL
          SELECT c.id, s.root FROM topics c JOIN sub s ON c.parent_id = s.id)
        SELECT t.title FROM topics t
        WHERE t.id = ANY(?)
          AND (EXISTS (SELECT 1 FROM sub s JOIN topics e ON e.id = s.id
                       WHERE s.root = t.id AND e.is_extract)
               OR EXISTS (SELECT 1 FROM flashcards f
                          WHERE f.root_topic_id = t.id
                             OR f.topic_id IN (SELECT id FROM sub WHERE root = t.id)))
        ORDER BY t.id LIMIT 1"
       (long-array ids) (long-array ids)] row-options)))

(defn- undo-tx! [tx user-id entry-id]
  (let [entry (db/lock-split-pdf-undo tx user-id entry-id)]
    (cond
      (nil? entry) {:ok false :error "Action not found"}
      (:undone_at entry) {:ok true :nothing? true}
      (not (:live entry)) {:ok false :error undo-window/ended}
      :else
      (let [{:keys [source-topic-id created-ids was-dismissed?]} (:snapshot entry)
            rows (jdbc/execute! tx
                   ["SELECT id, staged_delete_id FROM topics WHERE id = ANY(?) AND user_id = ?
                     ORDER BY id FOR UPDATE"
                    (long-array created-ids) user-id] row-options)
            ids (mapv :id rows)
            ;; Staging a delete already gave back that chapter's bytes.
            live-ids (mapv :id (remove :staged_delete_id rows))]
        (if-let [title (new-work-title tx ids)]
          {:ok false
           :error (str "Undo split stopped. \"" title "\" has cards or extracts that you made after the split. "
                    "Delete them first, or keep the chapter PDFs.")}
          (let [bytes (reduce + 0 (map #(db/subtree-file-bytes tx %) live-ids))]
            (when (seq ids)
              (let [cards (jdbc/execute! tx
                            ["SELECT * FROM flashcards WHERE topic_id = ANY(?) OR root_topic_id = ANY(?)"
                             (long-array ids) (long-array ids)] row-options)
                    source-ids (mapv :source_id
                                 (jdbc/execute! tx
                                   ["SELECT source_id FROM topics WHERE id = ANY(?) AND source_id IS NOT NULL"
                                    (long-array ids)] row-options))]
                (db/record-anki-tombstones! tx user-id cards)
                (jdbc/execute! tx ["DELETE FROM topics WHERE id = ANY(?) AND user_id = ?"
                                   (long-array ids) user-id])
                (jdbc/execute! tx
                  ["DELETE FROM sources s WHERE s.id = ANY(?) AND s.user_id = ?
                    AND NOT EXISTS (SELECT 1 FROM topics t WHERE t.source_id = s.id)"
                   (long-array source-ids) user-id])))
            (db/release-bytes-tx! tx user-id bytes)
            (when-not was-dismissed?
              (db/undismiss-topic-only-tx! tx user-id source-topic-id))
            (jdbc/execute! tx ["UPDATE undo_log SET undone_at = now() WHERE id = ?" entry-id])
            {:ok true :deleted-topic-ids ids}))))))

(defn undo!
  "Reverse a split in one transaction. Pre: user-id comes from the session and
   entry-id names a `split-pdf` undo entry.
   Post: {:ok true :deleted-topic-ids ids} after it deletes the chapter PDFs,
   gives their bytes back, records Anki tombstones, undismisses the original
   only when the split dismissed it and stamps the entry undone.
   {:ok true :nothing? true} when already undone. {:ok false :error msg}
   when the window ended or a chapter PDF holds new cards or extracts.
   Invariant: an error changes nothing, and new work is never deleted."
  [user-id entry-id]
  (let [result (jdbc/with-transaction [tx db/ds]
                 (undo-tx! tx user-id entry-id))]
    (when (and (:ok result) (not (:nothing? result)))
      (commands/bump-channels! user-id split-channels))
    result))
