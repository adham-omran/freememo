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
         :source-version (version-of (:digest pdf) pages)
         :digest (:digest pdf)}
        {:error "This PDF has no pages to split."}))
    {:error "This PDF is unavailable."}))

(defn part-bytes
  "The bytes of a PDF made from pages `from`..`to` (1-based, inclusive)."
  ^bytes [^bytes bytes from to]
  (with-open [src (Loader/loadPDF bytes)
              out (PDDocument.)
              baos (ByteArrayOutputStream.)]
    (doseq [i (range (dec from) to)]
      (.importPage out (.getPage src (int i))))
    (.save out baos)
    (.toByteArray baos)))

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
  [tx user-id pdf {:keys [from to name]}]
  (let [title (part-title name)
        bytes (part-bytes (:file_data pdf) from to)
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
              created (mapv #(build-part! tx user-id pdf %) (sort-by :from parts))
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
        (commands/bump-channels! user-id #{:tree-mutations :queue-mutations :undo-mutations}))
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
                    {:ok false :error "Could not split the PDF. Nothing was created."}))))
    (catch Exception e
      (log/log-error (str "PDF split failed: " (.getMessage e)))
      {:ok false :error "Could not split the PDF. Nothing was created."})))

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
