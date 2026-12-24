(ns freememo.page-ocr
  "Business logic for PDF page OCR operations."
  (:require
   [freememo.db :as db]
   [freememo.ocr :as ocr]
   [freememo.ocr-models :as ocr-models]
   [freememo.text :as text]
   [taoensso.telemere :as tel])
  (:import
   [java.util.concurrent Semaphore]))

(def empty-text-message "No text extracted — try OCR")

(defn extract-page-text
  "Extract text from a specific page of a PDF topic and save to database.
   topic-id is the root PDF topic ID.
   Returns {:success true :text ...} or {:success false :error ...}
   DPI defaults to 150 if not provided.
   `:commit!` receives the final write thunk. Attempt owners use it to serialize
   cancellation and deadline checks with the page write. The thunk can get a
   transaction, and the page write is then a part of it.
   `:ask?` is the last question before the model gets the page (`ocr/extract-text`).

   `:cancelled?` is a 0-arity predicate consulted immediately BEFORE the save,
   and that placement is the whole of it. Cancelling a scan cannot abort the OCR
   request: it goes through clj-http, whose socket read ignores
   `Thread.interrupt()`, so missionary's cancellation of the surrounding task
   leaves the call running to completion. Worse, the `catch Exception` below
   swallows the `InterruptedException` too — so without this check the request
   finished and OVERWROTE the page the user had just asked to abandon.

   What cancelling therefore means here: the model call is already paid for and
   cannot be recalled, but the page is left alone. That is the part the user
   asked for. Same cooperative shape as card generation, which cannot stop an
   in-flight LLM call either.

   Post: {:success false :cancelled? true} when cancelled before the save, and
         the page is NOT written."
  ([user-id topic-id page-number enc-key]
   (extract-page-text user-id topic-id page-number enc-key 150 {}))
  ([user-id topic-id page-number enc-key dpi]
   (extract-page-text user-id topic-id page-number enc-key dpi {}))
  ([user-id topic-id page-number enc-key dpi {:keys [ask? cancelled? commit!]}]
   (try
     (let [file-row (db/get-topic-file topic-id)]
       (if-not file-row
         {:success false :error "Document not found"}
         (let [pdf-bytes (:topic_files/file_data file-row)
               result (ocr/extract-text user-id topic-id pdf-bytes (dec page-number) enc-key dpi
                        (or ask? (constantly true)))]
           (cond
             ;; Checked after the call and before the write, because that is the
             ;; only point between them where cancellation can still be honoured.
             (and cancelled? (cancelled?))
             (do (tel/log! {:level :info :id ::extract-page-text-cancelled
                            :data {:user-id user-id :topic-id topic-id :page page-number}}
                   "Page scan cancelled before save")
               {:success false :cancelled? true :error "Scan cancelled"})

             (:success result)
             (let [save! (fn [& [tx]]
                           (db/save-page-text! (or tx db/ds) topic-id page-number (:text result))
                           {:success true :text (:text result)})]
               (if commit! (commit! save!) (save!)))

             :else result))))
     (catch Exception e
       (tel/error! {:id ::extract-page-text} e)
       {:success false :error (str "Failed to extract text: " (.getMessage e))}))))

(defonce ^:private compare-ocr-limiter
  ;; Caps concurrent compare-modal OCR API calls (fan-out bound). The modal runs
  ;; one call per allowed model; unbounded, N models hit OpenRouter — and the JVM
  ;; heap — all at once. 2 keeps the compare feeling live without a stampede.
  (Semaphore. 2))

(defn prepare-compare-page
  "Load the topic file ONCE and render page `page-number` (1-based) into the OCR
   encodings the `model-ids` need, decoding the PDF a single time. Shared across
   the compare modal's models, so the document is read+decoded once per open — not
   once per model.
   Pre:  topic-id has a 'main' file; 1 <= page-number <= page count; dpi > 0.
   Post: {:success true :prepared {:image-url .. :pdf-file-b64 ..}}
         | {:success false :error msg}. The :prepared payload stays server-side."
  [topic-id model-ids page-number dpi]
  (try
    (let [file-row (db/get-topic-file topic-id)]
      (if-not file-row
        {:success false :error "Document not found"}
        (let [shapes (into #{} (keep #(:shape (ocr-models/resolve-model %)) model-ids))]
          {:success true
           :prepared (ocr/prepare-ocr-page (:topic_files/file_data file-row)
                       (dec page-number) dpi shapes)})))
    (catch Exception e
      (tel/error! {:id ::prepare-compare-page} e)
      {:success false :error (str "Failed to render page: " (.getMessage e))})))

(defn ocr-preview-prepared
  "Run one model's OCR on an already-rendered page WITHOUT saving (bills the call,
   like a normal scan). Bounded by `compare-ocr-limiter` so the modal's N models
   don't OCR all at once.
   Pre:  `prepared` (from prepare-compare-page) carries model-id's shape encoding.
   Post: {:success true :text html} | {:success false :error msg}."
  [user-id model-id prepared]
  (try
    (.acquire compare-ocr-limiter)
    (try
      (ocr/extract-text-with-model user-id model-id prepared)
      (finally (.release compare-ocr-limiter)))
    (catch Exception e
      (tel/error! {:id ::ocr-preview-prepared} e)
      {:success false :error (str "Failed to OCR: " (.getMessage e))})))

(defn compare-ocr-page
  "OCR page `page-number` (1-based) of `topic-id` with every model in `model-ids`,
   for the compare modal. Renders the page ONCE (prepare-compare-page) and shares
   it across models (C); each model runs concurrently but bounded by
   `compare-ocr-limiter` (B). WITHOUT saving; each model call bills like a scan.
   Pre:  topic-id has a 'main' file; 1 <= page-number <= page count.
   Post: a vector of {:model-id id :result {:success ..}} in `model-ids` order."
  [user-id topic-id model-ids page-number dpi]
  (let [prep (prepare-compare-page topic-id model-ids page-number dpi)]
    (if-not (:success prep)
      (mapv (fn [mid] {:model-id mid :result prep}) model-ids)
      (let [prepared (:prepared prep)]
        (->> model-ids
          (mapv (fn [mid]
                  (future {:model-id mid
                           :result (ocr-preview-prepared user-id mid prepared)})))
          (mapv deref))))))

(defn extract-page-text-pdfbox
  "Extract text from a page via PDFBox (no LLM). Wraps the result in <p> blocks
   and saves to the page topic. Returns {:success false :error ...} when no text
   could be extracted (typical for scanned PDFs without a text layer)."
  [topic-id page-number]
  (try
    (let [file-row (db/get-topic-file topic-id)]
      (if-not file-row
        {:success false :error "Document not found"}
        (let [pdf-bytes (:topic_files/file_data file-row)
              result (ocr/extract-text-pdfbox pdf-bytes page-number)]
          (if-not (:success result)
            result
            (let [html (-> (:text result)
                         text/normalize-extracted-text
                         text/text->paragraph-html)]
              (if (clojure.string/blank? html)
                {:success false :error empty-text-message}
                (do
                  (db/save-page-text! topic-id page-number html)
                  {:success true :text html})))))))
    (catch Exception e
      (tel/error! {:id ::extract-page-text-pdfbox} e)
      {:success false :error (str "Failed to extract text: " (.getMessage e))})))

(defn save-pdfjs-text!
  "Persist text already extracted client-side via PDF.js. Wraps in <p> blocks
   and saves. Returns {:success false :error ...} when the input is empty after
   normalization (e.g., scanned page with no text layer)."
  [topic-id page-number raw-text]
  (try
    (let [html (-> raw-text
                 text/normalize-extracted-text
                 text/text->paragraph-html)]
      (if (clojure.string/blank? html)
        {:success false :error empty-text-message}
        (do
          (db/save-page-text! topic-id page-number html)
          {:success true :text html})))
    (catch Exception e
      (tel/error! {:id ::save-pdfjs-text!} e)
      {:success false :error (str "Failed to save text: " (.getMessage e))})))

(defn preview-pdfbox-html
  "Extract a page's text via PDFBox → normalized paragraph HTML, WITHOUT saving.
   For the Copy-text compare modal (Remote/B). Returns {:success true :text html}
   or {:success false :error ...} (e.g. scanned page, no text layer)."
  [topic-id page-number]
  (try
    (let [file-row (db/get-topic-file topic-id)]
      (if-not file-row
        {:success false :error "Document not found"}
        (let [result (ocr/extract-text-pdfbox (:topic_files/file_data file-row) page-number)]
          (if-not (:success result)
            result
            (let [html (-> (:text result) text/normalize-extracted-text text/text->paragraph-html)]
              (if (clojure.string/blank? html)
                {:success false :error empty-text-message}
                {:success true :text html}))))))
    (catch Exception e
      (tel/error! {:id ::preview-pdfbox-html} e)
      {:success false :error (str "Failed to extract text: " (.getMessage e))})))

(defn preview-pdfjs-html
  "Normalize PDF.js raw text (extracted client-side) → paragraph HTML, WITHOUT
   saving. For the Copy-text compare modal (Client/A). Same shape as above."
  [raw-text]
  (try
    (let [html (-> (or raw-text "") text/normalize-extracted-text text/text->paragraph-html)]
      (if (clojure.string/blank? html)
        {:success false :error empty-text-message}
        {:success true :text html}))
    (catch Exception e
      (tel/error! {:id ::preview-pdfjs-html} e)
      {:success false :error (str "Failed to normalize text: " (.getMessage e))})))

(defn get-page-text
  "Retrieve saved OCR text for a page."
  [parent-id page-number]
  (try
    (if-let [page (db/get-page-text parent-id page-number)]
      {:success true :text (or (:topics/content page) "")}
      {:success false :error "Page not found"})
    (catch Exception e
      (tel/error! {:id ::get-page-text :data {:parent-id parent-id :page-number page-number}} e)
      {:success false :error (.getMessage e)})))

(defn list-extracted-pages
  "List all pages that have been OCR processed for a document."
  [parent-id]
  (try
    (let [pages (db/list-pages parent-id)]
      {:success true :pages pages})
    (catch Exception e
      (tel/error! {:id ::list-extracted-pages :data {:parent-id parent-id}} e)
      {:success false :error (.getMessage e)})))

(defn save-page-html-impl
  "Save edited OCR text (as HTML) for a page. Returns {:success true} or {:success false :error msg}."
  [parent-id page-number html]
  (try
    (db/save-page-text! parent-id page-number html)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-page-html-impl} e)
      {:success false :error "Failed to save text"})))
