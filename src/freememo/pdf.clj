(ns freememo.pdf
  "Business logic for PDF document management."
  (:require
    [freememo.db :as db]
    [freememo.ocr :as ocr]
    [freememo.quota :as quota]
    [taoensso.telemere :as tel]))

(defn pdf-magic-bytes?
  "True iff bytes start with %PDF- (the PDF file header)."
  [^bytes b]
  (and (>= (alength b) 5)
    (= (byte 0x25) (aget b 0))   ;; %
    (= (byte 0x50) (aget b 1))   ;; P
    (= (byte 0x44) (aget b 2))   ;; D
    (= (byte 0x46) (aget b 3))   ;; F
    (= (byte 0x2D) (aget b 4)))) ;; -

(defn save-pdf
  "Make a PDF document of `file-bytes`.
   Pre:  `commit!`, if given, takes `write!`, runs it with a transaction and gives its result.
         It can refuse, and it then gives {:success false :error S} and runs nothing.
   Post: {:success true :id N}, or {:success false :error S :code C?} and no document."
  [user-id filename file-bytes & [commit!]]
  (try
    (let [file-size (alength file-bytes)]
      (cond
        (not (pdf-magic-bytes? file-bytes))
        {:success false :error "Not a valid PDF file" :code "invalid-file-type"}

        :else
        (let [page-count (ocr/get-page-count file-bytes)
              saved (fn [topic] {:success true :id (:topics/id topic)})]
          ;; No bump here: callers are command boundaries and bump
          ;; :import-document (freememo.commands single-authority rule).
          (if commit!
            (commit! #(saved (db/create-pdf-topic-tx! % user-id filename file-bytes file-size page-count)))
            (saved (db/create-pdf-topic! user-id filename file-bytes file-size page-count))))))
    (catch clojure.lang.ExceptionInfo e
      (let [data (ex-data e)]
        (if (quota/quota-error? data)
          (case (:reason data)
            :file-too-large {:success false
                             :error (str "File exceeds per-file limit (" (:limit data) " bytes)")
                             :code "file-too-large"
                             :limit (:limit data) :incoming (:incoming data)}
            :over-quota {:success false
                         :error "Storage quota exceeded — delete documents to free space"
                         :code "over-quota"
                         :used (:used data) :limit (:limit data) :incoming (:incoming data)})
          (do (tel/error! {:id ::save-pdf} e)
              {:success false :error (str "Failed to save PDF: " (.getMessage e))}))))
    (catch Exception e
      (tel/error! {:id ::save-pdf} e)
      {:success false :error (str "Failed to save PDF: " (.getMessage e))})))

(defn list-pdfs [user-id]
  (try
    (let [docs (db/get-root-topics user-id)]
      {:success true :documents docs})
    (catch Exception e
      (tel/error! {:id ::list-pdfs} e)
      {:success false :error "Failed to load PDFs"})))

(defn delete-pdf [user-id id]
  (try
    (db/delete-topic-for-user! user-id id)
    ;; No bump here: a calling command boundary bumps (single-authority rule).
    {:success true}
    (catch Exception e
      (tel/error! {:id ::delete-pdf} e)
      {:success false :error "Failed to delete PDF"})))
