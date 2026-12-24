(ns freememo.browser-import
  "Import from the app at `/app/`: two jobs of `freememo.browser-jobs`.

   | Route                          | Takes           | Imports                                     |
   |--------------------------------|-----------------|---------------------------------------------|
   | POST /api/web/jobs/import-pdf  | `job`, `upload` | the PDF that /api/upload-file took before   |
   | POST /api/web/jobs/import-page | `job`, `url`    | the web page, or the PDF, at this address   |

   A job that is done has the new document in `topic`. An import costs no credits, and it
   runs no OCR. The work is that of the Import page of the Electric app
   (`freememo.web-import`), but the document commits with the end of the job. So a browser
   that lost a reply asks for its job, and it never makes a second document."
  (:require [clojure.string :as str]
            [freememo.browser-jobs :as jobs]
            [freememo.import-staging :as staging]
            [freememo.web-import :as web-import]
            [freememo.youtube-url :as youtube-url]
            [taoensso.telemere :as tel]))

(def ^:private answer-within-ms
  "How long the first answer waits for the job. Most imports end in this time, and then the
   browser asks no second question."
  2000)

(defn- imported
  "The end of a job that has the document `id`. `rival` tells that another import made it."
  [{:keys [id rival]}]
  {:state "done" :message (if rival "This page is already in your Library." "Imported.") :topic id})

(defn- end-of
  "The end of the job for a result of `freememo.web-import`. An import that saved a document
   ended before, in `jobs/commit!`."
  [{:keys [ok flow topic-id error code]}]
  (cond
    ok (imported {:id topic-id :rival (= :already-exists flow)})
    :else {:state "failed" :message (or error "The import failed.") :reason code}))

(defn- import-upload!
  "Import the PDF that `freememo.import-staging` keeps under `upload-id`."
  [user-id upload-id commit!]
  (let [{:keys [flow] :as entry} (staging/claim! user-id upload-id)]
    (case flow
      :pdf (web-import/import-pdf!* user-id entry commit!)
      nil {:ok false :error "The uploaded file is not on the server any more. Import it again." :code "no-upload"}
      {:ok false :error "This file is not a PDF." :code "invalid-file-type"})))

(defn- import-page!
  "Import the page at `url`. An address can give a PDF, and it becomes a PDF document."
  [user-id url commit!]
  (if (youtube-url/parse url)
    {:ok false :error "This app cannot import a YouTube video yet."}
    (let [{:keys [flow dispatch upload-id] :as result} (web-import/import-url!* user-id url commit!)]
      (cond
        (not= :staged flow) result
        (= :pdf dispatch) (import-upload! user-id upload-id commit!)
        :else (do (staging/claim! user-id upload-id) ; Nobody asks for these bytes.
                  {:ok false :error "This address gives an EPUB. This app cannot import an EPUB yet."})))))

(defn- run-import! [user-id id import! value]
  (jobs/end! user-id id
    (try
      (end-of (import! user-id value (fn [write!] (jobs/commit! user-id id write! imported))))
      (catch Throwable e
        (tel/error! {:id ::import :data {:user-id user-id :job id}} e)
        (end-of nil)))))

(defn- start-import!
  "The answer to a request that starts an import of `kind`. `parameter` names what it imports."
  [request kind parameter import!]
  (jobs/with-job request
    (fn [user-id id body]
      (let [value (get body parameter)
            !run (atom nil)]
        (if-not (and (string? value) (not (str/blank? value)))
          (jobs/bad-request)
          (do (jobs/start!
                {:user-id user-id :id id :kind kind
                 :cancel! #(jobs/end! user-id id {:state "cancelled"})
                 :begin! #(do (reset! !run (future (run-import! user-id id import! (str/trim value))))
                              nil)})
              (some-> @!run (deref answer-within-ms nil))
              nil))))))

(defn pdf-handler
  "POST /api/web/jobs/import-pdf"
  [request]
  (start-import! request "import-pdf" "upload" import-upload!))

(defn page-handler
  "POST /api/web/jobs/import-page"
  [request]
  (start-import! request "import-page" "url" import-page!))
