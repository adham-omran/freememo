(ns freememo.browser-scan
  "The OCR scan of a PDF page from the app at `/app/`: a job of `freememo.browser-jobs`.

   POST /api/web/jobs/scan-page takes `job` and `topic`, the topic of the page. The text of the
   scan takes the place of the text of that page. The model, the prompt and the scan quality are
   those of the account. The work is that of Scan Page in the Electric app (`freememo.ocr-jobs`),
   so the credit gate, the deadline and the Activity monitor are too."
  (:require [freememo.browser-jobs :as jobs]
            [freememo.db :as db]
            [freememo.ocr-jobs :as ocr-jobs]
            [freememo.settings :as settings]
            [freememo.work-run :as run]
            [next.jdbc :as jdbc]))

(defn- failed [error]
  (jobs/failed error "Could not scan this page."))

(def ^:private gone {:success false :error "This page is not on the server any more."})

(defn- page-of
  "The PDF page that the topic `topic-id` is: {:doc N :page N}, or {:error S} when this account
   cannot scan it."
  [user-id topic-id]
  (let [topic (when (db/owns-topic? user-id topic-id) (db/get-topic topic-id))
        doc (:topics/parent_id topic)]
    (cond
      (or (nil? topic) (:topics/staged_delete_id topic))
      gone

      (not (and (= "page" (:topics/kind topic)) (:topics/page_number topic)
             (= "pdf" (:topics/kind (db/get-topic doc)))))
      {:error "Only a page of a PDF can be scanned."}

      (not (db/topic-file-exists? doc))
      {:error "This PDF has no file on the server."}

      :else {:doc doc :page (:topics/page_number topic)})))

(defn- in-page
  "`commit!`, for a write to the page `topic-id`. The write makes a page that is absent, so without
   this a page that a sync deleted during the scan would come back."
  [commit! topic-id]
  (fn [write!]
    (commit! (fn [tx]
               (if (jdbc/execute-one! tx ["SELECT 1 FROM topics WHERE id = ? FOR UPDATE" topic-id])
                 (write! tx)
                 gone)))))

(defn start-handler
  "POST /api/web/jobs/scan-page"
  [request]
  (jobs/with-job request
    (fn [user-id id {:strs [topic]}]
      (if-not (integer? topic)
        (jobs/bad-request)
        (let [{:keys [doc page] :as target} (page-of user-id topic)
              attempt (ocr-jobs/new-attempt)
              !asked (atom false)]
          (jobs/start-run!
            {:user-id user-id :id id :kind "scan-page" :attempt attempt
             :begin! (fn [hooks]
                       (if (:error target)
                         (failed target)
                         (some-> (ocr-jobs/start! user-id doc page nil (settings/get-scan-dpi user-id)
                                   (-> hooks
                                     (update :commit! in-page topic)
                                     (assoc :on-asked #(reset! !asked true))))
                           failed)))
             :cancel! #(ocr-jobs/cancel! user-id doc page attempt)
             :asked? #(deref !asked)
             ;; The OCR call has no limit of its own, and nothing can stop it. The text of a scan that
             ;; is past its deadline is never saved, so the job does not wait for the call.
             :settled #(when (= :timed-out (run/state attempt)) (failed (ocr-jobs/timed-out)))
             :done (fn [_] {:state "done" :message (str "Scanned page " page ".")})
             :failed failed}))))))
