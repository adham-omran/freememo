(ns freememo.ocr-jobs
  "Page scan attempts with independent cancellation and deadline guards."
  (:require [freememo.commands :as commands]
            [freememo.logging :as log]
            [freememo.page-ocr :as page]
            [freememo.user-state :as us]
            [freememo.work-run :as run]
            [missionary.core :as m])
  (:import [java.util.concurrent Executors]))

(defonce executor
  (Executors/newFixedThreadPool 3
    (reify java.util.concurrent.ThreadFactory
      (newThread [_ runnable]
        (doto (Thread. runnable "freememo-ocr") (.setDaemon true))))))
(def ^:dynamic *timeout-ms* 30000)

(def busy-message "This page is being scanned already. Wait for the end of that scan.")

(defn new-attempt
  "An attempt for one scan, with its deadline. `start!` makes one if its caller has none."
  []
  (run/start *timeout-ms*))

(defn timed-out
  "The result of an attempt that is past its deadline."
  []
  {:success false :timed-out? true :error "Scan timed out after 30 seconds"})

(defn- settle! [uid key attempt on-settled result]
  (let [owners (us/get-atom uid :scan-runs)
        result (case (run/state attempt)
                 :cancelled {:success false :cancelled? true}
                 :timed-out (timed-out)
                 result)]
    (locking owners
      (when (identical? attempt (get @owners key))
        (cond
          (:success result)
          (do (log/log-info (str "OCR scan complete topic-id=" (first key) " page=" (second key)))
              (commands/bump! uid :scan))
          (:cancelled? result)
          (log/log-info (str "OCR scan cancelled topic-id=" (first key) " page=" (second key)))
          :else
          (do (log/log-info (str "OCR scan failed topic-id=" (first key) " page=" (second key)
                                " error=" (:error result)))
              ;; The error is the :scan activity's :error-fn, so the closed
              ;; row reaches the banner strip; the PDF toolbar reads it too.
              (swap! (us/get-atom uid :ocr-errors) assoc key (:error result))))
        (swap! owners dissoc key)
        (swap! (us/get-atom uid :scan-cancellers) dissoc key)
        (swap! (us/get-atom uid :scan-cancelled) disj key)
        (swap! (us/get-atom uid :scanning-pages) disj key)))
    (when on-settled (on-settled result))))

(defn cancel!
  "Cancel the scan `attempt` of a page. A scan that ended, or another scan of the page, stays as it is."
  [uid doc page-number attempt]
  (let [key [doc page-number]
        owners (us/get-atom uid :scan-runs)]
    (locking owners
      (when (identical? attempt (get @owners key))
        (run/cancel! attempt)
        (swap! (us/get-atom uid :scan-cancelled) conj key)))
    nil))

(defn- own!
  "Make `attempt` the scan of the page `key`. Post: true, or nil when another scan of this page still runs."
  [uid [doc page-number :as key] attempt]
  (let [owners (us/get-atom uid :scan-runs)]
    (locking owners
      (when-not (some-> (get @owners key) run/state (= :active))
        (swap! owners assoc key attempt)
        (swap! (us/get-atom uid :scan-cancelled) disj key)
        (swap! (us/get-atom uid :scanning-pages) conj key)
        (swap! (us/get-atom uid :ocr-errors) dissoc key)
        (swap! (us/get-atom uid :scan-cancellers) assoc key #(cancel! uid doc page-number attempt))
        (log/log-info (str "OCR scan started topic-id=" doc " page=" page-number
                          " run=" (:id attempt)))
        true))))

(defn start!
  "Scan a page of the PDF `doc` on a thread of `executor`, and save its text.
   A page has one scan at a time, because each scan costs credits. A scan that was cancelled, or that is
   past its deadline, does not hold up the next one.
   `hooks` is for a caller that follows the scan. Each key can be absent:
     :run         the attempt, from `new-attempt`
     :on-asked    runs after the render of the page. The attempt is read one more time after it. If it still
                  runs, the model gets the page.
     :commit!     runs the page write that it gets, in its own transaction if it gives one, and can refuse it
     :on-settled  gets the result of the scan, one time
   Post: nil, or {:success false :error S} when the page has a scan already. No hook runs then."
  [uid doc page-number enc-key dpi & [{:keys [on-asked commit! on-settled] :as hooks}]]
  (let [key [doc page-number]
        attempt (or (:run hooks) (new-attempt))
        commit! (or commit! (fn [write!] (write!)))
        settle! (partial settle! uid key attempt on-settled)]
    (if-not (own! uid key attempt)
      {:success false :error busy-message}
      (do ((m/via executor
             (case (run/state attempt)
               :active (page/extract-page-text uid doc page-number enc-key dpi
                         {:ask? (fn []
                                  (when on-asked (on-asked))
                                  (= :active (run/state attempt)))
                          :cancelled? #(= :cancelled (run/state attempt))
                          :commit! (fn [write!] (run/commit! attempt #(commit! write!)))})
               :timed-out (timed-out)
               {:success false :cancelled? true}))
           settle!
           #(settle! {:success false :error (.getMessage ^Throwable %)}))
          (us/work-started! uid)
          nil))))
