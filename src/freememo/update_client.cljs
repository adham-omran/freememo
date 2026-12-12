(ns freememo.update-client
  "Check the active release even when this tab still uses the previous server."
  (:require [clojure.string :as str]
            [hyperfiddle.electric-client3 :as electric-client]
            [freememo.learn-resume :as resume]
            [freememo.release-order :as order]
            [freememo.update-guard :as guard]))

(defn- pinned-api? [url]
  (let [target (js/URL. url js/location.href)
        path (.-pathname target)]
    (and (= (.-origin target) js/location.origin)
         (str/starts-with? path "/api/")
         (not= path "/api/release"))))

(defn pin-api! [build]
  ;; Both fetch and XHR carry uploads. Keep external and desktop calls intact.
  (let [fetch! (.-fetch js/window)
        proto (.-prototype js/XMLHttpRequest)
        open! (.-open proto)]
    (set! (.-fetch js/window)
      (fn [resource options]
        (let [request? (instance? js/Request resource)]
          (if (pinned-api? (if request? (.-url resource) resource))
            (let [headers (js/Headers. (or (some-> options .-headers)
                                           (when request? (.-headers resource))
                                           #js {}))]
              (.set headers "X-FreeMemo-Build" build)
              (.call fetch! js/window resource (js/Object.assign #js {} options #js {:headers headers})))
            (.call fetch! js/window resource options)))))
    (set! (.-open proto)
      (fn [method url async user password]
        (this-as xhr
          (.call open! xhr method url (if (undefined? async) true async) user password)
          (when (pinned-api? url)
            (.setRequestHeader xhr "X-FreeMemo-Build" build)))))))

(defonce !hidden-at (atom nil))
(defonce !released? (atom false))

(defn- idle? [] (guard/idle? @!hidden-at (.now js/Date)))

(defn- pause! [idle?]
  (when (and (nil? (guard/blocker idle?)) (resume/prepare-reload!))
    (set! (.-inert js/document.body) true)
    true))

(defn end-pause! []
  (set! (.-inert js/document.body) false))

(defn vote! [_request]
  (boolean (pause! (idle?))))

(defn- reload! [] (.reload js/location))

(defn- switch! [!state action]
  (case action
    :reload
    (if-let [reason (guard/blocker false)]
      (swap! !state assoc :message reason)
      (reload!))

    :idle
    (when (and js/document.hidden (idle?) (pause! true))
      (reset! !released? true))

    :return
    (when (and (not js/document.hidden)
               (< (.now js/Date) (get @!state :return-until 0))
               (pause! true))
      (reload!))
    nil))

(defn check! [!state running action]
  (let [id (random-uuid)
        failed! (fn []
                  (when (and (= :reload action) (= id (:request @!state)))
                    (swap! !state assoc :message "Could not check the update. Try again.")))]
    (swap! !state assoc :request id)
    (-> (js/fetch "/api/release" #js {:cache "no-store"})
        (.then (fn [response] (when (.-ok response) (.json response))))
        (.then (fn [target]
                 (when (= id (:request @!state))
                   (let [v (some-> target (aget "release"))
                         previous (:available @!state)]
                     (cond
                       (not (order/parse-version v))
                       (failed!)

                       (order/newer? v running)
                       (do
                         (when (not= v previous)
                           (swap! !state assoc :available v :message nil))
                         (when (or (not= :reload action) (= v previous))
                           (switch! !state action)))

                       :else (swap! !state dissoc :available :message))))))
        (.catch failed!))))

(defn monitor! [!state running]
  (let [hosted? (some? (order/parse-version running))
        cancel! #(swap! !state dissoc :return-until)
        poll! #(when (and hosted? (not @!released?)
                          (>= (.now js/Date) (get @!state :return-until 0))
                          (or (not js/document.hidden) (idle?)))
                 (check! !state running (when js/document.hidden :idle)))
        visibility! (fn []
                      (if js/document.hidden
                        (do (cancel!) (reset! !hidden-at (.now js/Date)))
                        (let [idle (idle?)]
                          (reset! !hidden-at nil)
                          (cond
                            @!released? (reload!)
                            (and hosted? idle (nil? (guard/blocker true)))
                            ;; A suspended timer may never fire. The first interaction
                            ;; cancels this check so a slow reply cannot interrupt work.
                            (do
                              (swap! !state assoc :return-until (+ (.now js/Date) 3000))
                              (check! !state running :return))
                            :else (poll!)))))
        events ["pointerdown" "keydown" "input" "wheel"]
        interval (when hosted? (js/setInterval poll! 60000))]
    (reset! !hidden-at (when js/document.hidden (.now js/Date)))
    (doseq [event events] (.addEventListener js/document event cancel! true))
    (.addEventListener js/document "visibilitychange" visibility!)
    (.addEventListener js/window "focus" poll!)
    (poll!)
    (fn []
      (js/clearInterval interval)
      (doseq [event events] (.removeEventListener js/document event cancel! true))
      (.removeEventListener js/document "visibilitychange" visibility!)
      (.removeEventListener js/window "focus" poll!)
      (swap! !state dissoc :request))))

;; Capture drafts before Electric tears down the document after a disconnect.
;; Keep these in the tab only. The signed-in shell saves topic and card copies.
(defonce ^:private !interruption (atom nil))

(defn disconnected! []
  (when (and (not @!released?) (not (.-inert js/document.body))
             (.querySelector js/document ".app-column"))
    (let [fields (.querySelectorAll js/document
                   "[data-active-session] textarea, .assistant-panel textarea, .ql-editor")
          drafts (keep (fn [node]
                         (let [s (or (.-value node) (.-innerText node))]
                           (when-not (str/blank? s) s)))
                   (array-seq fields))]
      (reset! !interruption
        (when (guard/blocker false) (str/join "\n\n" drafts))))))

(defn- recover! [text]
  (let [panel (.createElement js/document "section")
        label (.createElement js/document "p")
        copy (.createElement js/document "textarea")
        button (.createElement js/document "button")]
    (set! (.-className panel) "release-recovery")
    (set! (.-textContent label) "The previous server is unavailable. Copy any unsaved text before you reload.")
    (set! (.-value copy) text)
    (set! (.-readOnly copy) true)
    (.setAttribute copy "aria-label" "Text from the previous session")
    (set! (.-className button) "btn btn-primary")
    (set! (.-textContent button) "Reload")
    (.addEventListener button "click" reload!)
    (.append panel label copy button)
    (.appendChild js/document.body panel)
    (.focus copy)))

(defn reload-when-safe [task]
  (fn [success failure]
    (task success
      (fn [error]
        (when (= ::electric-client/stale-client (:hyperfiddle.electric/type (ex-data error)))
          (if-some [text @!interruption] (recover! text) (reload!)))
        (failure error)))))
