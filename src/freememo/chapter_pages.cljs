(ns freememo.chapter-pages
  "Each preview owns only its loading task and its individual canvas renders.")

(defn open! [key loaded-key borrowed library! ready! failed!]
  (if (and borrowed (= key loaded-key))
    (do (ready! borrowed) (fn [] nil))
    (let [active? (atom true)
          task (atom nil)]
      (-> (library!)
        (.then (fn [^js lib]
                 (when @active?
                   (let [loading (.getDocument lib (str "/api/pdf/" key))]
                     (reset! task loading)
                     (.-promise loading)))))
        (.then #(when @active? (ready! %)))
        (.catch #(when @active? (failed! %))))
      (fn []
        (reset! active? false)
        (when-let [^js loading @task]
          (.destroy loading))))))

(defn render! [^js doc ^js canvas page zoom ready! failed!]
  ;; PDF.js cannot cancel getPage. Ignore a late page before starting its
  ;; render, and cancel an already running render when its frame goes away.
  (let [active? (atom true)
        task (atom nil)]
    (-> (js/Promise.resolve)
      (.then #(when @active? (.getPage doc page)))
      (.then
        (fn [^js sheet]
          (when @active?
            (let [base (.getViewport sheet #js {:scale 1})
                  ;; Fit the longer edge into 900 pixels at 100%, including
                  ;; landscape and unusually tall scanned pages.
                  scale (/ (* 900 (/ zoom 100)) (max (.-width base) (.-height base)))
                  viewport (.getViewport sheet #js {:scale scale})]
              (set! (.-width canvas) (js/Math.ceil (.-width viewport)))
              (set! (.-height canvas) (js/Math.ceil (.-height viewport)))
              (let [render (.render sheet #js {:canvasContext (.getContext canvas "2d")
                                               :viewport viewport})]
                (reset! task render)
                (.-promise render))))))
      (.then #(when @active? (ready!)))
      (.catch #(when @active? (failed! %))))
    (fn []
      (reset! active? false)
      (when-let [^js render @task] (.cancel render))
      (set! (.-width canvas) 0)
      (set! (.-height canvas) 0))))
