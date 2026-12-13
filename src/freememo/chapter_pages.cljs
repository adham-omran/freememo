(ns freememo.chapter-pages
  "Each preview owns only its loading task and its individual canvas renders.")

(defn- matching-bytes? [^js doc digest]
  ;; The Viewer cache key is a page count. A replacement can have the same
  ;; count, so prove the identity of the borrowed bytes before showing them.
  ;; Without Web Crypto, use the uncached HTTP path instead.
  (-> (js/Promise.resolve)
    (.then #(.getData doc))
    (.then #(.digest js/crypto.subtle "SHA-256" %))
    (.then (fn [hash]
             (= digest (apply str (map #(.padStart (.toString % 16) 2 "0")
                                    (js/Uint8Array. hash))))))
    (.catch (fn [_] false))))

(defn open! [key loaded-key borrowed digest library! ready! failed!]
  (let [active? (atom true)
        task (atom nil)
        candidate? (and borrowed (= key loaded-key) (some? (.-subtle js/crypto)))]
    (-> (if candidate? (matching-bytes? borrowed digest) (js/Promise.resolve false))
      (.then (fn [matches?]
               (when @active?
                 (if matches?
                   borrowed
                   (-> (library!)
                     (.then (fn [^js lib]
                              (when @active?
                                (let [loading (.getDocument lib (str "/api/pdf/" key))]
                                  (reset! task loading)
                                  (.-promise loading))))))))))
      (.then #(when @active? (ready! %)))
      (.catch #(when @active? (failed! %))))
    (fn []
      (reset! active? false)
      (when-let [^js loading @task]
        (.destroy loading)))))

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
