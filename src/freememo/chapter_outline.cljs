(ns freememo.chapter-outline
  "Read only the outline and page labels of a borrowed PDF.js document."
  (:require [clojure.string :as str]
            [freememo.chapter-wizard-model :as chapter]))

(defn- bookmarks [items parents]
  (mapcat
    (fn [^js item]
      (let [title (.-title item)
            external? (or (.-url item) (.-unsafeUrl item) (.-action item)
                        (.-attachment item) (.-setOCGState item))]
        (concat
          (when-not external?
            [{:depth (inc (count parents)) :parent (str/join " › " parents)
              :title title :dest (.-dest item)}])
          (bookmarks (.-items item) (conj parents title)))))
    items))

(defn- resolve-start! [^js doc {:keys [dest] :as item}]
  (let [entry (dissoc item :dest)]
    (-> (js/Promise.resolve dest)
      (.then (fn [d] (if (string? d) (.getDestination doc d) d)))
      (.then (fn [d]
               (when (array? d)
                 (let [ref (aget d 0)]
                   (cond
                     (int? ref) ref
                     (and ref (int? (.-num ^js ref)) (int? (.-gen ^js ref)))
                     (.getPageIndex doc ref))))))
      (.then (fn [index] (if (int? index) (assoc entry :page (inc index))
                                   (assoc entry :unresolved? (some? dest)))))
      ;; One damaged reference must not erase the rest of the outline.
      (.catch (fn [_] (assoc entry :unresolved? true))))))

(defn read! [^js doc book]
  (let [labels (-> (.getPageLabels doc) (.catch (fn [_] nil)))
        entries (-> (.getOutline doc)
                  (.then (fn [items]
                           (js/Promise.all
                             (into-array (map #(resolve-start! doc %) (bookmarks items []))))))
                  (.catch (fn [_] nil)))]
    (-> (js/Promise.all #js [entries labels])
      (.then (fn [[items names]]
               (if items
                 (assoc (chapter/outline book items) :labels (vec names)
                   :unresolved? (boolean (some :unresolved? items)))
                 {:failed? true :labels (vec names)}))))))
