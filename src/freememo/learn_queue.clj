(ns freememo.learn-queue
  "Frozen Learn identities. Only the storage boundary uses signed numbers:
   legacy BIGINT[] entries are positive topic IDs, negative entries encode
   chapter schedule IDs. Neither kind uses the PDF ID as a substitute.")

(defn freeze [items]
  (long-array
    (map (fn [[kind id]]
           (when-not (pos-int? id)
             (throw (ex-info "Invalid Learn item ID" {:kind kind :id id})))
           (case kind :topic id :chapter (- id)))
      items)))

(defn thaw [stored]
  (mapv (fn [id] (if (neg? id) [:chapter (- id)] [:topic id])) stored))

(defn item-key [row]
  (or (:item row) [:topic (:topics/id row)]))

(defn resolve-items
  "Match available rows to the frozen suffix. Missing rows leave holes in
   checkpoint indices, while the viewer steps through a dense vector."
  [items index available]
  (let [by-item (into {} (map (juxt item-key identity)) available)]
    (into [] (keep (fn [i]
                     (let [item (items i)]
                       (when-let [row (by-item item)]
                         (assoc row :item item :index i)))))
      (range index (count items)))))
