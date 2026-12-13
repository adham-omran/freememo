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

(defn order-due
  "LRN-002 across both kinds. PostgreSQL supplies the daily hash using its
   calendar. An exact numeric tie puts the topic before the chapter."
  [rows]
  (sort-by (fn [{:keys [priority sm_rank daily item]}]
             [(or priority ##Inf) (or sm_rank ##Inf) daily (second item)
              (= :chapter (first item))])
    rows))

(defn chapter-conditions
  "All conditions must hold. The database supplies SQL predicates so counts,
   frozen sessions and locked actions filter at the same boundary. The date
   window belongs to the repetition, independent of progress and deadline."
  [{:keys [unarchived visible undismissed unstaged pdf-present in-window]}]
  [unarchived visible undismissed unstaged pdf-present in-window])

(defn- chapter-conflict
  "Current is the owned, active, due chapter read under lock, or nil.
   A changed range needs a second action against the new bounds."
  [shown current]
  (cond
    (or (not= :chapter (first (:item shown)))
        (not= (:item shown) (:item current))
        (not= (:topics/id shown) (:topics/id current))) {:skipped? true}
    (not= (:bounds shown) (:bounds current)) {:changed current}))

(defn chapter-postpone [shown current days]
  (or (chapter-conflict shown current)
      (if (and (integer? days) (<= 1 days 365))
        {:postpone-days days}
        {:error "Choose a whole number of days from 1 to 365."})))

(defn chapter-next [shown current cap]
  (or (chapter-conflict shown current)
      {:interval-days (min cap (* (max 1.0 (or (:interval-days current) 1.0))
                                  (or (:a-factor current) 2.0)))}))
