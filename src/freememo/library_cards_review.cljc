(ns freememo.library-cards-review
  "Find next marked, suspended and remarked card on Library Cards
   (plans/supermemo-like-view-of-cards.md D9, user story 56). With Cards in
   Hierarchy on there is no Card Table, so Library Cards serves the Anki review
   commands the Card Table serves on the Viewer: each run moves to the next
   matching row, scrolls to it, outlines it and states its place.

   Matches are display positions in the list on screen (filters, sort and
   pending deletes applied). They are computed on the server beside the rows,
   from the overlay's flag id-sets, so no row crosses the wire for them."
  (:require
   [hyperfiddle.electric3 :as e]
   [freememo.anki-review :as review]
   [freememo.command-bus :as bus]
   [freememo.held-counter :as held-counter]))

(defn review-positions
  "{state [display position …]} for :marked, :suspended and :remarked.
   Pre : `visible` holds indexes into `row-member-ids`, in display order;
         `ids` is review/overlay->filter-ids output.
   Post: a row matches when any member's id is in the state's set."
  [row-member-ids visible ids]
  (into {}
    (map (fn [[_ state]]
           (let [hit (or (get ids state) #{})]
             [state (into []
                      (keep-indexed (fn [pos idx]
                                      (when (some hit (nth row-member-ids idx)) pos)))
                      visible)])))
    review/review-command-states))

(defn find-next
  "The review state after one Find next `state` run.
   `review` is the previous state or nil: {:view-key :cursors :target :message}.
   A different `view-key` (filters or sort changed) starts from the top.
   Post: :target is the next matching position after the state's cursor,
         wrapping to the first, or nil with a message that says none match."
  [review positions state view-key filtering?]
  (let [cursors (if (= view-key (:view-key review)) (:cursors review {}) {})
        matches (get positions state [])
        target (review/next-row-index matches (get cursors state -1))
        label (review/review-state-label state)]
    (if (some? target)
      {:view-key view-key :cursors (assoc cursors state target) :target target
       :message (str label " card " (inc (count (take-while #(not= % target) matches)))
                  " of " (count matches))}
      {:view-key view-key :cursors cursors :target nil
       :message (str "No " label (if filtering? " cards match the filters." " cards."))})))

(defn review-target
  "The outlined display position, or nil when the review belongs to another view."
  [review view-key]
  (when (= view-key (:view-key review)) (:target review)))

(defn review-message [review view-key]
  (when (= view-key (:view-key review)) (:message review)))

(defn scroll-to! [node top]
  #?(:cljs (.scrollTo node #js {:top top :behavior "smooth"})
     :clj nil))

(defn find-next!
  [!review positions state view-key filtering? node row-height]
  (let [next (swap! !review find-next positions state view-key filtering?)]
    (when-some [t (:target next)]
      (scroll-to! node (* t row-height)))
    true))

;; Library publishes :library-cards-review? while Library Cards is mounted, the
;; Card Table publishes :card-table-review?. Each command is offered only on
;; the tab whose list is mounted: on the Viewer with Cards in Hierarchy on there
;; is no Card Table, and a queued run would otherwise wait and fire later on a
;; hidden list.
(defn review-host? [ctx]
  (case (:active-tab ctx)
    :viewer (:card-table-review? ctx)
    :library (:library-cards-review? ctx)
    nil))

(doseq [[command-id _] review/review-command-states]
  (bus/register-preparer! command-id (fn [ctx] (when (review-host? ctx) {}))))

(e/defn ReviewNavigator
  "Serves the Find next commands for the list on screen. Consumes a request
   only while Library is shown, so a hidden kept page takes none.
   `row-member-ids` and `visible` are server values."
  [row-member-ids visible anki-overlay view-key filtering? scroll-node row-height !review]
  (e/client
    ;; Offered on Library while Library Cards is mounted (review-host?).
    (bus/publish-ctx! {:library-cards-review? true})
    (e/on-unmount #(bus/retract-ctx! [:library-cards-review?]))
    (let [ids (review/overlay->filter-ids anki-overlay)
          positions (e/server (review-positions row-member-ids visible ids))]
      (when held-counter/shown?
        (e/for [[command-id state] (e/diff-by first review/review-command-states)]
          (e/for [request (bus/Requests command-id)]
            (let [[t _] (e/Token (:invocation-id request))]
              (when t
                (case (find-next! !review positions state view-key filtering? scroll-node row-height)
                  (case (bus/consume! (:invocation-id request))
                    (t)))))))))))
