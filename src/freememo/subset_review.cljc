(ns freememo.subset-review
  "Subset review session — review a subtree of the knowledge tree."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.topic-page :refer [TopicPage]]
   [freememo.rich-text-editor :as editor]
   [freememo.save-first :as save-first]
   [freememo.session-card :as session-card]
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.read-region :as read-region])
   #?(:clj [freememo.user-state :as us])))

;; Server wrappers — _refresh creates reactive dependency
(defn get-subset-queue* [_refresh user-id root-id]
  #?(:clj (read-region/timed-read :subset-queue
            #(vec (db/get-subset-review-queue user-id root-id)))
     :cljs nil))

(defn remaining-queue
  "The rows of `queue` still ahead in the session: those whose id is not in
   `passed`, in queue order. The session shows the first one. Pre: `queue` is
   a seq of `get-subset-review-queue` rows (or nil while it loads) and
   `passed` a set of topic ids."
  [queue passed]
  (filterv #(not (contains? passed (:topics/id %))) queue))

(defn next-topic*
  "The subset review's Next: save the Pending Edit, then write the schedule
   (plans/fix-open-risks/issues/04-subset-review-next-saves-pending-edit-first.md,
   D17 to D20).

   Pre : `outstanding?` and `pending` were captured at the tap. `pending` is
         nil or a `save-first/pending-edit` value.
   Post: `save-first/save-then-act!*`'s result. The action is `advance-topic!`
         for a due topic and `touch-topic!` for a topic that is not due; a
         topic that is not due saves first too. A failed save writes no
         schedule and puts \"Save before Next failed: …\" in the banner strip;
         a failed schedule write puts \"Next failed: …\" there.
   Inv : bumps no refresh channel (D20). `get-subset-review-queue` drops
         topics reviewed today and reads `:refresh`; the session finds its
         topic by id (`!passed`), so a bump from elsewhere cannot skip one.

   Body-level reader conditional: Electric compiles the `e/Offload` call site
   on both peers, so the var must exist on CLJS."
  [user-id topic-id outstanding? pending]
  #?(:clj (save-first/save-then-act!* user-id topic-id pending "Next"
            (fn []
              (if outstanding?
                (db/advance-topic! user-id topic-id)
                (db/touch-topic! user-id topic-id))))
     :cljs nil))

(defn tap-next!
  "The click handler of the subset review's Next: `save-first/tap-next!` (it
   closes the gate, holds the editor and captures the topic and the Pending
   Edit), with `outstanding?` captured too, so the Offload thunk never changes
   while it runs. nil when the tap does not count."
  [!gate topic-id outstanding? body-kind? user-id t]
  (some-> (save-first/tap-next! !gate topic-id body-kind? user-id t)
          (assoc :outstanding? outstanding?)))

;; Badge display for topic kinds. No 'page', 'repo', 'commit' or 'dir' branch:
;; get-subset-review-queue drops every structure kind, so such a row cannot
;; reach this switch.
(defn kind-badge [kind]
  (case kind
    "pdf" ["PDF" "var(--color-badge-pdf)"]
    "epub" ["EPUB" "var(--color-badge-epub)"]
    ("web" "wikipedia") ["Web" "var(--color-badge-web)"]
    "markdown" ["MD" "var(--color-badge-web)"]
    "audio" ["Audio" "var(--color-badge-web)"]
    "video" ["Video" "var(--color-badge-video)"]
    "video-playlist" ["Playlist" "var(--color-badge-video)"]
    "youtube" ["YouTube" "var(--color-badge-video)"]
    "supermemo" ["SuperMemo" "var(--color-badge-supermemo)"]
    "poem" ["Poem" "var(--color-badge-epub)"]
    "code" ["Code" "var(--color-badge-web)"]
    "gdoc-snapshot" ["Snapshot" "var(--color-badge-web)"]
    ["Topic" "var(--color-badge-epub)"]))

;; Bottom bar — Next button with split behavior (outstanding vs non-outstanding)
(e/defn SubsetBottomBar [user-id topic-id kind outstanding? !passed]
  (e/client
    (dom/div
      (dom/props {:style {:display "flex" :align-items "center" :justify-content "center"
                          :gap "12px" :padding "6px 16px" :flex-shrink "0"
                          :border-top "1px solid var(--color-border)"}})

      ;; Outstanding indicator
      (dom/span
        (dom/props {:style {:font-size "12px" :color (if outstanding? "var(--color-success-dark)" "var(--color-text-hint)")}})
        (dom/text (if outstanding? "Due — will advance schedule" "Not due — schedule stays")))

      ;; Next button. Disabled from the tap until the next topic shows (the
      ;; Next gate in `freememo.save-first`), so a second tap cannot skip a
      ;; topic that never appeared. No keyboard shortcut: it had none.
      (let [!gate (atom nil)
            body-kind? (save-first/editor-body-kind? kind)
            busy (save-first/next-gate-closed? (e/watch !gate) topic-id
                   (:topic-id (e/watch editor/!editor-state)) body-kind?)]
        (dom/button
          (dom/props {:class (if outstanding? "btn btn-primary" "btn btn-secondary")
                      :disabled busy
                      :style {:padding "8px 28px" :font-size "15px" :font-weight "600"
                              :opacity (if busy "0.5" "1")
                              :cursor (if busy "not-allowed" "pointer")}})
          (dom/text "Next")
          ;; The tap captures the topic, its due flag and its Pending Edit.
          ;; One Offload saves the edit, then writes the schedule, and bumps
          ;; no refresh channel (next-topic*, D17 to D20).
          ;; A card shown in place of the body writes its Pending Edit
          ;; first, then the body shows again (D8, session-card/leave-shown!).
          (let [event (dom/On "click"
                        (fn [e]
                          (session-card/leave-shown!)
                          (tap-next! !gate topic-id outstanding? body-kind? user-id
                            (.-timeStamp e)))
                        nil)
                [t _error] (e/Token event)]
            (when t
              (let [result (e/server
                             (e/Offload
                               #(next-topic* user-id (:topic-id event)
                                  (:outstanding? event) (:pending event))))]
                ;; Empty until the answer, so neither branch mounts before it.
                (if (:success result)
                  (do (e/on-unmount #(do (swap! !passed conj (:topic-id event))
                                       (save-first/advanced! !gate (:id event))))
                      (case (save-first/mark-edit-saved! (:saved-edit-id result))
                        (t)))
                  ;; The banner strip shows the error. Stay on the topic.
                  (case (reset! !gate nil)
                    (case (save-first/release-editor!)
                      (t (:error result)))))))))))))

;; Session header — banner, counter, back button
(e/defn SubsetSessionHeader [item position total outstanding-remaining root-name on-exit!]
  (e/client
    (let [kind (:topics/kind item)
          parent-id (:topics/parent_id item)
          [type-label type-color] (kind-badge kind)
          outstanding? (:outstanding? item)]
      (dom/div
        (dom/props {:class "header-bar" :data-active-session "subset-review" :style {:gap "8px"}})

        ;; Back to Library
        (dom/button
          (dom/props {:class "btn btn-sm btn-secondary"})
          (dom/text "\u2190 Back to Library")
          (dom/On "click" (fn [_] (on-exit!)) nil))

        ;; Subset Review banner
        (dom/span
          (dom/props {:style {:font-size "13px" :font-weight "600" :color "var(--color-primary-text)"
                              :padding "2px 8px" :background "var(--color-info-bg-light)" :border-radius "var(--radius-sm)"}})
          (dom/text (str "Subset Review: " root-name)))

        ;; Type badge
        (dom/span
          (dom/props {:class "type-badge" :style {:padding "2px 8px" :background type-color}})
          (dom/text type-label))

        ;; Outstanding badge
        (dom/span
          (dom/props {:style {:padding "2px 6px" :border-radius "4px" :font-size "10px" :font-weight "600"
                              :background (if outstanding? "var(--color-success-light)" "var(--color-bg-hover)")
                              :color (if outstanding? "var(--color-success-dark)" "var(--color-text-hint)")}})
          (dom/text (if outstanding? "Due" "Not due")))

        ;; Counter
        (dom/span
          (dom/props {:style {:margin-left "auto" :color "var(--color-text-secondary)" :font-size "13px"}})
          (dom/text (str position " / " total
                      (when (pos? outstanding-remaining)
                        (str "  (" outstanding-remaining " outstanding)")))))))))

;; Main subset review session — no more topic-type parameter.
;;
;; The session finds its topic by id, never by index. Every `:refresh` bump
;; (Done bumps it) re-reads a queue that has dropped each topic done or
;; reviewed today, so an index into it would skip topics: after k Nexts and
;; a Done, k+1 rows go at once (plans/fix-open-risks.md, D20). `!passed`
;; holds the ids that Next moved past; Done adds none, because the re-read
;; drops the done topic. The topic shown is the first row not passed.
(e/defn SubsetReviewSession [user-id enc-key root-id root-name on-exit! llm-enabled?]
  (e/client
    (let [!passed (atom #{})
          passed (e/watch !passed)
          !done-count (atom 0)
          done-count (e/watch !done-count)
          refresh (e/server (e/watch (us/get-atom user-id :refresh)))
          queue-vec (e/server (e/Offload #(get-subset-queue* refresh user-id root-id)))
          ;; queue-vec and remaining are server-sited (form bindings) — consume
          ;; only inside (e/server ...) so the subtree never crosses; one row
          ;; per step.
          remaining (e/server (remaining-queue queue-vec passed))
          left (e/server (count remaining))
          reviewed (+ (count passed) done-count)]
      ;; A card opened in this session shows no more once it ends (D8).
      (e/on-unmount session-card/reset-session!)
      (dom/div
        (dom/props {:style {:height "100%" :display "flex" :flex-direction "column" :overflow "hidden"}})

        (if (zero? left)
          ;; Empty or all done
          (dom/div
            (dom/props {:style {:flex "1" :display "flex" :flex-direction "column"
                                :align-items "center" :justify-content "center" :gap "16px"}})
            (dom/div
              (dom/props {:style {:font-size "24px" :color "var(--color-text-primary)"}})
              (dom/text (if (zero? reviewed)
                          "Nothing to review"
                          "Subset review complete!")))
            (dom/div
              (dom/props {:style {:font-size "14px" :color "var(--color-text-secondary)"}})
              (dom/text (if (zero? reviewed)
                          "All items in this subtree have been reviewed today."
                          (str "Reviewed " reviewed " topic" (when (not= reviewed 1) "s") "."))))
            (dom/button
              (dom/props {:class "btn btn-primary" :style {:padding "10px 28px" :font-size "15px" :font-weight "600"}})
              (dom/text "Back to Library")
              (dom/On "click" (fn [_] (on-exit!)) nil)))

          ;; Active topic
          (let [item (e/server (first remaining))
                topic-id (:topics/id item)
                outstanding? (:outstanding? item)
                ;; Count remaining outstanding items (this topic onward)
                outstanding-remaining (e/server (count (filter :outstanding? remaining)))]
            (when item
              ;; Header
              (SubsetSessionHeader item (inc reviewed) (+ reviewed left)
                outstanding-remaining root-name on-exit!)

              ;; Content — unified TopicPage; queue-ctx carries only :on-done!,
              ;; so the toolbar Done holds the editor until the next topic
              ;; shows (matches /learn). on-done! only counts: the :refresh
              ;; re-read after Done drops the done topic, which shows the next.
              ;; It captures only an atom, so it stays one value for the item.
              (dom/div
                (dom/props {:style {:flex "1" :min-height "0" :display "flex" :flex-direction "column" :overflow "hidden"}})
                (dom/div
                  (dom/props {:style {:flex "1" :min-height "0" :overflow "hidden"}})
                  (TopicPage user-id enc-key topic-id nil llm-enabled?
                    {:on-done! #(swap! !done-count inc)} nil nil))
                (SubsetBottomBar user-id topic-id (:topics/kind item) outstanding? !passed)))))))))
