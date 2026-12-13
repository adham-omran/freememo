(ns freememo.learn-session
  "Active learning session — displays topics one at a time with Next advancement."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.logging :as log]
   [freememo.topic-page :refer [TopicPage]]
   [freememo.page-title :refer [PageTitle]]
   [freememo.bibliography-form :as bibform]
   [freememo.commands :as commands]
   [freememo.command-bus :as bus]
   [freememo.motion :as motion]
   [freememo.rich-text-editor :as editor]
   [freememo.card-page-save :as card-save]
   [freememo.session-card :as session-card]
   [freememo.learn-resume :as resume]
   [freememo.save-first :as save-first
    :refer [pending-edit mark-edit-saved! hold-editor! release-editor!
            editor-body-kind? next-gate-closed? tap-next! advanced!]]
   #?(:clj [freememo.db :as db])))

(defn advance-topic*
  "Next: save the pending edit, then advance the topic's schedule. The
   save-first steps live in `freememo.save-first` (plans/fix-open-risks.md, D6)."
  [user-id id pending]
  #?(:clj (save-first/save-then-act!* user-id id pending "Next"
            (fn []
              (db/advance-topic! user-id id true)
              (commands/bump! user-id :advance-topic)))
     :cljs nil))

(defn advance-chapter*
  "Use the original card and document save subjects. Only the final
   scheduling step uses the chapter identity."
  [user-id shown pending card]
  #?(:clj
     (let [decision (volatile! nil)
           saved (save-first/save-then-act!* user-id (:topics/id shown) pending "Next"
                   (fn []
                     (when-let [error (:error card)]
                       (throw (ex-info error {})))
                     (when card
                       (let [r (card-save/save-card-page-edit!* user-id card)]
                         (when-not (:success r)
                           (throw (ex-info (or (:error r) "Could not save the card.") {})))
                         (when (:bump? r) (card-save/bump-edit-card!* user-id))))
                     (vreset! decision (db/advance-chapter! user-id shown))
                     (when (:interval-days @decision)
                       (commands/bump! user-id :advance-topic))))]
       (if-let [changed (:changed @decision)]
         {:success false :changed (dissoc changed :topics/next_review_at)
          :error "Chapter pages changed. Check the new range before choosing Next."}
         saved))))

(defn tap-review! [!gate topic-id body-kind? user-id time chapter]
  (let [key (or (:item chapter) topic-id)]
    (when-let [event (tap-next! !gate key body-kind? user-id time)]
      (if chapter
        (let [card-id (session-card/shown @session-card/!state topic-id)
              {:keys [edit errors]} (get @card-save/!cards card-id)
              error (first (vals errors))]
          (assoc event :chapter (select-keys chapter [:item :topics/id :bounds])
            :card (if error {:error error} edit)))
        (do (session-card/leave-shown!) event)))))

(defn advance-review* [user-id {:keys [chapter topic-id pending card]}]
  (if chapter
    (advance-chapter* user-id chapter pending card)
    (advance-topic* user-id topic-id pending)))

(defn postpone-topic*
  "Postpone: save the pending edit, then postpone the topic by `days`."
  [user-id id days pending]
  #?(:clj (save-first/save-then-act!* user-id id pending "Postpone"
            (fn []
              (when (and days (pos? days))
                (db/postpone-topic! user-id id days true)
                (commands/bump! user-id :postpone-topic))))
     :cljs nil))

;; Shared bottom bar with Postpone + Next
(e/defn BottomBar [user-id topic-id kind !queue-idx chapter !changed]
  (e/client
    (let [!show-postpone (atom false)
          show-postpone (e/watch !show-postpone)
          !postpone-days (atom "7")]
      (dom/div
        (dom/props {:style {:display "flex" :align-items "center" :justify-content "center"
                            :gap "12px" :padding "6px 16px" :flex-shrink "0"
                            :border-top "1px solid var(--color-border)"}})

        ;; Postpone toggle + input
        (when-not chapter
          (if show-postpone
            (dom/div
              (dom/props {:style {:display "flex" :align-items "center" :gap "8px"}})
              (dom/input
                (dom/props {:type "number" :min "1" :max "365"
                            :value (e/watch !postpone-days)
                            :class "input"
                            :style {:width "60px" :padding "4px 8px" :border-radius "var(--radius-sm)"}})
                (dom/On "input" (fn [e] (reset! !postpone-days (-> e .-target .-value))) nil))
              (dom/span
                (dom/props {:style {:font-size "13px" :color "var(--color-text-secondary)"}})
                (dom/text "days"))
              (dom/button
                (dom/props {:class "btn btn-primary" :style {:padding "6px 16px"}})
                (dom/text "Go")
                ;; The tap captures the topic and its pending edit, so the
                ;; Offload thunk below never changes while it runs. A card
                ;; shown in place of the body writes its Pending Edit first (D8).
                (let [event (dom/On "click"
                              (fn [_]
                                (session-card/leave-shown!)
                                (let [v @!postpone-days]
                                  (hold-editor! topic-id (editor-body-kind? kind))
                                  {:id (str (random-uuid))
                                   :days (js/parseInt v)
                                   :topic-id topic-id
                                   :pending (pending-edit user-id)}))
                              nil)
                      [t _error] (e/Token event)]
                  (when t
                    (dom/props {:aria-busy "true"})
                    (let [result (e/server
                                   (e/Offload
                                     #(postpone-topic* user-id (:topic-id event)
                                        (:days event) (:pending event))))]
                      ;; Empty until the answer, so neither branch mounts before it.
                      (if (:success result)
                        (do (e/on-unmount #(swap! !queue-idx inc))
                            (case (mark-edit-saved! (:saved-edit-id result))
                              (case (e/client (reset! !show-postpone false))
                                (t))))
                        ;; The banner strip shows the error. Stay on the topic.
                        (case (release-editor!)
                          (t (:error result))))))))
              (dom/button
                (dom/props {:class "btn btn-sm btn-secondary" :style {:padding "6px 12px"}})
                (dom/text "Cancel")
                (dom/On "click" (fn [_] (reset! !show-postpone false)) nil)))

            ;; Collapsed postpone button
            (dom/button
              (dom/props {:class "btn btn-secondary" :style {:padding "8px 20px"}})
              (dom/text "Postpone")
              (let [node dom/node]
                (bus/publish-invoker! :postpone-topic (fn [] (.click node)))
                (e/on-unmount (fn [] (bus/retract-invoker! :postpone-topic))))
              (dom/On "click" (fn [_] (reset! !show-postpone true)) nil))))

        ;; Next button. Disabled from the tap until the next topic shows (the
        ;; Next gate in `freememo.save-first`), so a second tap cannot skip a topic that never
        ;; appeared. `!editor-state` changes only on an editor build, a body
        ;; install and a teardown, and this bar never writes it.
        (let [!gate (atom nil)
              body-kind? (editor-body-kind? kind)
              busy (next-gate-closed? (e/watch !gate) (or (:item chapter) topic-id)
                     (:topic-id (e/watch editor/!editor-state)) body-kind?)]
          (dom/button
            (dom/props {:class "btn btn-primary"
                        :disabled busy
                        :aria-busy (when busy "true")
                        :style {:padding "8px 28px" :font-size "15px" :font-weight "600"
                                :opacity (if busy "0.5" "1")
                                :cursor (if busy "not-allowed" "pointer")}})
            (dom/text "Next")
            (let [node dom/node]
              (bus/publish-invoker! :advance-topic (fn [] (.click node)))
              (e/on-unmount (fn [] (bus/retract-invoker! :advance-topic))))
            ;; The tap captures the topic and its pending edit. Next saves
            ;; that edit first, then schedules the topic, in one Offload
            ;; (plans/learn-next-speed/issues/01-next-saves-pending-edit-first.md).
            ;; The Offload thunk reads only the event, so it never changes
            ;; while it runs. `tap-next!` closes the gate in the click
            ;; handler itself, so a double tap advances one topic. A card
            ;; shown in place of the body writes its Pending Edit first, then
            ;; the body shows again (D8, session-card/leave-shown!).
            (let [event (dom/On "click"
                          (fn [e]
                            (tap-review! !gate topic-id body-kind? user-id (.-timeStamp e) chapter))
                          nil)
                  [t _error] (e/Token event)]
              (when t
                (let [result (e/server
                               (e/Offload
                                 #(advance-review* user-id event)))]
                  ;; Empty until the answer, so neither branch mounts before it.
                  (if (:success result)
                    (do (e/on-unmount #(do (when (:chapter event) (session-card/leave-shown!))
                                         (swap! !queue-idx inc)
                                         (advanced! !gate (:id event))))
                        (case (mark-edit-saved! (:saved-edit-id result))
                          (case (e/client (log/log-debug (str "Session advancing idx=" (inc @!queue-idx))))
                            (t))))
                    ;; A stale range updates the label and destination. Only
                    ;; another tap may submit the corrected bounds.
                    (do
                      (when (:changed result)
                        (e/on-unmount #(reset! !changed (:changed result))))
                      (case (reset! !gate nil)
                        (case (release-editor!)
                          (t (:error result)))))))))))))))

(defn learn-queue-ctx
  "The queue context TopicPage gets for a Learn topic. A plain fn so that a
   PDF/text switch changes this map in place. A reactive `if` there shrinks one
   branch and grows the other, and TopicPage rebuilds its whole viewer on
   that (see topic-state/topic-facts).

   :origin :learn marks every learn topic so mobile reading-mode (TopicPage)
   can strip chrome on a phone, PDFs included, since a book PDF is the main
   thing read in a session. :on-done! (auto-advance on extract-done) is for
   non-PDF topics only: PDFs have no extract Done button and advance manually
   via Next."
  [is-pdf? !queue-idx item]
  (if is-pdf?
    {:origin :learn :item item}
    {:origin :learn :item item :on-done! #(swap! !queue-idx inc)}))

(defn open-session!* [user-id request]
  #?(:clj (db/open-learn-session! user-id request)))

(defn finish-session!* [user-id session-id]
  #?(:clj (db/finish-learn-session! user-id session-id)))

(defn resolve-step*
  "Only the frozen identity chooses the next row. Read current availability
   and destination at entry, even when successive items share the same PDF."
  [user-id queue idx]
  #?(:clj
     (try
       (loop [i idx]
         (when-let [row (get queue i)]
           (if-let [current (db/current-learn-item user-id (:item row))]
             (assoc current :index (:index row) :slot i)
             (recur (inc i)))))
       (catch Exception _ {:error "Could not open this review. Resume to try again."}))))

(defn chapter-label [{:keys [chapter bounds] :topics/keys [title]}]
  (str chapter " · " title " · pages " (first bounds) "–" (second bounds)))

(e/defn LearnSession [user-id enc-key navigate! llm-enabled?]
  (e/client
    (e/on-unmount resume/unmount!)
    ;; Freeze the queue once. A refresh during Next must not reorder the
    ;; queue or cancel the save. Only the current row crosses the wire.
    (let [request (e/snapshot (resume/request! user-id))
          cursor (select-keys request [:session-id :index])
          session (e/server (e/Offload #(open-session!* user-id cursor)))
          session-id (e/server (:session-id session))
          queue-vec (e/server (:rows session))
          !queue-idx (atom 0)
          idx (e/watch !queue-idx)
          total (e/server (:total session))
          step (e/server (e/Offload #(resolve-step* user-id queue-vec idx)))
          error (e/server (or (:error session) (:error step)))
          branch-done? (e/server (nil? step))]
      ;; A card opened in this session shows no more once it ends (D8).
      (e/on-unmount session-card/reset-session!)
      (dom/div
        (dom/props {:style {:height "100%" :display "flex" :flex-direction "column" :overflow "hidden"}})

        (cond
          error
          (dom/div
            (PageTitle user-id [:label :learn])
            (if (e/server (:missing? session))
              (resume/finished! user-id (:session-id request))
              (resume/unmount!))
            (dom/p (dom/props {:role "alert"}) (dom/text error))
            (dom/button
              (dom/props {:class "btn btn-primary"})
              (dom/text "Back to Overview")
              (dom/On "click" (fn [_] (navigate! :learn)) nil)))

          branch-done?
          ;; All done
          (dom/div
            (resume/finished! user-id session-id)
            (e/drain (e/server (e/Offload #(finish-session!* user-id session-id))))
            (dom/props {:style {:flex "1" :display "flex" :flex-direction "column"
                                :align-items "center" :justify-content "center" :gap "16px"}})
            (dom/div
              (dom/props {:style {:font-size "24px" :color "var(--color-text-primary)"}})
              (dom/text "All caught up!"))
            (dom/div
              (dom/props {:style {:font-size "14px" :color "var(--color-text-secondary)"}})
              (dom/text "Session complete."))
            (dom/div
              (dom/props {:style {:font-size "13px" :color "var(--color-text-hint)" :margin-top "4px"}})
              (dom/text "Return to Overview to browse your topics."))
            (dom/button
              (dom/props {:class "btn btn-primary" :style {:padding "10px 28px" :font-size "15px" :font-weight "600"}})
              (dom/text "Back to Overview")
              (let [event (dom/On "click" (fn [_] :back) nil)
                    [t _error] (e/Token event)]
                (when t
                  (case (t) (navigate! :learn)))))
            (PageTitle user-id [:label :learn]))

          :else
          (let [item (e/server step)
                slot (e/server (:slot item))
                !changed (atom nil)
                changed (e/watch !changed)
                kind (e/server (:topics/kind item))
                topic-id (e/server (:topics/id item))
                item-key (e/server (:item item))
                updated? (= item-key (:item changed))
                chapter (if updated? changed (e/server (when (:chapter item) item)))
                page (or (when-not updated? (resume/initial-page request item-key)) (:page chapter))
                queue-ctx (assoc (learn-queue-ctx (= kind "pdf") !queue-idx item-key)
                            :bounds (:bounds chapter))]

            (when (some? slot)
              (when (> slot idx) (reset! !queue-idx slot))
              (resume/checkpoint! user-id request session-id
                (e/server (:index item)) total item-key topic-id)
              (dom/div
                (dom/props {:style {:flex "1" :min-height "0" :display "flex" :flex-direction "column" :overflow "hidden"}})
                (dom/div
                  (dom/props {:style {:flex "1" :min-height "0" :overflow "hidden"}})
                  (TopicPage user-id enc-key topic-id
                    navigate!
                    llm-enabled?
                    queue-ctx page nil)
                  ;; TopicPage stays mounted across items, so the next topic is
                  ;; a new key on this node, not a mount. The bar below stays
                  ;; still. Last form: an effect gates no frame.
                  (motion/on-new-key! dom/node item-key motion/arrive-forward!))
                (when chapter
                  (dom/div
                    (dom/props {:class "learn-chapter" :role "status"
                                :style {:text-align "center" :overflow-wrap "anywhere"}})
                    (when updated? (dom/strong (dom/text "Pages changed. Check the new range. ")))
                    (dom/text (chapter-label chapter))))
                (BottomBar user-id topic-id kind !queue-idx chapter !changed)))
            ;; The session owns the title. TopicPage never writes one.
            (PageTitle user-id [:topic topic-id])))))))
