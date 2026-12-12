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
   [freememo.session-card :as session-card]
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
              (db/advance-topic! user-id id)
              (commands/bump! user-id :advance-topic)))
     :cljs nil))

(defn postpone-topic*
  "Postpone: save the pending edit, then postpone the topic by `days`."
  [user-id id days pending]
  #?(:clj (save-first/save-then-act!* user-id id pending "Postpone"
            (fn []
              (when (and days (pos? days))
                (db/postpone-topic! user-id id days)
                (commands/bump! user-id :postpone-topic))))
     :cljs nil))

;; Shared bottom bar with Postpone + Next
(e/defn BottomBar [user-id topic-id kind !queue-idx]
  (e/client
    (let [!show-postpone (atom false)
          show-postpone (e/watch !show-postpone)
          !postpone-days (atom "7")]
      (dom/div
        (dom/props {:style {:display "flex" :align-items "center" :justify-content "center"
                            :gap "12px" :padding "6px 16px" :flex-shrink "0"
                            :border-top "1px solid var(--color-border)"}})

        ;; Postpone toggle + input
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
            (dom/On "click" (fn [_] (reset! !show-postpone true)) nil)))

        ;; Next button. Disabled from the tap until the next topic shows (the
        ;; Next gate in `freememo.save-first`), so a second tap cannot skip a topic that never
        ;; appeared. `!editor-state` changes only on an editor build, a body
        ;; install and a teardown, and this bar never writes it.
        (let [!gate (atom nil)
              body-kind? (editor-body-kind? kind)
              busy (next-gate-closed? (e/watch !gate) topic-id
                     (:topic-id (e/watch editor/!editor-state)) body-kind?)]
          (dom/button
            (dom/props {:class "btn btn-primary"
                        :disabled busy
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
                            (session-card/leave-shown!)
                            (tap-next! !gate topic-id body-kind? user-id (.-timeStamp e)))
                          nil)
                  [t _error] (e/Token event)]
              (when t
                (let [result (e/server
                               (e/Offload
                                 #(advance-topic* user-id (:topic-id event) (:pending event))))]
                  ;; Empty until the answer, so neither branch mounts before it.
                  (if (:success result)
                    (do (e/on-unmount #(do (swap! !queue-idx inc)
                                         (advanced! !gate (:id event))))
                        (case (mark-edit-saved! (:saved-edit-id result))
                          (case (e/client (log/log-debug (str "Session advancing idx=" (inc @!queue-idx))))
                            (t))))
                    ;; The banner strip shows the error. Stay on the topic.
                    (case (reset! !gate nil)
                      (case (release-editor!)
                        (t (:error result))))))))))))))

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
  [is-pdf? !queue-idx]
  (if is-pdf?
    {:origin :learn}
    {:origin :learn :on-done! #(swap! !queue-idx inc)}))

(e/defn LearnSession [user-id enc-key queue-vec !queue-idx navigate! llm-enabled?]
  (e/client
    (let [idx (e/watch !queue-idx)
          ;; queue-vec is a server-sited value (form binding in ViewerContent)
          ;; — consume it only inside (e/server ...) so the full queue never
          ;; crosses the wire; one row crosses per review step.
          total (e/server (count queue-vec))
          branch-done? (>= idx total)]
      ;; A card opened in this session shows no more once it ends (D8).
      (e/on-unmount session-card/reset-session!)
      (dom/div
        (dom/props {:style {:height "100%" :display "flex" :flex-direction "column" :overflow "hidden"}})

        (if branch-done?
          ;; All done
          (dom/div
            (dom/props {:style {:flex "1" :display "flex" :flex-direction "column"
                                :align-items "center" :justify-content "center" :gap "16px"}})
            (dom/div
              (dom/props {:style {:font-size "24px" :color "var(--color-text-primary)"}})
              (dom/text "All caught up!"))
            (dom/div
              (dom/props {:style {:font-size "14px" :color "var(--color-text-secondary)"}})
              (dom/text (str "Reviewed " total " topic" (when (not= total 1) "s") ".")))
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

          ;; Active topic
          ;; All three reads of `item` are server-sited. The row carries the
          ;; topic's content prefix, so a client-scope read of any one of them
          ;; pulled that text across on every review step — and only the kind
          ;; and the id are ever used here.
          (let [item (e/server (nth queue-vec idx nil))
                item-present? (e/server (some? item))
                kind (e/server (:topics/kind item))
                topic-id (e/server (:topics/id item))
                queue-ctx (learn-queue-ctx (= kind "pdf") !queue-idx)]

            (when item-present?
              (dom/div
                (dom/props {:style {:flex "1" :min-height "0" :display "flex" :flex-direction "column" :overflow "hidden"}})
                (dom/div
                  (dom/props {:style {:flex "1" :min-height "0" :overflow "hidden"}})
                  (TopicPage user-id enc-key topic-id
                    navigate!
                    llm-enabled?
                    queue-ctx nil nil)
                  ;; TopicPage stays mounted across items, so the next topic is
                  ;; a new key on this node, not a mount. The bar below stays
                  ;; still. Last form: an effect gates no frame.
                  (motion/on-new-key! dom/node topic-id motion/arrive-forward!))
                (BottomBar user-id topic-id kind !queue-idx)))
            ;; The session owns the title. TopicPage never writes one.
            (PageTitle user-id [:topic topic-id])))))))
