(ns freememo.content-toolbar-extract
  "Done/Restore, History, and Delete buttons for topics in ContentToolbar.
   Extracted to stay under JVM 64KB method limit."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [taoensso.telemere :as tel]
   [freememo.doc-context :as dctx]
   [freememo.document-options-targets :as doc-options-targets]
   [freememo.card-components :as card-components]
   [freememo.done-toggle :refer [DoneToggleFace]]
   [freememo.history-modal :refer [HistoryModal]]
   [freememo.icons :as icons]
   [freememo.modal-shell :as modal]
   [freememo.commands :as commands]
   [freememo.command-bus :as bus]
   [freememo.motion :as motion]
   [freememo.logging :as log]
   [freememo.navigation :as nav]
   [freememo.tooltip :as tooltip]
   [freememo.undo-window :as undo-window]
   [freememo.save-first :as save-first]
   [freememo.session-card :as session-card]
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.staged-delete :as staged-delete])
   #?(:clj [freememo.user-state :as us])))

(defn delete-topic-with-parent!
  "Server-only: stage the topic (subtree + cards) for deletion, returning
   {:success true :parent-id _ :note-ids _ :entry-id _} for the client's
   navigate-up + Anki cleanup, or {:success false :error _} when the topic
   isn't owned by user-id, is already gone, or the stage failed. Reversible
   for a time (`freememo.undo-window`) via the undo log.

   Stages via freememo.staged-delete/stage-deletion! with refresh? false:
   TopicPage watches :refresh, and bumping it during the same WS tick as this
   fn's return propagates an overview re-query that unmounts the toolbar
   subtree before the client handler can call navigate!, stranding the user on
   the now-hidden topic's URL. :tree-mutations (bumped inside stage-deletion!)
   is watched only by HierarchySidePanel and DocumentTreeView, so it is safe."
  [user-id topic-id]
  #?(:clj (try
            (if-let [r (staged-delete/stage-deletion! user-id topic-id false)]
              (assoc r :success true)
              {:success false :error "Could not delete — topic not found or already removed"})
            (catch Exception e
              (tel/error! {:id ::delete-topic-with-parent!} e)
              {:success false :error "Failed to delete"}))
     :cljs nil))

(defn done-topic!*
  "Done: save the Pending Edit, then mark topic-id done and bump :done
   (plans/fix-open-risks/issues/03-done-saves-pending-edit-first.md, D2).

   Pre : `pending` is nil or a `save-first/pending-edit` value captured at the
         click.
   Post: `save-first/save-then-act!*`'s result. With no Pending Edit no body is
         sent. A failed save does not mark the topic done and puts \"Save
         before Done failed: …\" in the banner strip through one
         `action-failure` row. Never throws across `e/server`."
  [user-id topic-id pending]
  #?(:clj (save-first/save-then-act!* user-id topic-id pending "Done"
            (fn []
              (db/done-topic! user-id topic-id)
              (commands/bump! user-id :done)))
     :cljs nil))

(defn- restore-topic!*
  "Restore topic-id to active and bump :restore. Returns {:success true} or
   {:success false :error _}, so a throw never strands the caller's token."
  [user-id topic-id]
  #?(:clj (try
            (db/restore-topic! user-id topic-id)
            (commands/bump! user-id :restore)
            {:success true}
            (catch Exception e
              (tel/error! {:id ::restore-topic!} e)
              {:success false :error "Failed to restore"}))
     :cljs nil))

(e/defn ExtractActions []
  (e/client
    (let [user-id dctx/user-id topic-id dctx/topic-id root-topic-id dctx/root-topic-id
          extract-status dctx/extract-status navigate! dctx/navigate! origin dctx/origin on-done! dctx/on-done!
          kind dctx/kind
          ;; Local modal state — CLJS-side atom flipped by the History button
          ;; and the modal's own dismiss handlers (backdrop click / Escape / X).
          !history-open? (atom false)
          ;; Reactive :refresh value powers the modal's re-query on session
          ;; mutations (advance/touch/postpone/done/restore/priority-change all
          ;; bump :refresh, so the table updates immediately after each event).
          history-refresh (e/server (e/watch (us/get-atom user-id :refresh)))
          ;; Review-unit topic: the entity History AND Priority act on. In PDF
          ;; context (extract-status nil per content_toolbar.cljc's pass-through),
          ;; :root-topic-id is the PDF root (topic_page.cljc passes
          ;; `(or pdf-root-id root-topic-id)`), so both scope to the document,
          ;; not the page — matching get-learning-queue, which excludes
          ;; kind 'page'. For extract/wiki/epub (extract-status non-nil), each
          ;; topic is its own review unit. The rule lives in
          ;; document-options-targets, so History and Priority cannot disagree.
          review-topic-id (:review-id (doc-options-targets/targets
                                        {:context-mode dctx/context-mode :extract-status extract-status
                                         :root-topic-id root-topic-id :topic-id topic-id}))]

      ;; History button — visible for all topic kinds (per spec §8.1). Sits
      ;; immediately before Done/Restore so when extract-status is set the
      ;; order reads History → Done; on PDF roots (extract-status nil) it
      ;; stands alone.
      (dom/button
        (dom/props {:class "btn btn-sm btn-secondary"
                    :style {:font-weight "500"}
                    :aria-label "History"})
        (tooltip/Tooltip! "View repetition history for this topic")
        (icons/Icon :history :size 16)
        (dom/span (dom/props {:class "icon-label"}) (dom/text "History"))
        (dom/On "click" (fn [_] (reset! !history-open? true)) nil))

      ;; Modal mounted unconditionally — its body is gated on `@!history-open?`,
      ;; so an unopened modal is a cheap no-op in the reactive graph.
      (HistoryModal review-topic-id !history-open? history-refresh)

      ;; Priority control moved into the Document-Options modal (C5); no longer
      ;; an inline stepper here.

      ;; Done/Restore button — only for extract topics (not PDF pages).
      ;; The Done branch stays mounted through the done→:refresh flip by gating
      ;; on on-done! presence, NOT extract-status. done-topic!* bumps :refresh,
      ;; which re-derives extract-status "active"→"done" in the same tick the
      ;; token's success arm needs; in a queue (on-done! set) that flip would
      ;; otherwise swap Done→Restore and unmount the in-flight token before
      ;; on-done! (swap! !queue-idx inc) fires — the regression. on-done! is
      ;; stable for the item, so (or (some? on-done!) …) holds the branch, and
      ;; the token itself drives :disabled (re-arms on spend, never strands the
      ;; button). In doc-context (on-done! nil) the branch tracks live status and
      ;; toggles Done→Restore in place. Do NOT mutate a branch-coupled atom in
      ;; the token body — it recreates !done-click and retracts the token before
      ;; dispatch (the earlier !busy hold's stuck-disabled failure).
      (when (some? extract-status)
        (if (or (some? on-done!) (= extract-status "active"))
          ;; Active, or any queue item: show Done
          (let [!done-click (atom nil)
                done-click (e/watch !done-click)
                [t _] (e/Token done-click)
                !done-button (atom nil)]
            (dom/button
              (dom/props {:class "btn btn-sm btn-secondary done-toggle"
                          :style {:font-weight "500"}
                          :aria-pressed "false"
                          :aria-label "Done"})
              (dom/props {:disabled (some? t)})
              (tooltip/Tooltip! "Mark as fully processed (extracted/carded everything useful)")
              (DoneToggleFace false "Done" "Restore")
              (reset! !done-button dom/node)
              (let [node dom/node]
                (bus/publish-invoker! :done (fn [] (.click node)))
                (e/on-unmount (fn [] (bus/retract-invoker! :done))))
              ;; A click while the button shows its done look would mark the
              ;; same topic again and skip the next one.
              ;; The click captures the topic and its Pending Edit, so the
              ;; Offload thunk below never changes while it runs. In a queue
              ;; it also holds the editor until the next body is in; in the
              ;; Library nothing would clear a hold (save-first/tap-done!).
              ;; In a queue, a card shown in place of the body writes its
              ;; Pending Edit first (D8, session-card/leave-shown!).
              (dom/On "click" (fn [e]
                                (when-not (motion/held? (.-currentTarget e))
                                  (when on-done! (session-card/leave-shown!))
                                  (reset! !done-click
                                    (save-first/tap-done! topic-id (some? on-done!)
                                      (save-first/editor-body-kind? kind) user-id))))
                nil))
            ;; One Offload saves the Pending Edit, then marks the topic done.
            ;; on-done! (queue contexts /learn, subset-review) advances !queue-idx
            ;; and unmounts this component, so it rides an e/on-unmount in the
            ;; SUCCESS arm — it fires only after done-topic! commits and (t)
            ;; unmounts the frame, never on failure.
            (when t
              (let [r (e/server (e/Offload #(done-topic!* user-id (:topic-id done-click)
                                               (:pending done-click))))]
                (case r
                  (if (:success r)
                    ;; The button shows its done look for a moment before the
                    ;; queue moves on, so the reader sees the Done land.
                    (do (when on-done!
                          (e/on-unmount (fn [] (motion/press-then! @!done-button on-done!))))
                        (case (save-first/mark-edit-saved! (:saved-edit-id r))
                          (t)))
                    ;; The banner strip shows "Save before Done failed: …".
                    ;; Stay on the topic; the editor takes typing again.
                    (case (save-first/release-editor!)
                      (t (:error r))))))))

          ;; Done status: the same toggle, pressed. It stays a separate branch
          ;; with its own token, :restore invoker and navigation — only the look
          ;; is shared (plans/done-state-visibility.md, S3).
          (let [!restore-click (atom nil)
                restore-click (e/watch !restore-click)]
            (dom/button
              (dom/props {:class "btn btn-sm btn-secondary done-toggle"
                          :style {:font-weight "500"}
                          :aria-pressed "true"
                          :aria-label "Done"})
              (tooltip/Tooltip! "Done. Click to restore it to the active review queue.")
              (DoneToggleFace true "Done" "Restore")
              (let [node dom/node]
                (bus/publish-invoker! :restore (fn [] (.click node)))
                (e/on-unmount (fn [] (bus/retract-invoker! :restore))))
              (dom/On "click" (fn [_] (reset! !restore-click (str (random-uuid)))) nil))
            (let [[t _] (e/Token restore-click)]
              (when t
                (let [r (e/server (e/Offload #(restore-topic!* user-id topic-id)))]
                  (case r
                    (if (:success r)
                      (if (and navigate! origin)
                        (case (navigate! origin) (t))
                        (t))
                      (t (:error r))))))))))

      ;; Delete button — hidden, triggered via overflow menu proxy
      (when (some? extract-status)
        ;; !delete-state tracks ONLY the modal: nil | :confirming.
        ;; Navigation happens directly in the click handler (matching the
        ;; Done/Restore pattern). A reactive watch on a post-delete :deleted
        ;; status would race with TopicPage's :refresh-driven re-query — the
        ;; overview becomes nil after delete, extract-status becomes nil, this
        ;; whole subtree unmounts, the atom is destroyed before its watch can
        ;; fire, and navigation never runs (URL stays on the deleted topic).
        (let [!delete-state (atom nil)
              delete-state (e/watch !delete-state)]
          (dom/button
            ;; Ghost red. The confirm dialog below keeps the fill.
            (dom/props {:class "btn btn-sm btn-danger toolbar-overflow-item"
                        :style {:padding "4px 10px" :font-size "12px"}
                        :aria-label "Delete"})
            (tooltip/Tooltip! "Delete this extract and its cards")
            (icons/Icon :trash-2 :size 16)
            (dom/span (dom/props {:class "icon-label"}) (dom/text "Delete"))
            (let [node dom/node]
              (bus/publish-invoker! :delete-document (fn [] (.click node)))
              (e/on-unmount (fn [] (bus/retract-invoker! :delete-document))))
            (dom/On "click" (fn [_] (reset! !delete-state :confirming)) nil))
          (when (= delete-state :confirming)
            (dom/div
              (dom/props {:class "modal-backdrop"})
              (dom/On "click" (fn [_] (reset! !delete-state nil)) nil)
              (modal/ModalEscape (fn [] (reset! !delete-state nil)) "Confirm delete")
              (dom/div
                (dom/props {:class "modal-content modal-sm"})
                (dom/On "click" (fn [e] (.stopPropagation e)) nil)
                (dom/div
                  (dom/props {:class "confirm-modal-body"})
                  (dom/p (dom/text (str "Delete this extract and all its cards? You can undo for " undo-window/label "."))))
                (dom/div
                  (dom/props {:class "confirm-modal-actions"})
                  (dom/button
                    (dom/props {:class "btn btn-secondary"})
                    (dom/text "Cancel")
                    (dom/On "click" (fn [_] (reset! !delete-state nil)) nil))
                  (dom/button
                    (dom/props {:class "btn btn-danger-fill"})
                    (dom/text "Delete")
                    (let [event (dom/On "click" (fn [_] :confirmed) nil)
                          [t _] (e/Token event)]
                      (when t
                        (let [result (e/server (e/Offload #(delete-topic-with-parent! user-id topic-id)))]
                          (if (:success result)
                            (case (e/client (card-components/try-delete-anki-notes! (:note-ids result)))
                              (if navigate!
                                (case (cond
                                        (:parent-id result) (navigate! :viewer (nav/nav-topic (:parent-id result) origin))
                                        origin (navigate! origin)
                                        :else (navigate! :library))
                                  (case (reset! !delete-state nil) (t)))
                                (case (reset! !delete-state nil) (t))))
                            (t (:error result))))))))))))))))
