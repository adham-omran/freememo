(ns freememo.save-first
  "The save-first steps that a queue action shares: the Learn Session's Next
   and Postpone, the extract toolbar's Done and the subset review's Next
   (plans/fix-open-risks.md, D6 and D18, \"A shared save-first namespace\").

   It holds the Pending Edit read (`pending-edit`), the mark-saved step
   (`mark-edit-saved!`), the hold and release of the editor (`hold-editor!`,
   `release-editor!`), Done's click (`tap-done!`), the save-then-act step
   (`save-then-act!*`) and the Next gate (`tap-next!`, `next-gate-closed?`, `advanced!`).

   Inv : this namespace requires none of `freememo.learn-session`,
         `freememo.topic-page`, `freememo.document-view` or any
         `freememo.content-toolbar*` namespace, so the extract toolbar and the
         subset review can require it with no cycle. It requires only the
         editor, the merged-window helpers, the editor pane's save step and, on
         the server, the Activity monitor and Telemere."
  (:require
   [freememo.rich-text-editor :as editor]
   [freememo.merged-window :as merged-window]
   [freememo.editor-pane :as editor-pane]
   [freememo.reading-anchor :as reading-anchor]
   #?(:clj [freememo.activity :as activity])
   #?(:clj [taoensso.telemere :as tel])))

(defn pending-edit
  "The editor's edit that no save has acknowledged yet, or nil.

   Pre : client scope, read at the tap on Next, Postpone or Done.
   Post: nil, or `{:html :save-scope :edit-id :edit-seq}` for an edit by
         `user-id`. The seq goes to the server's order gate (ADR-0007). The
         save scope is the one captured when the edit was made, so the edit is
         written to the topic it was made in.
   Inv : the same test as the auto-save (`merged-window/save-needed?`). An edit
         whose auto-save already landed gives nil, so an action with no edit sends
         no body."
  [user-id]
  (let [dirty @editor/!dirty-html]
    (when (merged-window/save-needed? dirty user-id @editor/!saved-edit-id nil)
      (select-keys dirty [:html :save-scope :edit-id :edit-seq]))))

(defn mark-edit-saved!
  "Tell the editor that the save of a save-first action (Next, Postpone,
   Done) has landed, so the auto-save and the
   in-place body load see the edit as saved.

   Post: `editor/!saved-edit-id` is `edit-id` when the editor still holds that
         edit. A newer edit is left to the auto-save, so a superseded answer
         never moves the mark back. Returns :marked.
   Inv : the Auto-save's rule too (`editor/ack-saved-edit!`)."
  [edit-id]
  (editor/ack-saved-edit! edit-id))

(defn hold-editor!
  "Hold the editor read-only for `topic-id` from the tap on Next or Postpone
   until the next body is in, so a key typed while the save runs changes
   nothing (plans/learn-next-speed/issues/10-edit-during-save-window.md).
   `install-body!` and `destroy-editor!` clear the hold. Only a kind with an
   editor body (`body-kind?`) holds: no editor of another kind installs a body
   that would clear it. Returns the hold."
  [topic-id body-kind?]
  (when body-kind?
    (reset! editor/!held-topic-id topic-id)))

(defn tap-done!
  "The click handler of Done on an extract
   (plans/fix-open-risks/issues/03-done-saves-pending-edit-first.md, D2, D7).

   Pre : client scope, at the click. `advances-queue?` is true when Done moves
         a queue on (a Learn Session or a subset review: `on-done!` is set).
         `body-kind?` is `editor-body-kind?` of the topic.
   Post: the Done event `{:id :topic-id :pending}`, a fresh `:id` per click.
         The editor is held read-only for `topic-id` only when Done advances a
         queue on a kind with an editor body: in the Library no new body is
         installed after Done, so a hold there would never clear."
  [topic-id advances-queue? body-kind? user-id]
  (hold-editor! topic-id (and advances-queue? body-kind?))
  {:id (str (random-uuid)) :topic-id topic-id :pending (pending-edit user-id)})

(defn release-editor!
  "The save failed and the session stays on the topic: the editor takes edits
   again. Returns :released."
  []
  (reset! editor/!held-topic-id nil)
  :released)

(defn save-then-act!*
  "Save the topic's Pending Edit, then run `act!`. Next, Postpone, Done and the
   subset review's Next call this from `e/Offload`, so neither write holds the
   session thread.

   Pre : `pending` is nil or a `pending-edit` value. `what` names the action in
         the banner strip (\"Next\", \"Postpone\", \"Done\"). `act!` is a
         thunk that writes the action, such as the topic's next review.
   Post: `{:success true :saved-edit-id id-or-nil}` after both writes. On a
         failure, `{:success false :error text}`: `act!` did not run when the
         save failed, and one `action-failure` row (\"Save before <what>\", or
         `what` when `act!` threw) puts the error in the banner strip. The
         caller then stays on the topic.
   Inv : the save runs before `act!`, with the save scope of the edit, so a
         failed save never moves the session past the edit. Never throws,
         because an exception would cross the `e/server` boundary.

   Body-level reader conditional: Electric compiles the `e/Offload` call site
   on both peers, so the var must exist on CLJS."
  [user-id id pending what act!]
  #?(:clj
     (let [fail! (fn [action error]
                   (let [text (or (activity/error-message error) "The edit was not saved.")]
                     (try
                       (activity/record-failure! user-id {:error text :what action :subject-id id})
                       ;; The banner row is lost; the log keeps the failure.
                       (catch Exception e
                         (tel/error! {:id ::record-failure-failed
                                      :data {:user-id user-id :what action :subject-id id}}
                           e)))
                     {:success false :error text}))]
       (try
         (let [saved (if pending
                       (editor-pane/save-editor-html!*
                         (editor-pane/save-map pending user-id))
                       {:success true})]
           (if (:success saved)
             (do (act!)
                 {:success true :saved-edit-id (:edit-id pending)})
             (fail! (str "Save before " what) (:error saved))))
         (catch Exception ex
           (fail! what ex))))
     :cljs nil))

;; ---------------------------------------------------------------------------
;; The Next gate
;; (plans/learn-next-speed/issues/03-next-enabled-when-body-shown.md,
;;  plans/learn-next-speed/issues/08-gate-waits-after-early-body.md)
;;
;; A tap on Next closes the gate. The gate opens when the next topic shows:
;; for a topic whose body is in the editor, when `install-body!` (or a cold
;; editor build) puts that topic's body in. A slow network then cannot let a
;; second tap skip a topic that never appeared, and a fast device has no fixed
;; floor.
;;
;; The minimum blocks a double tap. It applies to the tap, not to the button:
;; a tap counts only when its input time is `next-min-ms` or more after the
;; previous tap (`:at`). A timer cannot hold the minimum, because a long task
;; of the topic switch often starts just after an early body and delays the
;; timer by 300 to 400 ms (ticket 08). The input time of a tap does not move
;; when a long task delays its dispatch.
;;
;; Each mark below is set by a timer of its own tap, after the advance:
;;
;;   :timer? `next-timer-ms` after the advance. It opens a topic of another
;;           kind (PDF, video, audio), which has no "content shown" signal.
;;   :cap?   `next-cap-ms` after the advance. It opens the gate on any topic,
;;           so a body that never arrives cannot hold Next disabled for ever.
;; ---------------------------------------------------------------------------

(def ^:private next-min-ms 150)
(def ^:private next-timer-ms 500)
(def ^:private next-cap-ms 10000)

(defn editor-body-kind?
  "Whether a topic of `kind` shows its body in the editor, so that the Next
   gate opens on the editor's signal. Every other kind keeps the timer."
  [kind]
  (contains? reading-anchor/editor-kinds kind))

(defn next-gate-closed?
  "Whether Next is disabled.

   Pre : `gate` is nil (no tap yet, or a failed Next) or
         `{:id :from :at & marks}`, where `:from` is the tapped topic and `:at`
         the tap's input time. `topic-id` is the topic in view. `shown-id` is
         the topic whose body is in the editor
         (`(:topic-id @editor/!editor-state)`). `body-kind?` is
         `editor-body-kind?` of the topic in view.
   Post: false with no gate and after the cap. Otherwise true until the queue
         has moved past the tapped topic and the new topic shows: its body is
         in the editor, or the timer of another kind has run.
   Inv : a plain fn, so `:disabled` changes only when the answer does. It has
         no minimum: `tap-allowed?` holds the minimum on the tap."
  [gate topic-id shown-id body-kind?]
  (boolean
    (and gate
         (not (:cap? gate))
         (or (= topic-id (:from gate))
             (if body-kind?
               (not= shown-id topic-id)
               (not (:timer? gate)))))))

(defn tap-allowed?
  "Whether a tap on Next at input time `t` counts.

   Pre : the arguments of `next-gate-closed?`, and `t`, the tap's
         `event.timeStamp` (the clock of `:at`).
   Post: true when the gate is open and `t` is `next-min-ms` or more after the
         previous tap's `:at`. So the second tap of a double tap never counts,
         even when the next body is already in or a long task dispatches the
         tap late."
  [gate topic-id shown-id body-kind? t]
  (and (not (next-gate-closed? gate topic-id shown-id body-kind?))
       (or (nil? (:at gate))
           (>= (- t (:at gate)) next-min-ms))))

(defn mark-gate
  "`gate` with `mark` set, when `gate` is still the gate of tap `id`. A timer
   of an earlier tap leaves a later gate as it is."
  [gate id mark]
  (if (and gate (= id (:id gate)))
    (assoc gate mark true)
    gate))

(defn- mark-gate-later!
  "Set `mark` on the gate of tap `id` after `ms`."
  [!gate id mark ms]
  #?(:cljs (js/setTimeout (fn [] (swap! !gate mark-gate id mark)) ms)
     :clj nil))

(defn tap-next!
  "The click handler of Next. It runs before Electric sees the click, so a
   second tap in the same frame finds the gate closed.

   Pre : `t` is the tap's `event.timeStamp`.
   Post: nil when the tap does not count (`tap-allowed?`). Otherwise the gate
         is closed on `topic-id` with `:at t`, the editor is held read-only
         (`hold-editor!`), and the result is the Next event
         `{:id :topic-id :pending}`."
  [!gate topic-id body-kind? user-id t]
  (when (tap-allowed? @!gate topic-id (:topic-id @editor/!editor-state) body-kind? t)
    (let [id (str (random-uuid))]
      (reset! !gate {:id id :from topic-id :at t})
      (hold-editor! topic-id body-kind?)
      {:id id :topic-id topic-id :pending (pending-edit user-id)})))

(defn advanced!
  "The queue has moved past the tapped topic: start the timer of other kinds
   and the cap for the gate of tap `id`."
  [!gate id]
  (mark-gate-later! !gate id :timer? next-timer-ms)
  (mark-gate-later! !gate id :cap? next-cap-ms)
  :advanced)
