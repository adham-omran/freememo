(ns freememo.command-bus
  "Client-side command dispatch. All three invocation frontends — buttons,
   keyboard shortcuts, command palette — funnel through dispatch!; the
   registry entry's exec mode (freememo.commands/exec-mode) decides the path:

     :client   a synchronous client handler runs immediately
               (navigation, modal toggles, queries)
     :queue    the invocation is shipped to the server's optimistic queue
               by QueueInvoker (mounted once in Main); the pump executes the
               run-command! method and bumps the command's :views
     :electric a mounted Electric component owns the flow (e.g. AnkiConnect
               fetches run in the browser); it consumes its invocations via
               (Requests <command-id>) + consume!
     :ui-button a mounted button component owns the flow and publishes an
               invoke handle via publish-invoker!; dispatch! calls it.
               Availability = the handle is published (button mounted &
               enabled), replacing the old hidden-button-ref nil check.

   Context: mounted views publish what commands need (active tab, navigate!,
   topic-id, modal atoms, …) into !ctx via publish-ctx!/retract-ctx!.
   Publishers MUST retract on unmount (e/on-unmount) — a stale key makes a
   command look available after its owner is gone (violation = publisher bug).

   Availability contract: a command is available iff its :when set (if any)
   contains the active tab AND its preparer (if any) returns non-nil payload
   from the current context. dispatch! on an unavailable command is a safe
   no-op returning :unavailable.

   Payload contract: payloads cross the Electric wire for :queue commands —
   they MUST be plain serializable data (violation = preparer/caller bug).

   Design note: this is a deliberate hand-rolled pub/sub, not forms.md's
   e/amb service pattern — commands fire app-wide from keyboard/palette,
   but the button that owns a command's flow may be off-page (unmounted)
   at invocation time, so there is no single reactive scope to run an
   e/amb service in. QueueInvoker below IS the idiomatic service-pattern
   part: it owns the :queue lane's reactive lifecycle via e/diff-by +
   e/Token, same as any other Electric service."
  (:require [hyperfiddle.electric3 :as e]
            [freememo.command-targets :as targets]
            [freememo.commands :as commands]
            [freememo.interaction-trail :as trail]
            [freememo.navigation :as nav]
            [freememo.learn-resume :as resume]
            [freememo.optimistic :as opt]
            [freememo.undo-scope :as undo-scope]))

;; ── Context ────────────────────────────────────────────────────────────────

(defonce !ctx (atom {}))

(defn publish-ctx!
  "Merge `m` into the command context. Returns nil."
  [m]
  (swap! !ctx merge m)
  nil)

(defn retract-ctx!
  "Remove `ks` from the command context. Call from e/on-unmount. Returns nil."
  [ks]
  (swap! !ctx #(apply dissoc % ks))
  nil)

(defn retract-ctx-value!
  "Remove `k` from the command context iff it still holds `v`. Call from
   e/on-unmount when another mount may publish the same key first — a toolbar
   remounting between documents — so the old unmount cannot delete the new
   publisher's value. Returns nil."
  [k v]
  (swap! !ctx #(if (identical? v (get % k)) (dissoc % k) %))
  nil)

;; ── Focus target ───────────────────────────────────────────────────────────
;; The target the palette and the keyboard act on: what the focused surface
;; (a tree row, an editor) would hand the context menu. One at a time, and the
;; owner key keeps a late retract from clearing a newer publisher's target.

(defn publish-focus-target!
  "Make `target` the focus target. `owner` is any value unique to the
   publisher, conventionally its DOM node.
   Pre : `target` satisfies freememo.command-targets' target shape.
   Post: (:focus-target @!ctx) is `target`. Returns nil."
  [owner target]
  (swap! !ctx assoc :focus-target target :focus-target-owner owner)
  nil)

(defn retract-focus-target!
  "Clear the focus target if `owner` still holds it. Returns nil.
   Post: a newer publisher's target is never cleared."
  [owner]
  (swap! !ctx (fn [ctx]
                (if (identical? owner (:focus-target-owner ctx))
                  (dissoc ctx :focus-target :focus-target-owner)
                  ctx)))
  nil)

(defn retract-focus-target-where!
  "Clear the focus target if `pred` accepts its owner. A kept page that hides
   calls this with \"is the owner inside me\", because a hidden row cannot
   send the focusout that would retract its own target. Returns nil.
   Post: a target owned by another surface stays."
  [pred]
  (swap! !ctx (fn [ctx]
                (if (and (contains? ctx :focus-target-owner)
                         (pred (:focus-target-owner ctx)))
                  (dissoc ctx :focus-target :focus-target-owner)
                  ctx)))
  nil)

(defn- context-target
  "The focus target, when `entry` applies to it; else nil."
  [entry ctx]
  (let [target (:focus-target ctx)]
    (when (targets/applicable? entry target) target)))

;; ── Input requests ─────────────────────────────────────────────────────────
;; A command with :menu-input needs a value before it can run. freememo.context-
;; menu registers how to ask for one; dispatch! calls it when the payload has
;; no :input yet.

(defonce !input-requester (atom nil)) ; (fn [command-id target]) | nil

(defn register-input-requester!
  "Install the fn dispatch! calls to collect a :menu-input value. Returns nil."
  [f]
  (reset! !input-requester f)
  nil)

;; ── Client handlers and preparers ──────────────────────────────────────────
;; Registered at namespace load by the ns that owns the behavior — the client
;; mirror of (defmethod optimistic/run-command! …) on the server.

(defonce !handlers (atom {}))   ; command-id → (fn [ctx payload])
(defonce !preparers (atom {}))  ; command-id → (fn [ctx] payload | nil=unavailable)

(defn register-handler!
  "Client handler for a :client-exec command. Last registration wins."
  [command-id f]
  (swap! !handlers assoc command-id f)
  nil)

(defn register-preparer!
  "Payload preparer: builds a command's payload from the context when the
   invoker (keyboard/palette) has none. Returning nil marks the command
   unavailable. Must be side-effect-free apart from reads (may read DOM
   selection)."
  [command-id f]
  (swap! !preparers assoc command-id f)
  nil)

;; ── Invoker handles (:ui-button exec) ──────────────────────────────────────
;; A mounted button component owns an Electric flow (tokens, e/server calls in
;; its own reactive scope) that cannot run outside it. The component publishes
;; a 0-arg invoke handle (typically #(.click node)) so keyboard/palette/menus
;; trigger the SAME flow the visible button runs.

(defonce !invokers (atom {}))   ; command-id → {publisher-key → 0-arg client fn}

(def ^:private sole-publisher
  "The publisher key a 2-arity publish uses.

   Most :ui-button commands have exactly one component that can be mounted, so
   they need no key and share this one. A command with two or more possible
   publishers MUST pass distinct keys — see the 3-arity."
  ::sole)

(defn publish-invoker!
  "Publish the invoke handle for a :ui-button command. The publisher MUST
   retract on unmount (e/on-unmount) — see the context contract above.

   Pre : with the 3-arity, `publisher-key` is unique per mounted publisher and
         equal between a publish and its matching retract. The publisher's DOM
         node is the natural choice: every publisher already holds one, and two
         mounted components can never share it.
   Post: the command is available while at least ONE publisher holds it.

   The key exists because the registry is per command, not per component, and
   two components CAN publish the same command at once. :copy-card is the
   deliberate case — one command, three surfaces (the card edit modal, the
   occlusion modal, the score toolbar), and a score topic holding a basic card
   mounts two of them together. Without a key the second publish overwrites the
   first, and whichever unmounts first retracts the command out from under the
   one still on screen, leaving a visible button the palette calls unavailable.

   :done has the same shape today (content_toolbar_extract and pdf_toolbar both
   publish it on a PDF page) and has not been migrated."
  ([command-id f] (publish-invoker! command-id sole-publisher f))
  ([command-id publisher-key f]
   (swap! !invokers update command-id assoc publisher-key f)
   nil))

(defn retract-invoker!
  "Remove one publisher's handle. Pre: `publisher-key` matches the publish.
   Post: the command-id key is gone once its LAST publisher retracts, so
   `available?`'s contains? check stays exact."
  ([command-id] (retract-invoker! command-id sole-publisher))
  ([command-id publisher-key]
   (swap! !invokers
     (fn [m]
       (let [remaining (dissoc (get m command-id) publisher-key)]
         (if (seq remaining)
           (assoc m command-id remaining)
           (dissoc m command-id)))))
   nil))

;; A command that is refused for now but stays visible. The palette lists it
;; disabled, with the reason beside it. `available?` stays false, so the chord
;; and every other caller do nothing. A publisher sets it while the cause holds
;; and clears it on unmount (plans/remove-toasts.md A-12).
(defonce !blocked (atom {}))   ; command-id -> reason string

(defn block!
  "Show `command-id` as disabled with `reason` in the palette.
   Post: `blocked-reason` returns `reason`. Returns nil."
  [command-id reason]
  (swap! !blocked assoc command-id reason)
  nil)

(defn unblock!
  "Undo `block!`. Returns nil."
  [command-id]
  (swap! !blocked dissoc command-id)
  nil)

(defn blocked-reason
  "The reason `command-id` is shown disabled, or nil. Pre: `blocked` is the map
   in `!blocked` (a caller that watches it passes its value)."
  [blocked command-id]
  (get blocked command-id))

(defn- invoker-for
  "Any one mounted publisher's handle, or nil.
   Post: with several publishers the choice is arbitrary but every candidate is
   mounted, so whichever runs is a live button. Only :copy-card reaches this,
   and its three surfaces are mutually exclusive in what a user is looking at."
  [command-id]
  (first (vals (get @!invokers command-id))))

(defn run-invoker!
  "Run a mounted publisher's handle for `command-id`, with no registry lookup.
   For plain-CLJS callers (the selection popover, a target handler) that drive
   an invoker the registry does not list, such as :persist-gen-settings.
   Post: true when a handle ran, false when none is mounted."
  [command-id]
  (if-let [invoke (invoker-for command-id)]
    (do (invoke) true)
    false))

;; ── Invocation queue (for :queue and :electric exec) ───────────────────────

(defonce !invocations (atom []))  ; [{:invocation-id :command-id :payload}]

(defn consume!
  "Remove one invocation. QueueInvoker and :electric owners MUST call this
   exactly once per handled invocation (missing = replay on remount)."
  [invocation-id]
  (swap! !invocations (fn [v] (filterv #(not= invocation-id (:invocation-id %)) v)))
  nil)

;; ── Dispatch ───────────────────────────────────────────────────────────────

(defn- run-nav!
  "Generic :nav execution from pure registry data (:nav-tab + payload)."
  [{:keys [nav-tab] :as entry} ctx payload]
  (when-let [navigate! (:navigate! ctx)]
    (case (:id entry)
      ;; A topic target: the first subject, from the surface it was opened on.
      :open-topic          (navigate! nav-tab (nav/nav-topic (-> payload :subjects first :topic-id)
                                                (-> payload :surface :origin)))
      :start-learn-session (resume/start! navigate!)
      :open-subset-review  (navigate! nav-tab (nav/nav-subset-review (:root-id payload) (:root-name payload)))
      :go-known-ideas      (navigate! nav-tab {:type :knowledge-known})
      (navigate! nav-tab))))

(defn applies-here?
  "True when `command-id`'s declared surface includes the active tab — the
   :when half of the availability contract, WITHOUT the can-act-right-now half.

   The keyboard layer needs the halves apart, because they answer different
   questions. `applies-here?` answers \"is this key the app's on this screen\",
   which is a property of the surface and holds even while no button is
   mounted to serve it. `available?` answers \"can the app act on it right
   now\", which a collapsed toolbar or a non-PDF document can flip at any
   moment. Suppressing the browser default on the second one sends ⌘S to
   Chrome's Save Page dialog on every non-PDF topic — see
   plans/short-keyboard-chords.md.

   Post: true iff the entry exists and its :when is nil or contains the active
         tab. Implies nothing about whether dispatch! will act."
  ([command-id] (applies-here? command-id @!ctx))
  ([command-id ctx]
   (let [{active-when :when :as entry} (commands/command command-id)]
     (boolean (and entry
                   (or (nil? active-when)
                       (contains? active-when (:active-tab ctx))))))))

(defn available?
  "See ns docstring for the availability contract.
   Post: available? ⇒ applies-here? — the surface check is the first half."
  ([command-id] (available? command-id @!ctx))
  ([command-id ctx]
   (let [entry (commands/command command-id)]
     (boolean
       (and entry
            (applies-here? command-id ctx)
            (cond
              (:target entry) (some? (context-target entry ctx))
              (= :ui-button (commands/exec-mode entry)) (contains? @!invokers command-id)
              :else (if-let [prepare (get @!preparers command-id)]
                      (some? (prepare ctx))
                      true)))))))

(def invocation-sources
  "Which frontend invoked a command. :button is every in-page control — toolbar
   buttons, dropdown rows, the undo-history list — and is the default because a
   control that reaches dispatch! without saying otherwise IS one. The keyboard
   handler and the palette name themselves, so the trail can answer whether a
   bound chord is ever pressed. :menu is a context-menu row. :menu-bar is the
   desktop app's menu bar, which calls freememo.keyboard/run-menu-command."
  #{:button :keyboard :palette :menu :menu-bar})

(defn dispatch!
  "Invoke a command. With no `payload`, resolves one via the registered
   preparer (buttons that already hold their data pass it explicitly).
   `source` ∈ invocation-sources, default :button — see that var.
   Returns :dispatched | :awaiting-input | :unavailable | :unknown-command.

   A target entry (:target in the registry) checks its target HERE, at the
   boundary, because a non-nil payload skips available?: a payload the entry
   does not apply to is :unavailable whoever sent it. With no payload the
   target comes from the focus target. An entry with :menu-input and no
   :input yet hands the target to the input requester and returns
   :awaiting-input — the requester dispatches again once it has the value.
   Post: :dispatched ⇒ the effect ran (client) or exactly one invocation was
   queued (queue/electric); exactly one :command trail entry is recorded on
   EVERY path, including the two refusals — an :unavailable a user keeps
   retrying is the signal that a command's availability rule is wrong, and
   dropping it would hide that."
  ([command-id] (dispatch! command-id nil :button))
  ([command-id payload] (dispatch! command-id payload :button))
  ([command-id payload source]
   (let [entry (some-> (commands/command command-id) (assoc :id command-id))
         ctx @!ctx
         target? (some? (:target entry))
         payload (if (and target? (nil? payload)) (context-target entry ctx) payload)
         result
         (cond
           (nil? entry) :unknown-command
           (and target? (not (targets/applicable? entry payload))) :unavailable
           (and (not target?) (nil? payload) (not (available? command-id ctx))) :unavailable

           (and (:menu-input entry) (not (contains? payload :input)))
           (if-let [request! @!input-requester]
             (do (request! command-id payload) :awaiting-input)
             :unavailable)

           :else
           (let [payload (or payload
                             (when-let [prepare (get @!preparers command-id)]
                               (prepare ctx))
                             {})]
             (case (commands/exec-mode entry)
               :client
               (if-let [handle (get @!handlers command-id)]
                 (do (handle ctx payload) :dispatched)
                 (if (:nav-tab entry)
                   (do (run-nav! entry ctx payload) :dispatched)
                   :unavailable))

               :ui-button
               (if-let [invoke (invoker-for command-id)]
                 (do (invoke) :dispatched)
                 :unavailable)

               ;; :surface holds client-only handles, so a queued target
               ;; carries only its subjects and input across the wire.
               (:queue :electric)
               (do (swap! !invocations conj {:invocation-id (random-uuid)
                                             :command-id command-id
                                             :payload (if target?
                                                        (targets/wire-payload payload)
                                                        payload)})
                   :dispatched))))]
     ;; Payload is deliberately NOT recorded — it carries user content (a search
     ;; string, a pasted card body). Command id, source, exec mode and outcome
     ;; are what the trail is for.
     (trail/record! :command {:command-id command-id
                              :source source
                              :exec (some-> entry commands/exec-mode)
                              :active-tab (:active-tab ctx)
                              :result result})
     result)))

;; ── Electric bridges ───────────────────────────────────────────────────────

(e/defn QueueInvoker
  "Ships :queue-exec invocations to the server's optimistic queue, exactly
   once each (token keyed by invocation id, mirroring CommandDispatcher).
   Mounted once in Main."
  [user-id]
  (e/client
    (e/for [inv (e/diff-by :invocation-id
                  (filterv #(= :queue (commands/exec-mode (commands/command (:command-id %))))
                    (e/watch !invocations)))]
      (let [[t _] (e/Token (:invocation-id inv))]
        (when t
          (when-some [_ (opt/enqueue! {:type (:command-id inv)
                                       :payload (:payload inv)})]
            (t)
            (consume! (:invocation-id inv))))))))

(e/defn Requests
  "Differential collection of pending invocations for `command-id` — the
   consumption side for :electric-exec commands. Owner pattern:
     (e/for [{:keys [invocation-id payload]} (bus/Requests :quick-sync)]
       …run the flow… (bus/consume! invocation-id))"
  [command-id]
  (e/client
    (e/diff-by :invocation-id
      (filterv #(= command-id (:command-id %)) (e/watch !invocations)))))

;; ── App-shell handlers ─────────────────────────────────────────────────────
;; Owned here because they act purely on shell context published by Main.

;; Cmd-Z undoes the newest entry the current view shows (plans/remove-toasts.md
;; 1.8.1). The server cannot see the view, so the payload carries the subjects.
;; Body-level reader conditional: the var must exist on both peers.
(register-preparer! :undo-newest
  (fn [ctx]
    #?(:cljs {:shown (undo-scope/shown-undo-subjects ctx)}
       :clj {:shown []})))

(register-handler! :open-undo-history
  (fn [ctx _payload]
    (some-> (:undo-modal-open-atom ctx) (reset! true))))

;; The panel is a toggle, not a destination: opening it changes no route, so the
;; handler flips the shell's atom rather than navigating. Same shape as
;; :open-undo-history above.
(register-handler! :open-activity
  (fn [ctx _payload]
    (some-> (:activity-open-atom ctx) (reset! true))))

(register-handler! :open-whats-new
  (fn [ctx _payload]
    (when-let [open! (:open-whats-new! ctx)] (open!))))

(register-handler! :toggle-assistant-pane
  (fn [ctx _payload]
    (when-let [toggle! (:toggle-assistant-pane! ctx)]
      (toggle!))))

;; The assistant history commands. RightSidePanel publishes the four fns and
;; :active-chat-id while a viewer document is open, and each fn opens the panel
;; first where it shows UI. A nil :active-chat-id hides rename and delete.
(register-handler! :show-assistant-history
  (fn [ctx _payload]
    (when-let [show! (:show-assistant-history! ctx)]
      (show!))))

(register-handler! :new-assistant-chat
  (fn [ctx _payload]
    (when-let [new-chat! (:new-assistant-chat! ctx)]
      (new-chat!))))

(register-preparer! :edit-assistant-chat-title
  (fn [ctx] (when (some? (:active-chat-id ctx)) {})))

(register-handler! :edit-assistant-chat-title
  (fn [ctx _payload]
    (when-let [rename! (:rename-active-assistant-chat! ctx)]
      (rename!))))

(register-preparer! :delete-active-assistant-chat
  (fn [ctx] (when-some [chat-id (:active-chat-id ctx)] {:chat-id chat-id})))

(register-handler! :delete-active-assistant-chat
  (fn [ctx payload]
    (when-let [delete! (:delete-assistant-chat! ctx)]
      (delete! (:chat-id payload)))))

;; Chat forks (plans/assistant-chat-forks.md §4.7.1). :active-chat-branch is
;; [chat-id excluded?] while the active chat is a fork, else nil.
(register-preparer! :fork-assistant-chat
  (fn [ctx] (when (some? (:active-chat-id ctx)) {})))

(register-handler! :fork-assistant-chat
  (fn [ctx _payload]
    (when-let [fork! (:fork-active-assistant-chat! ctx)]
      (fork!))))

(register-preparer! :exclude-assistant-branch
  (fn [ctx] (when-let [[chat-id excluded?] (:active-chat-branch ctx)]
              (when-not excluded? {:chat-id chat-id}))))

(register-handler! :exclude-assistant-branch
  (fn [ctx payload]
    (when-let [set-excluded! (:set-assistant-chat-excluded! ctx)]
      (set-excluded! (:chat-id payload) true))))

(register-preparer! :include-assistant-branch
  (fn [ctx] (when-let [[chat-id excluded?] (:active-chat-branch ctx)]
              (when excluded? {:chat-id chat-id}))))

(register-handler! :include-assistant-branch
  (fn [ctx payload]
    (when-let [set-excluded! (:set-assistant-chat-excluded! ctx)]
      (set-excluded! (:chat-id payload) false))))

;; Attach image (plans/assistant-enable-attaching-images.md D9). The main
;; composer publishes :open-assistant-image-picker! while it is mounted, which
;; is while the assistant pane is open, so the palette lists the entry only
;; then. The handler runs in the palette's own key or click event, so the
;; browser lets the file input open.
(register-preparer! :attach-assistant-image
  (fn [ctx] (when (some? (:open-assistant-image-picker! ctx)) {})))

(register-handler! :attach-assistant-image
  (fn [ctx _payload]
    (when-let [open-picker! (:open-assistant-image-picker! ctx)]
      (open-picker!))))

(register-handler! :toggle-left-pane
  (fn [ctx _payload]
    (when-let [toggle! (:toggle-left-pane! ctx)]
      (toggle!))))

(register-handler! :show-hierarchy
  (fn [ctx _payload]
    (when-let [show! (:show-left-pane! ctx)]
      (show! "hierarchy"))))

(register-handler! :show-pins
  (fn [ctx _payload]
    (when-let [show! (:show-left-pane! ctx)]
      (show! "pins"))))

;; The nav rail publishes all three while it is mounted, which is always in
;; the signed-in shell.
(register-handler! :toggle-nav-rail
  (fn [ctx _payload]
    (when-let [toggle! (:toggle-nav-rail! ctx)]
      (toggle!))))

(register-handler! :open-nav-rail
  (fn [ctx _payload]
    (when-let [open! (:open-nav-rail! ctx)]
      (open!))))

(register-handler! :go-continue
  (fn [ctx _payload]
    (when-let [open! (:open-continue! ctx)]
      (open!))))

;; The poem reader publishes :poem-topic-id while it is mounted, and it mounts
;; for exactly the topics that have a package — so an absent key IS "this is not
;; a poem". The preparer hides the command on other topics, so the handler
;; only runs for a poem.
(register-preparer! :show-poem-panel
  (fn [ctx] (when (:poem-topic-id ctx) {})))

(register-handler! :show-poem-panel
  (fn [ctx _payload]
    (when-let [request! (:request-poem-panel! ctx)]
      (request! (:poem-topic-id ctx)))))

;; DocumentMainColumn publishes :toggle-card-table! only while a Card Table can
;; mount: not on a structure kind, and not while Cards in Hierarchy is on
;; (plans/supermemo-like-view-of-cards.md D2). An absent fn hides the command.
(register-preparer! :toggle-card-table-view
  (fn [ctx] (when (:toggle-card-table! ctx) {})))

(register-handler! :toggle-card-table-view
  (fn [ctx _payload]
    (when-let [toggle! (:toggle-card-table! ctx)]
      (toggle!))))

;; Cards in Hierarchy (plans/supermemo-like-view-of-cards.md D16, D18).
;; DocumentMainColumn publishes the toggle, which returns the new mode. Turning
;; the mode on opens the Hierarchy Panel on its Hierarchy tab, through the
;; panel's own show fn, so the panel saves that choice like any other. Turning
;; it off leaves the panel as the reader has it.
(register-preparer! :toggle-cards-in-hierarchy
  (fn [ctx] (when (:toggle-cards-in-hierarchy! ctx) {})))

(register-handler! :toggle-cards-in-hierarchy
  (fn [ctx _payload]
    (when-let [toggle! (:toggle-cards-in-hierarchy! ctx)]
      (when (true? (toggle!))
        (when-let [show! (:show-left-pane! ctx)]
          (show! "hierarchy"))))))

;; DocumentMainColumn publishes :toggle-editor-pane! only for a document with a
;; source pane beside the editor (PDF, video, git forge file). :when can name
;; only a tab, so the preparer is the kind gate: an absent fn hides the command
;; (plans/editor-pane-toggle.md §4.2).
(register-preparer! :toggle-editor-pane
  (fn [ctx] (when (:toggle-editor-pane! ctx) {})))

(register-handler! :toggle-editor-pane
  (fn [ctx _payload]
    (when-let [toggle! (:toggle-editor-pane! ctx)]
      (toggle!))))

;; bibliography-peek/BibliographyPeek publishes :open-bibliography-peek! only
;; while the document has a citation; an absent fn hides the command.
(register-preparer! :peek-bibliography
  (fn [ctx] (when (:open-bibliography-peek! ctx) {})))

(register-handler! :peek-bibliography
  (fn [ctx _payload]
    (when-let [toggle! (:open-bibliography-peek! ctx)]
      (toggle!))))

(register-handler! :search
  (fn [ctx payload]
    (when-let [navigate! (:navigate! ctx)]
      (if-let [text (not-empty (:text payload))]
        (navigate! :search (nav/nav-search-query text))
        (navigate! :search)))))
