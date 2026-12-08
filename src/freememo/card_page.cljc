(ns freememo.card-page
  "The Card Page (plans/supermemo-like-view-of-cards.md D3, D12, D28): one
   card at /viewer/card/<id>, a Viewer sub-route. In a Learn Session or a
   Subset Review the same CardPageBody shows in place of the topic body
   instead, and the route does not change (D8, SessionCardPage,
   freememo.session-card).

   The Hierarchy Panel stays on the left, rooted at the card's Source
   Document, with the path down to the card's topic open and the card's row
   current. The card's fields take the place of the topic body
   (freememo.card-page-fields). A small bar above them shows the card's kind,
   its sync state, History, Copy, Delete and Open topic (D12, ticket 08).

   History, Copy and Delete act on what the card's row acts on
   (card-page-fields/bar-subject, the card row's subject): History opens
   today's card history modal for the card or its Occlusion group, Copy
   today's Copy Card modal on the text the fields show (freememo.card-copy),
   and Delete runs the Card Table's delete of the row's whole group
   (optimistic/enqueue-delete-card!, so Anki tombstones stay right), then
   opens the card's topic (D30). Delete writes no Pending Edit first: the
   card is going. A Score card keeps no history, and an Occlusion or Score
   group copies itself in its own editor, so those buttons are absent there.

   Title: the route (main/ViewerContent) owns the tab title through the
   `[:card id]` subject of freememo.page-title. This page writes none.
   Context menu: the bar acts on the card, but each button names its own
   action, so the bar builds no target; a right-click on the card's row in
   the Hierarchy Panel opens the card target. The fields' decision is in
   card-page-fields/CardFields (docs/feature-obligations.md)."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.card-copy :as card-copy]
   [freememo.card-page-fields :refer [CardFields] :as fields]
   [freememo.card-page-save :as save]
   [freememo.command-bus :as bus]
   [freememo.doc-context :as dctx]
   [freememo.hierarchy-side-panel :refer [HierarchySidePanel card-badge]]
   [freememo.optimistic :as opt]
   [freememo.session-card :as session-card]
   [freememo.target-modals :as target-modals]
   [freememo.topic-state :as ts]
   #?(:clj [freememo.user-state :as us])))

(defn copy-card!
  "Copy: open the Copy Card modal on the text the card's fields show now,
   Pending Edits included. Returns nil."
  [view]
  (card-copy/open! (card-copy/copy-request
                     (fields/shown-view view (get @save/!cards (:id view)))))
  nil)

(defn delete-card!
  "Delete: drop the card's Pending Edit unsaved, queue the Card Table's
   delete of every card the row stands for, then `after!`: on the route it
   opens the card's topic (D30), in a session it shows the topic body (D8).
   Returns nil."
  [subject after!]
  (save/discard! (:card-id subject))
  (opt/enqueue-delete-card! (:member-ids subject))
  (when after! (after!))
  nil)

(defn leave-to
  "What Open topic and Delete do after them, by the leave rule `leave`
   (session-card/layer, session-card/leave-step): in a session
   (:show-body) `back!` shows the session topic's body and the route stays
   (D8); in the Viewer (:open-topic) `navigate!` opens the card's topic
   (D10). nil when neither can act."
  [leave back! navigate! topic-id]
  (let [[step & args] (session-card/leave-step leave topic-id)]
    (case step
      :show-body back!
      :navigate (when navigate! #(apply navigate! args))
      nil)))

(defn leave-label
  "The words of the bar's last button: Back to topic in a session
   (:show-body), where it shows the session topic's body again, Open topic
   in the Viewer (:open-topic)."
  [leave]
  (if (= :show-body leave) "Back to topic" "Open topic"))

(e/defn CardPageBar
  "The bar above the fields: the kind badge, the sync state, History, Copy,
   Delete and Open topic. Open topic opens the card's topic. The browser's
   Back returns there too, because the click on the card row pushed this
   page. In a Learn Session or a Subset Review (`leave` :show-body) the
   last button is Back to topic, which shows the session topic's body again,
   and the route does not change (D8)."
  [view navigate! leave]
  (e/client
    (let [[_ badge-class] (card-badge (:kind view))
          leave! (leave-to leave session-card/back! navigate! (:topic-id view))
          sync-state (:sync-state view)
          subject (fields/bar-subject view)
          history-scope (:history-scope subject)]
      (dom/div
        (dom/props {:class "card-page__bar"})
        (dom/span
          (dom/props {:class (str "type-badge " badge-class)})
          (dom/text (:kind-label view)))
        (dom/span
          (dom/props {:class (str "card-page__sync card-page__sync--" (name sync-state))})
          (dom/text (fields/sync-text sync-state)))
        (when history-scope
          (dom/button
            (dom/props {:class "btn btn-secondary btn-sm card-page__history" :type "button"})
            (dom/text "History")
            (dom/On "click" (fn [_] (target-modals/open-card-history! history-scope)) nil)))
        (when (:copyable? subject)
          (dom/button
            (dom/props {:class "btn btn-secondary btn-sm card-page__copy" :type "button"})
            (dom/text "Copy")
            (dom/On "click" (fn [_] (copy-card! view)) nil)))
        (dom/button
          (dom/props {:class "btn btn-secondary btn-sm card-page__delete" :type "button"})
          (dom/text "Delete")
          (dom/On "click" (fn [_] (delete-card! subject leave!)) nil))
        (dom/button
          (dom/props {:class "btn btn-secondary btn-sm card-page__open-topic" :type "button"})
          (dom/text (leave-label leave))
          (dom/On "click" (fn [_] (when leave! (leave!))) nil))))))

(e/defn CardPageBody
  "The Card Page itself: the bar and the card's fields. The route
   (CardPage) and the card layer (SessionCardPage) mount this one
   component. `leave` is the leave rule of session-card/layer: :open-topic
   on the route, :show-body in a session (D8)."
  [user-id view navigate! leave]
  (e/client
    (dom/div
      (dom/props {:class "card-page"})
      (CardPageBar view navigate! leave)
      (CardFields user-id view navigate!))))

(e/defn CardView
  "The card-view of `user-id`'s card `card-id`, or nil for a missing card,
   another account's card and a card whose document is gone or staged (D3).
   The card and tree channels read it again, so a card deleted elsewhere
   reads nil."
  [user-id card-id]
  (e/server
    (let [rev (+ (e/watch (us/get-atom user-id :card-mutations))
                (e/watch (us/get-atom user-id :tree-mutations)))]
      (e/Offload #(fields/card-view* rev user-id card-id)))))

(e/defn SessionCardPage
  "The one card layer: the Card Page of the shown card `card-id` over the
   hidden topic body, last in the document view's content column. Its input
   comes from one place, session-card/layer: in a Learn Session or a Subset
   Review the session's card state, with `leave` :show-body (D8: the route
   does not change, the session does not end, and the session owns the
   title); in the Viewer the route's card, with `leave` :open-topic (D10,
   plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md).

   The field list inside mounts once per card (CardFields), and its unmount
   writes the Pending Edit and ends the visit (ADR-0011), so nothing here
   keys it on anything but the card. A card that reads nil (it was deleted)
   says so in a session, with Back to topic."
  [user-id card-id leave navigate!]
  (e/client
    (let [view (CardView user-id card-id)]
      (dom/div
        (dom/props {:class "session-card-page"})
        (if (some? view)
          (CardPageBody user-id view navigate! leave)
          (dom/div
            (dom/props {:class "card-page card-page--gone"})
            (dom/p (dom/text "This card is not available."))
            (dom/button
              (dom/props {:class "btn btn-secondary btn-sm card-page__open-topic" :type "button"})
              (dom/text (leave-label :show-body))
              (dom/On "click" (fn [_] (session-card/back!)) nil))))))))

(e/defn CardPage
  "The Card Page of the card in `view` (card-page-fields/card-view, never nil:
   the route shows the Not Found Page instead).

   Cards in Hierarchy is the reader's setting, read here as on a topic page,
   so the panel lists cards only while it is on. With it off the panel shows
   its topics, with the card's topic current, and the page still shows. The
   palette's Toggle Cards in Hierarchy works here too."
  [user-id view navigate!]
  (e/client
    (let [{:keys [cards-in-hierarchy? toggle-cards-in-hierarchy!]} (ts/CardsInHierarchyState user-id)]
      (bus/publish-ctx! {:toggle-cards-in-hierarchy! toggle-cards-in-hierarchy!})
      ;; A topic page publishes the same key as it mounts, so this unmount
      ;; removes only its own value.
      (e/on-unmount #(bus/retract-ctx-value! :toggle-cards-in-hierarchy!
                       toggle-cards-in-hierarchy!))
      (binding [dctx/cards-in-hierarchy? cards-in-hierarchy?
                dctx/toggle-cards-in-hierarchy! toggle-cards-in-hierarchy!]
        (dom/div
          (dom/props {:class "document-columns card-page-columns"})
          (HierarchySidePanel user-id (:topic-id view) (:root-id view) navigate! nil (:id view) nil)
          (CardPageBody user-id view navigate! :open-topic))))))
