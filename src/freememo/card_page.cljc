(ns freememo.card-page
  "The Card Page (plans/supermemo-like-view-of-cards.md D3, D12, D28): one
   card at /viewer/card/<id>, a Viewer sub-route.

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
   [freememo.navigation :as nav]
   [freememo.optimistic :as opt]
   [freememo.target-modals :as target-modals]
   [freememo.topic-state :as ts]))

(defn copy-card!
  "Copy: open the Copy Card modal on the text the card's fields show now,
   Pending Edits included. Returns nil."
  [view]
  (card-copy/open! (card-copy/copy-request
                     (fields/shown-view view (get @save/!cards (:id view)))))
  nil)

(defn delete-card!
  "Delete: drop the card's Pending Edit unsaved, queue the Card Table's
   delete of every card the row stands for, then open the card's topic
   (D30). Returns nil."
  [subject navigate!]
  (save/discard! (:card-id subject))
  (opt/enqueue-delete-card! (:member-ids subject))
  (when navigate! (navigate! :viewer (nav/nav-topic (:topic-id subject) nil)))
  nil)

(e/defn CardPageBar
  "The bar above the fields: the kind badge, the sync state, History, Copy,
   Delete and Open topic. Open topic opens the card's topic. The browser's
   Back returns there too, because the click on the card row pushed this
   page."
  [view navigate!]
  (e/client
    (let [[_ badge-class] (card-badge (:kind view))
          topic-id (:topic-id view)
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
          (dom/On "click" (fn [_] (delete-card! subject navigate!)) nil))
        (dom/button
          (dom/props {:class "btn btn-secondary btn-sm card-page__open-topic" :type "button"})
          (dom/text "Open topic")
          (dom/On "click"
            (fn [_] (when navigate! (navigate! :viewer (nav/nav-topic topic-id nil))))
            nil))))))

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
          (HierarchySidePanel user-id (:topic-id view) (:root-id view) navigate! nil (:id view))
          (dom/div
            (dom/props {:class "card-page"})
            (CardPageBar view navigate!)
            (CardFields user-id view navigate!)))))))
