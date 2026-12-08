(ns freememo.card-page
  "The Card Page (plans/supermemo-like-view-of-cards.md D3, D12, D28): one
   card at /viewer/card/<id>, a Viewer sub-route.

   The Hierarchy Panel stays on the left, rooted at the card's Source
   Document, with the path down to the card's topic open and the card's row
   current. The card's fields take the place of the topic body
   (freememo.card-page-fields). A small bar above them shows the card's kind,
   its sync state and Open topic. History, Copy and Delete join the bar in
   ticket 08.

   Title: the route (main/ViewerContent) owns the tab title through the
   `[:card id]` subject of freememo.page-title. This page writes none.
   Context menu: the bar acts on the card, but its one button names its own
   action, so the bar builds no target. The fields' decision is in
   card-page-fields/CardFields (docs/feature-obligations.md)."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.card-page-fields :refer [CardFields] :as fields]
   [freememo.command-bus :as bus]
   [freememo.doc-context :as dctx]
   [freememo.hierarchy-side-panel :refer [HierarchySidePanel card-badge]]
   [freememo.navigation :as nav]
   [freememo.topic-state :as ts]))

(e/defn CardPageBar
  "The bar above the fields: the kind badge, the sync state and Open topic.
   Open topic opens the card's topic. The browser's Back returns there too,
   because the click on the card row pushed this page."
  [view navigate!]
  (e/client
    (let [[_ badge-class] (card-badge (:kind view))
          topic-id (:topic-id view)
          sync-state (:sync-state view)]
      (dom/div
        (dom/props {:class "card-page__bar"})
        (dom/span
          (dom/props {:class (str "type-badge " badge-class)})
          (dom/text (:kind-label view)))
        (dom/span
          (dom/props {:class (str "card-page__sync card-page__sync--" (name sync-state))})
          (dom/text (fields/sync-text sync-state)))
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
