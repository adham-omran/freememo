(ns freememo.card-page-overlapping
  "The list and the settings of an Overlapping card's Card Page
   (plans/supermemo-like-view-of-cards.md D11, D25; ticket 06 of that spec).

   freememo.card-page-fields shows the card's question as a text field like
   any other, then mounts `OverlappingList`. It shows each list item as its
   own field, the Edit Card modal's QuillField, with Remove beside it and Add
   item under the list, then the two settings of the modal's
   OverlappingPane: context lines before, and the reveal-all card.

   A namespace of its own, so card-page-fields stays under the JVM method-size
   limit (docs/electric-patterns.md, § State Maps for Split Namespaces).

   Saving goes through freememo.card-page-save, the machinery of the Basic
   and Cloze fields: every edit of an item, Remove and a setting is the
   card's Pending Edit and saves itself through
   cards/update-overlapping-card. A list with no item left sends nothing, and
   its message (Add at least one list item) shows beside the list. Add item
   stops at overlapping/max-items. When the card changes elsewhere, the list
   reloads if it has no Pending Edit (D27); the settings show what the server
   stored, unless the reader changed them.

   Context menu: each item is a QuillField, which builds its own field
   target; card-page-fields/CardFields lends the card's topic to them. The
   buttons and settings name their own action and build none.

   Undo (D32): Cmd-Z is Quill's own undo inside a field. No app-level undo
   entry."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.card-modals :as card-modals]
   [freememo.card-page-save :as save]
   [freememo.inline-error :refer [InlineError]]
   [freememo.quill-field :refer [QuillField]]))

(e/defn ItemField
  "List item `idx` of card `card-id`: its QuillField, seeded with `slot`,
   and Remove. `n` is the list's load count, in the field key, so a Remove
   or a reload remounts every item field from the list left."
  [card-id idx slot n font-size]
  (e/client
    (dom/div
      (dom/props {:class "card-page__item"})
      (dom/div
        (dom/props {:class "card-page__editor card-page__item-editor"
                    :style {:font-size font-size}})
        (QuillField slot (fn [html] (save/note-item! card-id idx html))
          "List item..." [:card-page :ol-item card-id idx n] nil nil nil))
      (dom/button
        (dom/props {:class "btn btn-secondary btn-sm card-page__remove-item" :type "button"
                    :aria-label (str "Remove list item " (inc idx))})
        (dom/text "Remove")
        (dom/On "click" (fn [_] (save/remove-item! card-id idx)) nil)))))

(e/defn OverlappingSettings
  "The two settings, as the Edit Card modal's OverlappingPane shows them.
   Each change saves itself. `view` is card-page-fields/card-view."
  [card-id view]
  (e/client
    (let [entry (get (e/watch save/!cards) card-id)
          ;; observe! first (a change made elsewhere is the new basis), then
          ;; read what the field shows. `case` sequences the two.
          before (case (save/observe! card-id :ol-before (:ol-before view))
                   (save/field-value entry :ol-before))
          reveal (case (save/observe! card-id :ol-reveal (:ol-reveal view))
                   (save/field-value entry :ol-reveal))]
      (dom/div
        (dom/props {:class "card-page__settings"})
        (dom/label
          (dom/props {:class "card-page__setting"})
          (dom/text "Context lines before:")
          (dom/input
            (dom/props {:class "input card-page__before" :type "number" :min "0" :max "5"
                        :value (str before)})
            (dom/On "input"
              (fn [ev]
                (save/note-edit! card-id "overlapping" :ol-before
                  (card-modals/ol-before-int (-> ev .-target .-value))))
              nil)))
        (dom/label
          (dom/props {:class "card-page__setting"})
          (dom/input
            (dom/props {:type "checkbox" :checked (boolean reveal)})
            (dom/On "change"
              (fn [ev]
                (save/note-edit! card-id "overlapping" :ol-reveal
                  (boolean (-> ev .-target .-checked))))
              nil))
          (dom/text "Reveal-all card"))))))

(e/defn OverlappingList
  "The list items and settings of Overlapping card `card-id`, whose entry
   card-page-fields/CardFields opened. `view` is card-page-fields/card-view."
  [card-id view font-size]
  (e/client
    (let [load (save/observe! card-id :ol-items (:ol-items view))
          entry (get (e/watch save/!cards) card-id)
          slots (save/item-slots entry)
          ?error (get-in entry [:errors :ol-items])]
      (dom/div
        (dom/props {:class "card-page__field card-page__ol-list"})
        (dom/label
          (dom/props {:class "card-page__label"})
          (dom/text "List items"))
        ;; An element of its own, mounted always (docs/electric-patterns.md).
        (dom/div
          (dom/props {:class "card-page__items"})
          (e/for [idx (e/diff-by identity (range (count slots)))]
            (ItemField card-id idx (get slots idx) (:n load) font-size)))
        (InlineError ?error)
        (dom/button
          (dom/props {:class "btn btn-secondary btn-sm card-page__add-item" :type "button"
                      :disabled (not (save/can-add-item? entry))})
          (dom/text "Add item")
          (dom/On "click" (fn [_] (save/add-item! card-id)) nil))
        (OverlappingSettings card-id view)))))
