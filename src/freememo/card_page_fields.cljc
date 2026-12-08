(ns freememo.card-page-fields
  "The fields of a card's Card Page (plans/supermemo-like-view-of-cards.md
   D11, D12): what the page reads about the card, and the Quill fields of a
   Basic and a Cloze card.

   A namespace of its own beside freememo.card-page, so the page's layout and
   its fields each stay under the JVM method-size limit as tickets 05 to 07
   add the other kinds and the saves (docs/electric-patterns.md, § State Maps
   for Split Namespaces).

   This ticket (04) shows the fields of a Basic card (Question, Answer) and a
   Cloze card (Cloze text, Back Extra) in the Edit Card modal's QuillField.
   They are editable, but nothing saves yet (ticket 05). The other kinds show
   a line that says their fields come later (tickets 06, 07).

   Undo (D32): Cmd-Z is Quill's own undo inside the field. The page writes no
   app-level undo entry. History is the way back to an older version."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.card-components :as cc]
   [freememo.card-row-label :as card-label]
   [freememo.context-menu-surface :as menu-surface]
   [freememo.quill-field :refer [QuillField]]
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.settings :as settings])))

(def text-field-kinds
  "The card kinds whose fields the Card Page shows in this ticket."
  #{"basic" "cloze"})

(defn field-specs
  "The text fields of a card kind on its Card Page, in order (D11), as
   [{:field :label :placeholder :cloze?}], the same labels and placeholders as
   the Edit Card modal. :field names the view key the field shows. nil for a
   kind whose fields come in a later ticket."
  [kind]
  (case kind
    "basic" [{:field :question :label "Question" :placeholder "Question..." :cloze? false}
             {:field :answer :label "Answer" :placeholder "Answer..." :cloze? false}]
    "cloze" [{:field :cloze :label "Cloze text"
              :placeholder "Cloze text with {{c1::deletion}}..." :cloze? true}
             {:field :answer :label "Back Extra" :placeholder "Optional back extra..."
              :cloze? false}]
    nil))

(defn sync-text
  "The words for a card's sync state in the Card Page's bar, the Card Table's
   tooltip words (card-components/sync-state)."
  [sync-state]
  (case sync-state
    :unsynced "Not synced to Anki"
    :modified "Modified since last sync"
    "Synced to Anki"))

(defn card-view
  "What the Card Page shows of a card, as plain data.
   Pre : `card` is a flashcard row (db/get-card-for-user), or nil.
   Post: nil for nil. Otherwise :id, :topic-id, :root-id, :kind, :kind-label,
         :sync-state (card-components/sync-state, the one unsynced predicate)
         and the text of the Basic and Cloze fields, never nil. No other column
         crosses the wire."
  [card]
  (when card
    {:id (:flashcards/id card)
     :topic-id (:flashcards/topic_id card)
     :root-id (:flashcards/root_topic_id card)
     :kind (:flashcards/kind card)
     :kind-label (card-label/kind-label (:flashcards/kind card))
     :sync-state (cc/sync-state card)
     :question (or (:flashcards/question card) "")
     :answer (or (:flashcards/answer card) "")
     :cloze (or (:flashcards/cloze card) "")}))

(defn card-view*
  "Server read behind the Card Page route. `_rev` is the watched card and
   tree channels, so an edit, a delete or a staged document reads again.
   Post: card-view of the reader's own card, or nil for a missing id,
         another account's card and a card whose document is staged for
         delete (db/get-card-for-user)."
  [_rev user-id card-id]
  #?(:clj (when (int? card-id) (card-view (db/get-card-for-user user-id card-id)))
     :cljs nil))

(defn card-font-size*
  "The reader's card font size in px, as the Edit Card modal reads it."
  [user-id]
  #?(:clj (str (or (settings/get-card-font-size user-id) 14) "px")
     :cljs nil))

(e/defn CardTextField
  "One text field of the Card Page: its label and the Edit Card modal's
   QuillField, keyed by the card and the field, so moving to another card
   mounts the new card's text."
  [card-id spec value font-size]
  (e/client
    (let [{:keys [field label placeholder cloze?]} spec
          !text (atom value)]
      (dom/div
        (dom/props {:class "card-page__field"})
        (dom/label
          (dom/props {:class "card-page__label"})
          (dom/text label))
        (dom/div
          (dom/props {:class "card-page__editor" :style {:font-size font-size}})
          ;; Nothing saves yet (ticket 05): the edit stays in the field.
          (QuillField value (fn [html] (reset! !text html))
            placeholder [:card-page field card-id] nil cloze? nil))))))

(e/defn CardFields
  "The fields of the card in `view` (card-view), by kind (D11).
   Context menu: each field is a QuillField, which builds its own field target.
   The page lends the card's topic to it, as the Edit Card modal does, so a
   field's image rows can pin to that topic (docs/feature-obligations.md, A new
   surface owes the context menu a decision)."
  [user-id view]
  (e/client
    (let [specs (field-specs (:kind view))
          card-id (:id view)
          font-size (e/server (card-font-size* user-id))]
      (dom/div
        (dom/props {:class "card-page__fields"})
        (menu-surface/provide-facts! dom/node
          {:topic-id (:topic-id view) :root-topic-id (:root-id view)})
        ;; An element of its own, mounted always (docs/electric-patterns.md).
        (dom/div
          (dom/props {:class "card-page__field-list"})
          (e/for [spec (e/diff-by :field specs)]
            (CardTextField card-id spec (get view (:field spec)) font-size)))
        (when-not (seq specs)
          (dom/p
            (dom/props {:class "card-page__later"})
            (dom/text "This page does not show the fields of " (:kind-label view)
              " cards yet. Edit this card from Library Cards.")))))))
