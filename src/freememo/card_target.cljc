(ns freememo.card-target
  "The context-menu target of one card row: the Card Table's row, the
   Hierarchy Panel's card row and the Card Page's bar build it here, so all
   three state the same facts (plans/supermemo-like-view-of-cards.md D9, D12,
   D24; ticket 08 of that spec). No new target kind: it is a `:card` target
   (freememo.command-targets).

   Pure: no requires, so a clj test reaches all of it.")

(def copyable-kinds
  "The kinds today's Copy Card modal copies (card-modals/CopyCardModal). An
   Occlusion group and a Score group copy themselves in their own editors
   (Duplicate), so their rows state no copy."
  #{"basic" "cloze" "overlapping"})

(defn history-scope
  "The card edit history a row opens: [:card id], or [:occlusion-group id]
   for an Occlusion group. nil for a Score card, which keeps no history."
  [kind card-id occlusion-group-id]
  (case kind
    "score" nil
    "occlusion" (when occlusion-group-id [:occlusion-group occlusion-group-id])
    [:card card-id]))

(defn card-subject
  "The subject of a card row's target.
   Pre : `row` has :id (the row's first card), :kind, :member-ids (every card
         the row stands for), :topic-id and, for an Occlusion group,
         :group-id. card-components/card-view and
         hierarchy-side-panel/card-row-view both have them.
   Post: {:member-ids :topic-id :history-scope :card-id :copyable?}, plain
         data. :member-ids is the delete unit (card-rows), :history-scope is
         nil for a Score card, :copyable? says whether Copy applies."
  [{:keys [id kind member-ids topic-id group-id]}]
  {:member-ids (vec member-ids)
   :topic-id topic-id
   :history-scope (history-scope kind id group-id)
   :card-id id
   :copyable? (contains? copyable-kinds kind)})

(defn card-target
  "The `:card` target of one row's `subject`, opened from `origin` (a nav
   origin such as :viewer). `edit-card!` is the surface's Edit card: the
   Card Table opens its modal, the Hierarchy Panel opens the Card Page."
  [subject origin edit-card!]
  {:kind :card :subjects [subject] :surface {:origin origin :edit-card! edit-card!}})
