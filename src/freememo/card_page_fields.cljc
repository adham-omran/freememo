(ns freememo.card-page-fields
  "The fields of a card's Card Page (plans/supermemo-like-view-of-cards.md
   D11, D12): what the page reads about the card, and the Quill fields of a
   Basic and a Cloze card.

   A namespace of its own beside freememo.card-page, so the page's layout and
   its fields each stay under the JVM method-size limit as tickets 05 to 07
   add the other kinds and the saves (docs/electric-patterns.md, § State Maps
   for Split Namespaces).

   It shows the fields of a Basic card (Question, Answer) and a Cloze card
   (Cloze text, Back Extra) in the Edit Card modal's QuillField. Each edit
   saves itself through freememo.card-page-save (ticket 05), and a field the
   rules refuse shows its message beside it. An Overlapping card shows its
   question here, then freememo.card-page-overlapping's list of items and its
   settings (ticket 06). An Occlusion group shows its read-only image and
   masks with Edit masks, then its six text fields, which save through the
   group's own writer; a Score card shows its media and directions with Edit
   score card, and no field (freememo.card-page-groups, ticket 07).

   Undo (D32): Cmd-Z is Quill's own undo inside the field. The page writes no
   app-level undo entry. History is the way back to an older version."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.card-components :as cc]
   [freememo.card-page-groups :refer [OcclusionImage ScoreMedia]]
   [freememo.card-page-overlapping :refer [OverlappingList]]
   [freememo.card-page-save :as save]
   [freememo.card-row-label :as card-label]
   [freememo.card-target :as card-target]
   [freememo.context-menu-surface :as menu-surface]
   [freememo.hierarchy-side-panel :as hsp]
   [freememo.inline-error :refer [InlineError]]
   [freememo.quill-field :refer [QuillField]]
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.settings :as settings])))

(def page-kinds
  "The card kinds the Card Page shows (D11). Each one but Score has text
   fields; a Score card shows its media."
  #{"basic" "cloze" "overlapping" "occlusion" "score"})

(defn field-specs
  "The text fields of a card kind on its Card Page, in order (D11), as
   [{:field :label :placeholder :cloze?}], the same labels and placeholders as
   the Edit Card modal. :field names the view key the field shows. An
   Overlapping card's question is its one text field here; its list and
   settings are card-page-overlapping/OverlappingList. An Occlusion group
   has the six text fields of the occlusion modal. nil for a Score card,
   which has no text field, and for an unknown kind."
  [kind]
  (case kind
    "basic" [{:field :question :label "Question" :placeholder "Question..." :cloze? false}
             {:field :answer :label "Answer" :placeholder "Answer..." :cloze? false}]
    "cloze" [{:field :cloze :label "Cloze text"
              :placeholder "Cloze text with {{c1::deletion}}..." :cloze? true}
             {:field :answer :label "Back Extra" :placeholder "Optional back extra..."
              :cloze? false}]
    "overlapping" [{:field :ol-question :label "Question"
                    :placeholder "e.g. What are the steps of X?" :cloze? false}]
    ;; The occlusion modal's six fields, labels and placeholders
    ;; (occlusion-modal/OcclusionFieldsTab), in occlusion/io-field-keys order.
    "occlusion" [{:field :header :label "Header" :placeholder "Shown above the image..." :cloze? false}
                 {:field :footer :label "Footer" :placeholder "Shown below the image..." :cloze? false}
                 {:field :remarks :label "Remarks" :placeholder "Back-side remarks..." :cloze? false}
                 {:field :sources :label "Sources" :placeholder "Back-side sources..." :cloze? false}
                 {:field :extra1 :label "Extra 1" :placeholder "Back-side extra..." :cloze? false}
                 {:field :extra2 :label "Extra 2" :placeholder "Back-side extra..." :cloze? false}]
    nil))

(defn sync-text
  "The words for a card's sync state in the Card Page's bar, the Card Table's
   tooltip words (card-components/sync-state)."
  [sync-state]
  (case sync-state
    :unsynced "Not synced to Anki"
    :modified "Modified since last sync"
    "Synced to Anki"))

(defn- occlusion-part
  "What an Occlusion group's page shows besides its text: the image, the
   mode and the stored masks (`group` is db/get-occlusion-group's row)."
  [card group]
  {:group-id (:flashcards/occlusion_group_id card)
   :image-media-id (or (:occlusion_groups/image_media_id group)
                       (:occlusion_image_media_id card))
   :mode (or (:occlusion_groups/mode group) (:occlusion_mode card))
   :geometry (:occlusion_groups/geometry group)})

(defn- score-part
  "What a Score card's page shows: its clip, its segment, the crops of its
   notation rectangles in page order and its group's directions."
  [card group directions]
  {:group-id (:flashcards/score_group_id card)
   :clip-media-id (:score_groups/clip_media_id group)
   :start-ms (or (:score_groups/start_ms group) (:score_start_ms card))
   :end-ms (or (:score_groups/end_ms group) (:score_end_ms card))
   :crop-media-ids (into [] (comp (mapcat :rects) (keep :media-id))
                     (sort-by :page (:pages (:score_groups/geometry group))))
   :directions (vec (or (seq directions)
                        (some-> (:flashcards/score_direction card) vector)))})

(defn card-view
  "What the Card Page shows of a card, as plain data.
   Pre : `card` is a flashcard row (db/get-card-for-user), or nil. `group` is
         the card's occlusion or score group row (db/get-occlusion-group,
         db/get-score-group), and `directions` the score group's directions,
         when the kind has them.
   Post: nil for nil. Otherwise :id, :topic-id, :under-topic-id (the topic
         whose Hierarchy Panel row the card's row sits under,
         hierarchy-side-panel/row-topic-id over the row's :topic_kind,
         :topic_parent_id and :root_kind), :root-id, :kind, :kind-label,
         :sync-state (card-components/sync-state, the one unsynced predicate)
         and the text of the Basic and Cloze fields, never nil. An
         Overlapping card also has its question, items and settings, and an
         Occlusion group its six text fields (card-page-save/card-stored-fields)
         and :occlusion (image, mode, masks). A Score card has :score (clip,
         segment, crops, directions). :member-ids is every card the page's
         row stands for, the delete unit (card-rows): `member-ids` for a
         group, else the card alone. No other column crosses the wire."
  ([card] (card-view card nil nil nil))
  ([card group] (card-view card group nil nil))
  ([card group directions] (card-view card group directions nil))
  ([card group directions member-ids]
   (when card
     (let [kind (:flashcards/kind card)]
       (cond->
        {:id (:flashcards/id card)
         :member-ids (if (seq member-ids) (vec member-ids) [(:flashcards/id card)])
         :topic-id (:flashcards/topic_id card)
         ;; The topic the Viewer mounts under a card address (D2 of
         ;; plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md).
         :under-topic-id (hsp/row-topic-id
                           {:topic-id (:flashcards/topic_id card)
                            :topic-kind (:topic_kind card)
                            :topic-parent-id (:topic_parent_id card)
                            :root-id (:flashcards/root_topic_id card)
                            :root-kind (:root_kind card)})
         :root-id (:flashcards/root_topic_id card)
         :kind kind
         :kind-label (card-label/kind-label kind)
         :sync-state (cc/sync-state card)
         :question (:question (save/stored-fields card))
         :answer (:answer (save/stored-fields card))
         :cloze (:cloze (save/stored-fields card))}
         (#{"overlapping" "occlusion"} kind) (merge (save/card-stored-fields card))
         (= "occlusion" kind) (assoc :occlusion (occlusion-part card group))
         (= "score" kind) (assoc :score (score-part card group directions)))))))

(defn card-view*
  "Server read behind the Card Page route. `_rev` is the watched card and
   tree channels, so an edit, a delete or a staged document reads again.
   Post: card-view of the reader's own card, or nil for a missing id,
         another account's card and a card whose document is staged for
         delete (db/get-card-for-user)."
  [_rev user-id card-id]
  #?(:clj (when (int? card-id)
            (when-let [card (db/get-card-for-user user-id card-id)]
              (case (:flashcards/kind card)
                "occlusion" (let [gid (:flashcards/occlusion_group_id card)]
                              (card-view card (some-> gid db/get-occlusion-group) nil
                                (some-> gid db/get-occlusion-group-card-ids)))
                "score" (let [gid (:flashcards/score_group_id card)
                              members (when gid (db/get-score-cards gid))]
                          (card-view card (some-> gid db/get-score-group)
                            (mapv :flashcards/score_direction members)
                            (sort (map :flashcards/id members))))
                (card-view card))))
     :cljs nil))

(defn bar-subject
  "The subject of the Card Page bar's History, Copy and Delete: the card
   row's subject (card-target/card-subject), so the bar acts on what the
   Hierarchy Panel's row and the Card Table's row act on. `view` is a
   card-view."
  [view]
  (card-target/card-subject
    (assoc view :group-id (get-in view [:occlusion :group-id]))))

(defn shown-view
  "`view` with each field the page edits read as its field shows it now
   (card-page-save/field-value): a Pending Edit, else the save in flight,
   else the stored text. Copy copies this, so a word typed a moment ago is
   copied too. `entry` is the card's entry in card-page-save/!cards, or nil."
  [view entry]
  (if entry
    (merge view
      (into {} (map (fn [f] [f (save/field-value entry f)]))
        (save/fields-of (:kind view))))
    view))

(defn card-font-size*
  "The reader's card font size in px, as the Edit Card modal reads it."
  [user-id]
  #?(:clj (str (or (settings/get-card-font-size user-id) 14) "px")
     :cljs nil))

(e/defn CardTextField
  "One text field of the Card Page: its label, the Edit Card modal's
   QuillField and the message beside it.

   Each user edit is the card's Pending Edit and saves itself
   (card-page-save/note-edit!). `server-value` is the field's text from the
   card channel: a field with no Pending Edit reloads a new one (D27), which
   remounts its Quill through the load count in the field key. The page's own
   save does not reload it."
  [card-id kind spec server-value font-size]
  (e/client
    (let [{:keys [field label placeholder cloze?]} spec
          load (save/observe! card-id field server-value)
          ?error (get-in (e/watch save/!cards) [card-id :errors field])]
      (dom/div
        (dom/props {:class "card-page__field"})
        (dom/label
          (dom/props {:class "card-page__label"})
          (dom/text label))
        (dom/div
          (dom/props {:class "card-page__editor" :style {:font-size font-size}})
          (QuillField (:html load) (fn [html] (save/note-edit! card-id kind field html))
            placeholder [:card-page field card-id (:n load)] nil cloze? nil))
        (InlineError ?error)))))

(e/defn CardFields
  "The fields of the card in `view` (card-view), by kind (D11).

   One frame per card: its mount opens the card's entry in
   card-page-save/!cards, and its unmount (another row, Open topic, Back,
   another route) leaves it, so the Pending Edit is written and the visit ends.
   main/Main's CardEditSaver sends the save, so it outlives this page.

   Context menu: each field is a QuillField, which builds its own field target.
   The page lends the card's topic to it, as the Edit Card modal does, so a
   field's image rows can pin to that topic (docs/feature-obligations.md, A new
   surface owes the context menu a decision). The group views of
   freememo.card-page-groups state their own decision.

   `navigate!` is the Viewer's: a Score card's Edit score card opens its
   score document with it."
  [user-id view navigate!]
  (e/client
    (let [font-size (e/server (card-font-size* user-id))]
      (dom/div
        (dom/props {:class "card-page__fields"})
        (menu-surface/provide-facts! dom/node
          {:topic-id (:topic-id view) :root-topic-id (:root-id view)})
        ;; The read-only part of a group: an Occlusion image, a Score card's
        ;; media (ticket 07). An element of its own, mounted always.
        (dom/div
          (dom/props {:class "card-page__media"})
          (case (:kind view)
            "occlusion" (OcclusionImage view)
            "score" (ScoreMedia view navigate!)
            nil))
        ;; An element of its own, mounted always (docs/electric-patterns.md).
        (dom/div
          (dom/props {:class "card-page__field-list"})
          (e/for [card-id (e/diff-by identity [(:id view)])]
            (let [opened (e/snapshot (save/open-card! view))
                  kind (:kind view)]
              (e/on-unmount #(save/leave! opened))
              (e/for [spec (e/diff-by :field (field-specs kind))]
                ;; `opened`, not `card-id`: the field reads the entry that
                ;; open-card! made, so it waits for it.
                (CardTextField opened kind spec (get view (:field spec)) font-size))
              (when (= kind "overlapping")
                (OverlappingList opened view font-size)))))
        (when-not (contains? page-kinds (:kind view))
          (dom/p
            (dom/props {:class "card-page__later"})
            (dom/text "This page does not show the fields of " (:kind-label view)
              " cards. Edit this card from Library Cards.")))))))
