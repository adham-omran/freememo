(ns freememo.card-page-save
  "Card Page edits save themselves (plans/supermemo-like-view-of-cards.md D4,
   D5, D25, D26, D27; tickets 05, 06 and 07 of that spec). The Basic and Cloze
   fields of freememo.card-page-fields and the Overlapping fields of
   freememo.card-page-overlapping call `note-edit!` (or `note-item!`), and
   `CardEditSaver` writes.

   Fields by kind (`fields-of`). Basic and Cloze: :question :answer :cloze.
   Overlapping: :ol-question, :ol-items (the stored item vector), :ol-before
   and :ol-reveal. The Overlapping list shows each item as its own field; the
   entry's `:items` holds what each item field shows (Quill HTML, blanks too),
   and the Pending Edit of :ol-items is that list read as items
   (`slots->items`). An empty list is not sent, and its message shows beside
   the list. Occlusion (ticket 07): the group's six text fields, :header
   :footer :remarks :sources :extra1 :extra2; a save sends all six and never
   the masks, and occlusion/update-group-fields! writes them to every card of
   the group. Score: no field, so its page saves nothing. `write-fields` turns
   the fields into what the card's kind writes with.

   One entry per card in `!cards`, a client atom, holds the card's state on
   this page load:

     :basis   {field html}  the stored text the page last read or wrote
     :seen    {field html}  the last server value each field observed
     :display {field html}  the text each field's Quill was last seeded with
     :loads   {field n}     how often the field reloaded from the server
     :edited  {field html}  the Pending Edit: text no save has acknowledged
     :errors  {field msg}   the message shown beside a field
     :edit    map or nil    the save to send: {:card-id :kind :client-id
                            :edit-seq :edit-id :field :fields :end-visit?}
     :mounted? bool         whether the card's page is open
     :items   [html]        Overlapping only: what each item field shows

   Saving. Each edit becomes the card's Pending Edit and its save. A field the
   rules refuse (`save-decision`, card-modals/field-validation-error) is not
   sent: it keeps its message, and the save carries the stored text for it, so
   the database keeps the last good text. `CardEditSaver` is mounted by
   main/Main above every route, so leaving the card (another row, Open topic,
   Back, another route) does not cancel the save of its Pending Edit, and the
   leave itself (`leave!`) asks that save to end the visit after it writes.

   Order and versions. `save-card-page-edit!*` writes through
   card-visit/ordered-card-write! with the page load's client id
   (rich-text-editor/client-id), the card and the `:edit-seq`, so an older
   save never lands after a newer one, and the first save of a visit writes the
   card's one version (ADR-0011, ADR-0012). The write is
   card-modals/save-card-edit!*, the Edit Card modal's own path, so
   sanitising, image rehosting and the Anki digest stay in one place. Nothing
   is pushed to Anki (D26): the restamped digest reads unsynced.

   Concurrent change (D27). When the card channel brings a new value for a
   field that has no Pending Edit, the field reloads it (`observe`). A field
   with one keeps it, and the last write wins. The page's own save sets
   `:basis` to what the server stored, so its echo never reloads the field.

   Activity monitor: a save is not published in freememo.user-state. It is
   the topic Auto-save's sub-second write, which is not published either, and
   its failure has a place beside its field (docs/feature-obligations.md).

   Undo (D32): Quill's own undo inside the field. No app-level undo entry."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.card-modals :as card-modals]
   [freememo.logging :as log]
   [freememo.overlapping :as overlap]
   [freememo.rich-text-editor :as editor]
   #?(:clj [freememo.card-visit :as card-visit])
   #?(:clj [freememo.commands :as commands])
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.occlusion :as occlusion])))

(def text-fields
  "The card columns a Basic or Cloze Card Page edits."
  [:question :answer :cloze])

(def ol-fields
  "The fields an Overlapping Card Page edits: the question, the item vector
   and the two settings (items before, reveal all)."
  [:ol-question :ol-items :ol-before :ol-reveal])

(def occlusion-fields
  "The fields an Occlusion group's Card Page edits: its six io_fields text
   fields, in the order of occlusion/io-field-keys (the Anki model's and the
   occlusion modal's). Its masks are never one of them."
  [:header :footer :remarks :sources :extra1 :extra2])

(defn fields-of
  "The fields a `kind` card's Card Page edits, in order. A Score card has
   none: its page saves nothing itself."
  [kind]
  (case kind
    "overlapping" ol-fields
    "occlusion" occlusion-fields
    "score" []
    text-fields))

(defn stored-fields
  "The Basic and Cloze text of a flashcard row, each \"\" when empty."
  [card]
  {:question (or (:flashcards/question card) "")
   :answer (or (:flashcards/answer card) "")
   :cloze (or (:flashcards/cloze card) "")})

(defn card-stored-fields
  "The stored value of each field a card's Card Page edits (`fields-of`).
   Overlapping: the question (\"\" when none), the item vector and the
   settings, with overlapping/default-settings under them. Occlusion: the six
   io_fields of the card's row, each \"\" when missing (the group's rows
   share them; occlusion/update-group-fields! writes every row). Score: none.
   Other kinds: stored-fields."
  [card]
  (case (:flashcards/kind card)
    "overlapping"
    (let [{:keys [question items settings]} (:flashcards/overlapping card)
          settings (merge overlap/default-settings settings)]
      {:ol-question (or question "")
       :ol-items (vec items)
       :ol-before (:before settings)
       :ol-reveal (boolean (:reveal-all? settings))})
    "occlusion"
    (let [io (:flashcards/io_fields card)]
      (into {} (map (fn [k] [k (or (get io k) "")])) occlusion-fields))
    "score" {}
    (stored-fields card)))

(defn write-fields
  "The fields of a save as card-modals/save-card-edit!* takes them for a
   `kind` card. Overlapping: an :ol map with the settings, :after 0 as the
   Edit Card modal writes. Occlusion: the six text fields as :io-fields,
   which occlusion/update-group-fields! writes; never the group's geometry.
   Other kinds: `fields` as they are."
  [kind fields]
  (case kind
    "overlapping"
    {:ol {:question (:ol-question fields)
          :items (vec (:ol-items fields))
          :settings {:before (:ol-before fields) :after 0
                     :reveal-all? (boolean (:ol-reveal fields))}}}
    "occlusion" {:io-fields (select-keys fields occlusion-fields)}
    fields))

;; ---------------------------------------------------------------------------
;; The Overlapping list: one field per item
;; ---------------------------------------------------------------------------

(defn item->slot
  "The Quill HTML an item field mounts with for a stored item."
  [item]
  (str "<p>" item "</p>"))

(defn slots->items
  "The stored item vector that the item fields' HTML reads as: each block
   line of each field, blank lines dropped (card-modals/passage-items, which
   reads Quill's form as the Edit Card modal's list does). So a line break in
   an item field makes two items, and an empty field makes none."
  [slots]
  (into [] (mapcat card-modals/passage-items) slots))

;; ---------------------------------------------------------------------------
;; The field-save decision
;; ---------------------------------------------------------------------------

(defn save-decision
  "Which edited fields of a `kind` card are sent, and which show a message.

   Pre : `stored` is the card's stored text (stored-fields), `edited` the
         fields the reader changed, {field html}.
   Post: {:errors {field msg} :send fields-or-nil}. :errors holds each edited
         field that card-modals/field-validation-error refuses. :send is nil
         when no edited field may be sent, else `stored` with each sendable
         edited field over it, the map card-modals/save-card-edit!* takes.
         A blank Back Extra is sent."
  [kind stored edited]
  (let [errors (into {}
                 (keep (fn [[field html]]
                         (when-let [msg (card-modals/field-validation-error kind field html)]
                           [field msg])))
                 edited)
        sendable (apply dissoc edited (keys errors))]
    {:errors errors
     :send (when (seq sendable)
             (merge (select-keys stored (fields-of kind)) sendable))}))

;; ---------------------------------------------------------------------------
;; One card's entry: pure steps, so a JVM test drives them
;; ---------------------------------------------------------------------------

(defn open-card
  "The entry of a card whose page mounts with `view` (card-page-fields/card-view).
   A save still in flight is kept, and its text seeds the fields."
  [entry view]
  (let [fields (fields-of (:kind view))
        stored (select-keys view fields)
        shown (merge stored (select-keys (get-in entry [:edit :fields]) fields))]
    (cond-> (-> entry
                (select-keys [:edit])
                (assoc :card-id (:id view) :mounted? true :basis stored :seen stored
                       :display shown :loads {} :edited {} :errors {}))
      (= "overlapping" (:kind view)) (assoc :items (mapv item->slot (:ol-items shown))))))

(defn pending?
  "Does `field` hold a Pending Edit?"
  [entry field]
  (contains? (:edited entry) field))

(defn field-value
  "The value `field` shows now: its Pending Edit, else the save in flight,
   else what the server stored. The Overlapping settings read it."
  [entry field]
  (let [sent (get-in entry [:edit :fields])]
    (cond
      (pending? entry field) (get-in entry [:edited field])
      (contains? sent field) (get sent field)
      :else (get-in entry [:basis field]))))

(defn note-edit
  "The entry after the reader typed `html` into `field`.

   Post: the field is pending. Its message is set or cleared by
         save-decision. When something may be sent, `:edit` is a new save of
         every sendable field, with this edit's seq and id; otherwise the save
         in flight, if any, stays. A pending end of the visit is kept."
  [entry {:keys [card-id kind field html client-id edit-seq edit-id]}]
  (let [edited (assoc (:edited entry) field html)
        {:keys [errors send]} (save-decision kind (:basis entry) edited)
        end? (get-in entry [:edit :end-visit?])]
    (cond-> (assoc entry :edited edited :errors errors)
      send (assoc :edit (cond-> {:card-id card-id :kind kind :client-id client-id
                                 :edit-seq edit-seq :edit-id edit-id :field field
                                 :fields send}
                          end? (assoc :end-visit? true))))))

(defn leave
  "The entry after the reader left the card on page load `client-id`.

   Post: the Pending Edit's save, if any, also ends the visit. With no save
         to send, a save with no fields ends it. Fields the rules refused are
         dropped: the database keeps their last good text. nil for a card
         whose page edits no field (a Score card): it has no visit to end and
         no entry to keep."
  [entry client-id]
  (when (or (:edit entry) (seq (:basis entry)))
    (-> entry
        (assoc :mounted? false :edited {} :errors {})
        (update :edit (fn [edit]
                        (assoc (or edit {:card-id (:card-id entry) :client-id client-id
                                         :edit-id (str (random-uuid))})
                          :end-visit? true))))))

(defn ack
  "The entry after the answer `result` of a save (save-card-page-edit!*).

   Post: success: `:basis` is what the server stored. When the answer is for
         the save in `:edit`, each field whose text is still the sent text is
         no longer pending, and `:edit` goes. Failure of that save: the error
         shows beside the field the save came from and `:edit` goes, so it is
         not tried again until the next edit. An answer for an older save
         changes no Pending Edit. nil when the card's page is closed and
         nothing is left to save."
  [entry {:keys [edit-id success error stored]}]
  (let [edit (:edit entry)
        current? (= edit-id (:edit-id edit))
        sent (:fields edit)
        entry (cond-> entry
                (and success stored) (assoc :basis stored))
        entry (cond
                (not current?) entry
                success (-> entry
                            (update :edited
                              (fn [edited]
                                (into {} (remove (fn [[f html]] (= html (get sent f)))) edited)))
                            (dissoc :edit))
                :else (-> entry
                          (assoc-in [:errors (:field edit)] error)
                          (dissoc :edit)))]
    (when (or (:mounted? entry) (:edit entry))
      entry)))

(defn observe
  "The entry after `field` read `server-value` from the card channel (D27).

   Post: a value the field already saw changes nothing. A new value that
         differs from `:basis` reloads a field with no Pending Edit: it is the
         field's new basis and display, and its load count goes up, which
         remounts its Quill. A value equal to `:basis` (the page's own save)
         and a field with a Pending Edit do not reload."
  [entry field server-value]
  (cond
    (= server-value (get-in entry [:seen field])) entry
    (or (pending? entry field) (= server-value (get-in entry [:basis field])))
    (assoc-in entry [:seen field] server-value)
    :else (cond-> (-> entry
                      (assoc-in [:seen field] server-value)
                      (assoc-in [:basis field] server-value)
                      (assoc-in [:display field] server-value)
                      (update-in [:loads field] (fnil inc 0)))
            (= field :ol-items) (assoc :items (mapv item->slot server-value)))))

(defn field-load
  "What the field's Quill mounts with: {:n load count :html seed}."
  [entry field]
  {:n (get-in entry [:loads field] 0)
   :html (get-in entry [:display field] "")})

(defn item-slots
  "What each item field of an Overlapping card shows, in order."
  [entry]
  (vec (:items entry)))

(defn can-add-item?
  "May the list get another item field? Not past overlapping/max-items."
  [entry]
  (< (count (item-slots entry)) overlap/max-items))

(defn add-item
  "The entry with an empty item field at the end of the list. It sends
   nothing until it is typed in. A full list is returned unchanged."
  [entry]
  (cond-> entry
    (can-add-item? entry) (assoc :items (conj (item-slots entry) ""))))

(defn note-item
  "The entry after the reader typed `html` into item field `idx`: the
   list's Pending Edit, as note-edit of :ol-items. `args` as note-edit's,
   less :field and :html."
  [entry idx html args]
  (let [slots (assoc (item-slots entry) idx html)]
    (-> entry
        (assoc :items slots)
        (note-edit (assoc args :field :ol-items :html (slots->items slots))))))

(defn remove-item
  "The entry after the reader removed item field `idx`. The item fields
   remount from the list left, and the list is the Pending Edit."
  [entry idx args]
  (let [slots (item-slots entry)
        slots (into (subvec slots 0 idx) (subvec slots (inc idx)))]
    (-> entry
        (assoc :items slots)
        (update-in [:loads :ol-items] (fnil inc 0))
        (note-edit (assoc args :field :ol-items :html (slots->items slots))))))

(defn discard
  "`cards` (the value of `!cards`) with card `card-id`'s entry gone: its
   Pending Edit and any save not yet sent. Delete calls it first, because a
   card that is going gets no save (D30). The page's unmount then finds no
   entry, so `leave!` writes nothing."
  [cards card-id]
  (dissoc cards card-id))

(defn pending-edits
  "The saves to send, one per card, from `!cards`'s value."
  [cards]
  (into [] (keep (comp :edit val)) cards))

;; ---------------------------------------------------------------------------
;; Client state
;; ---------------------------------------------------------------------------

;; card-id -> entry (see the namespace doc). One map per page load, so a
;; save of a card the reader left is still sent by CardEditSaver.
(defonce !cards (atom {}))

;; A closed card leaves !cards on either outcome. Only a confirmed write
;; lets the browser remove its copy of that edit.
(defonce !saved-edit (atom nil))

;; The order of Card Page edits in this page load. The save-order key holds
;; the card, so it never meets a topic save's seq (ADR-0012).
(defonce !edit-seq (atom 0))

(defn open-card!
  "The card's page mounted with `view`. Returns `view`'s card id."
  [view]
  (let [card-id (:id view)]
    (swap! !cards update card-id open-card view)
    card-id))

(defn- edit-args
  "The page load's facts of a new edit of card `card-id`."
  [card-id kind]
  {:card-id card-id :kind kind :client-id editor/client-id
   :edit-seq (swap! !edit-seq inc) :edit-id (str (random-uuid))})

(defn note-edit!
  "The reader typed `html` into `field` of card `card-id`. `html` is the
   value of a setting field (:ol-before, :ol-reveal)."
  [card-id kind field html]
  (swap! !cards update card-id note-edit
    (assoc (edit-args card-id kind) :field field :html html))
  nil)

(defn note-item!
  "The reader typed `html` into item field `idx` of Overlapping card `card-id`."
  [card-id idx html]
  (swap! !cards update card-id note-item idx html (edit-args card-id "overlapping"))
  nil)

(defn add-item!
  "The reader asked for another item field on Overlapping card `card-id`."
  [card-id]
  (swap! !cards update card-id add-item)
  nil)

(defn remove-item!
  "The reader removed item field `idx` of Overlapping card `card-id`."
  [card-id idx]
  (swap! !cards update card-id remove-item idx (edit-args card-id "overlapping"))
  nil)

(defn leave-card
  "`cards` (card-id -> entry) after the reader left card `card-id`'s page on
   page load `client-id` (`leave`). A card with no entry is left as it is.
   Leaving twice keeps the one save: the second leave keeps the first one's
   save, so the leave of a session's Next and the page's unmount send one."
  [cards card-id client-id]
  (if (contains? cards card-id)
    (if-let [entry (leave (get cards card-id) client-id)]
      (assoc cards card-id entry)
      (dissoc cards card-id))
    cards))

(defn leave!
  "The reader left card `card-id`'s page."
  [card-id]
  (swap! !cards leave-card card-id editor/client-id)
  nil)

(defn discard!
  "Drop card `card-id`'s Pending Edit unsaved (`discard`)."
  [card-id]
  (swap! !cards discard card-id)
  nil)

(defn ack!
  "Apply the answer of a save. Returns :acked."
  [result]
  (let [card-id (:card-id result)]
    (when (:success result)
      (reset! !saved-edit [card-id (:edit-id result)]))
    (swap! !cards (fn [cards]
                    (if-let [entry (ack (get cards card-id) result)]
                      (assoc cards card-id entry)
                      (dissoc cards card-id)))))
  :acked)

(defn observe!
  "Field `field` of card `card-id` read `server-value`. Returns field-load."
  [card-id field server-value]
  (-> (swap! !cards (fn [cards]
                      (cond-> cards
                        (contains? cards card-id) (update card-id observe field server-value))))
      (get card-id)
      (field-load field)))

;; ---------------------------------------------------------------------------
;; Server
;; ---------------------------------------------------------------------------

#?(:clj
   (defn- write-card-page-fields!
     "Write a Card Page save's `fields` of `card` in the card's own kind.
      Occlusion: occlusion/update-group-fields!, the occlusion modal's group
      write with the stored masks kept, so the six text fields reach every
      card of the group and the group's version scope. Other kinds:
      card-modals/save-card-edit!*, the Edit Card modal's path."
     [user-id card fields write-version?]
     (let [kind (:flashcards/kind card)]
       (if (= kind "occlusion")
         (occlusion/update-group-fields! user-id
           (assoc (write-fields kind fields)
             :group-id (:flashcards/occlusion_group_id card)
             :write-version? write-version?))
         (card-modals/save-card-edit!* user-id (:flashcards/id card) kind
           (write-fields kind fields)
           {:write-version? write-version?})))))

(defn save-card-page-edit!*
  "Write one Card Page save of `user-id`'s card.

   Pre : `edit` is an `:edit` of an entry. Its `:fields`, when present, came
         from save-decision.
   Post: {:success bool :error :superseded :card-id :edit-id :bump? :stored}.
         The fields go through card-modals/save-card-edit!* in the card's own
         kind, under card-visit/ordered-card-write!, so an older seq is dropped
         and only a visit's first save writes a version. `:stored` is the
         card's stored text after the save. `:bump?` is true when a write
         happened, so the caller bumps the edit-card command. With
         `:end-visit?` the visit ends after the write. Another account's card,
         a missing one and a staged one are refused and write nothing.

   Body-level reader conditional: named inside (e/server (e/Offload #(…)))."
  [user-id {:keys [card-id client-id edit-seq edit-id fields end-visit?]}]
  #?(:clj
     (let [card (db/get-card-for-user user-id card-id)
           result (cond
                    (nil? card) {:success false :error "This card is not available."}
                    (nil? fields) {:success true}
                    :else (card-visit/ordered-card-write!
                            {:client-id client-id :card-id card-id :edit-seq edit-seq}
                            (fn [write-version?]
                              (write-card-page-fields! user-id card fields write-version?))))]
       (when (and card end-visit?)
         (card-visit/end-visit! client-id card-id))
       (assoc result
         :card-id card-id :edit-id edit-id
         :bump? (boolean (and fields (:success result) (not (:superseded result))))
         :stored (when (:success result)
                   (some-> (db/get-card-for-user user-id card-id) card-stored-fields))))
     :cljs nil))

(defn bump-edit-card!*
  "Bump the edit-card command's channels after a Card Page write."
  [user-id]
  #?(:clj (commands/bump! user-id :edit-card)
     :cljs nil))

;; ---------------------------------------------------------------------------
;; The saver
;; ---------------------------------------------------------------------------

(e/defn CardSave
  "Send one card's save, then bump the edit-card command, then apply the
   answer. The thunk reads the save `edit` as its subject: the write changes
   the card channel, never `edit`. The answer names its own save, so an
   answer the latch still holds from an older save acks that one."
  [user-id edit]
  (e/client
    (let [result (peek (e/as-vec
                         (e/server
                           (e/Offload #(save-card-page-edit!* user-id edit)))))]
      (when result
        (when-not (:success result)
          (log/log-warn (str "CardSave failed card-id=" (:card-id result)
                          " err=" (:error result))))
        (case (if (:bump? result) (e/server (bump-edit-card!* user-id)) :none)
          (ack! result))))))

(e/defn CardEditSaver
  "Sends the save of every card with one (`!cards`). main/Main mounts it
   above the routes, so a save outlives the Card Page that made it."
  [user-id]
  (e/client
    (dom/div
      (dom/props {:class "card-edit-saver" :hidden true})
      (e/for [edit (e/diff-by :card-id (pending-edits (e/watch !cards)))]
        (do (log/log-debug (str "CardEditSaver save card-id=" (:card-id edit)
                             " seq=" (:edit-seq edit) " end-visit=" (boolean (:end-visit? edit))))
            (CardSave user-id edit))))))
