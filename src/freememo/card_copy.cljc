(ns freememo.card-copy
  "Copy a card into a new one from any route: today's Copy Card modal
   (card-modals/CopyCardModal), opened by a card row's Copy… and by the Card
   Page's Copy (plans/supermemo-like-view-of-cards.md D9, D12, D24; ticket 08
   of that spec).

   The Card Table and Library Cards open the copy modal from their Edit Card
   modal's Create copy…, which knows the edited text. A Hierarchy Panel card
   row and the Card Page have no edit modal, so they ask here:

     - `open-for-card!` with a card id: the host reads the card's stored text
       on the server, then opens the modal on it (a row's Copy…).
     - `open!` with a ready copy request: the Card Page builds it from the text
       its fields show, Pending Edits included (`copy-request`).

   The request atom lives here, not in freememo.target-modals, so the Card
   Page can open the modal without requiring every modal that namespace
   mounts. target-modals/TargetModals mounts `CardCopyHost` once in Main: the
   modal is a sibling of every page (.claude/rules/modals-keyboard.md).

   Only Basic, Cloze and Overlapping cards copy here (card-target/copyable-kinds).
   An Occlusion group and a Score group copy themselves in their own editors
   (Duplicate)."
  (:require [hyperfiddle.electric3 :as e]
            [freememo.card-modals :as card-modals :refer [CopyCardModal]]
            [freememo.card-page-save :as save]
            [freememo.card-target :as card-target]
            #?(:clj [freememo.db :as db])))

;; nil | {:card-id n} (read the card, then open) | a copy request
;; ({:mode :copy …}, the shape card-modals/CopyCardButton writes).
;; CopyCardModal closes itself by resetting it to nil.
(defonce !request (atom nil))

(defn open!
  "Open the Copy Card modal on `request` (copy-request). Returns nil."
  [request]
  (when request (reset! !request request))
  nil)

(defn open-for-card!
  "Open the Copy Card modal on the stored text of card `card-id`. Returns nil."
  [card-id]
  (when card-id (reset! !request {:card-id card-id}))
  nil)

(defn copy-request
  "The Copy Card modal's request for the card in `view`.
   Pre : `view` has :kind, :topic-id, :root-id and the card's fields as
         card-page-save names them: :question :answer :cloze for Basic and
         Cloze, :ol-question :ol-items :ol-before :ol-reveal for Overlapping.
   Post: {:mode :copy :kind :topic-id :root-topic-id :prefill :source}, the
         shape card-modals/CopyCardButton writes. :topic-id is the card's own
         topic, so the copy lands where the card lives. :source is the card as
         card-modals/composed-card builds it, so the modal refuses an
         unchanged copy. nil for a kind the modal does not copy."
  [view]
  (let [kind (:kind view)
        base {:mode :copy :kind kind :topic-id (:topic-id view) :root-topic-id (:root-id view)}]
    (when (contains? card-target/copyable-kinds kind)
      (if (= "overlapping" kind)
        ;; From the stored item vector, not through Quill HTML: the HTML
        ;; parse (card-modals/quill-html->items) runs in the browser only.
        (let [ol {:question (or (:ol-question view) "")
                  :items (vec (:ol-items view))
                  :before (card-modals/ol-before-int (:ol-before view))
                  :reveal? (boolean (:ol-reveal view))}]
          (assoc base :prefill {:ol ol} :source (assoc ol :kind kind)))
        (let [fields {:question (or (:question view) "")
                      :answer (or (:answer view) "")
                      :cloze (or (:cloze view) "")}]
          (assoc base
            :prefill (card-modals/copy-prefill kind fields)
            :source (card-modals/composed-card kind fields)))))))

(defn copy-view
  "What copy-request reads of a flashcard row (db/get-card-for-user), or nil."
  [card]
  (when card
    (merge {:kind (:flashcards/kind card)
            :topic-id (:flashcards/topic_id card)
            :root-id (:flashcards/root_topic_id card)}
      (save/card-stored-fields card))))

(defn copy-request*
  "Server read behind a row's Copy…: the copy request of the reader's own
   card `card-id`, or nil for a missing card, another account's card, or a
   kind the modal does not copy."
  [user-id card-id]
  #?(:clj (copy-request (copy-view (db/get-card-for-user user-id card-id)))
     :cljs nil))

(defn loaded!
  "The read for `card-id` answered `request`. Open the modal on it, unless
   the reader asked for another copy meanwhile. A card that is gone closes
   the request. Returns nil."
  [card-id request]
  (swap! !request (fn [current]
                    (if (= current {:card-id card-id}) request current)))
  nil)

(e/defn CardCopyLoader
  "Read card `card-id`'s copy request, then hand it to the host."
  [user-id card-id]
  (e/client
    (let [loaded (peek (e/as-vec (e/server (e/Offload #(do {:request (copy-request* user-id card-id)})))))]
      (when loaded
        (loaded! card-id (:request loaded))))))

(e/defn CardCopyHost
  "Headless until a request arrives. Mounted once, by target-modals/TargetModals."
  [user-id]
  (e/client
    (let [request (e/watch !request)]
      (if (= :copy (:mode request))
        (CopyCardModal !request user-id)
        (when-some [card-id (:card-id request)]
          (CardCopyLoader user-id card-id))))))
