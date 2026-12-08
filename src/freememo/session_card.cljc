(ns freememo.session-card
  "A card opened inside a Learn Session or a Subset Review
   (plans/supermemo-like-view-of-cards.md D8, user stories 62 and 63).

   With Cards in Hierarchy on, a click on a card row in the session's
   Hierarchy Panel shows that card's Card Page in place of the topic body,
   inside the session's Topic View. The route does not change and the session
   does not end: its queue and position stay. Back to topic shows the body
   again. Another card row shows that card.

   State: `!state` is nil (the body shows) or {:topic-id :card-id}, the card
   shown over session topic :topic-id. A card shows only over the topic it was
   opened on, so when the queue moves on the next topic's body shows, whatever
   the state still says. One session runs per page load; the session clears
   the state as it mounts and unmounts.

   Next, Postpone and Done first write the card's Pending Edit, then act on
   the session topic: their taps call `leave-shown!` before they send their
   own action. It is the step that leaving the card uses
   (card-page-save/leave-card): the Pending Edit goes to CardEditSaver and
   ends the visit. The Card Page's unmount leaves the card again, which keeps
   the one save. The session queue is a snapshot and does not watch the card
   channel (see the comment on `learn-session` in freememo.main)."
  (:require
   [freememo.card-page-save :as save]
   [freememo.navigation :as nav]
   [freememo.rich-text-editor :as editor]))

;; ---------------------------------------------------------------------------
;; Pure steps
;; ---------------------------------------------------------------------------

(defn open
  "The state after a click on card `card-id`'s row over session topic
   `topic-id`."
  [_state topic-id card-id]
  {:topic-id topic-id :card-id card-id})

(defn back
  "The state after Back to topic: the body shows."
  [_state]
  nil)

(defn shown
  "The card shown over session topic `topic-id`, or nil when its body shows."
  [state topic-id]
  (when (and (some? topic-id) (= topic-id (:topic-id state)))
    (:card-id state)))

(defn held
  "What a session's card layer holds after `prev` (this step's last result,
   or nil), with `card-id` the session's card (`shown`, nil while the body
   shows) and `answer` the latest card read: nil while it is pending, else
   {:card-id :view}, :view nil for a card that reads nil.

   Post: nil (the body shows) or {:card-id :view}. A newly shown card waits
   for its own read, and until then the body, or the previous card, stays
   (D5 of plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md, as
   navigation/viewer-shown does in the Viewer). Back to topic and the next
   topic show the body at once."
  [prev card-id answer]
  (cond
    (nil? card-id) nil
    (and (some? answer) (= card-id (:card-id answer)))
    {:card-id card-id :view (:view answer)}
    :else prev))

(defn layer
  "The one card layer's input (plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md,
   Shown card): {:card-id :current-card-id :view :leave}. The content column
   and the card layer read :card-id, the card shown over the hidden body,
   and :view, its view, which has always arrived. The Hierarchy Panel's
   current card is :current-card-id, current at once (D5).

   In a session (`in-session?`) the card is the one the session's `state`
   shows over topic `topic-id`, and `card` is `held`'s result: the card
   whose read arrived. :leave is :show-body.
   In the Viewer `card` is nil on a topic address, or the route's card:
   {:route-card-id :card-id :view} (main/ViewerPage), where :card-id stays
   the card already shown, or nil, until the route's card arrives. :leave is
   :open-topic (D10)."
  [in-session? state topic-id card]
  (if in-session?
    {:card-id (:card-id card) :current-card-id (shown state topic-id)
     :view (:view card) :leave :show-body}
    {:card-id (:card-id card)
     :current-card-id (:route-card-id card)
     :view (:view card)
     :leave :open-topic}))

(defn leave-step
  "What Back to topic, Open topic and Delete do after them, as data:
   [:show-body] in a session, where the route stays (D8), or
   [:navigate :viewer nav] to open the card's topic `topic-id` in the Viewer
   (D10). nil when the Viewer has no topic to open."
  [leave topic-id]
  (case leave
    :show-body [:show-body]
    :open-topic (when (some? topic-id)
                  [:navigate :viewer (nav/nav-topic topic-id nil)])
    nil))

(defn body
  "What the session's Topic View shows over topic `topic-id`: [:card id] or
   [:topic topic-id]."
  [state topic-id]
  (if-let [card-id (shown state topic-id)]
    [:card card-id]
    [:topic topic-id]))

(defn leave-shown
  "Before Next, Postpone or Done: {:cards :state}, the page load's card
   entries after leaving the shown card on page load `client-id`, and the
   state with the body shown. With no card shown, `cards` is unchanged."
  [cards state client-id]
  {:cards (if-let [card-id (:card-id state)]
            (save/leave-card cards card-id client-id)
            cards)
   :state nil})

(defn content-class
  "The class of the content column: the topic body hides under a shown card."
  [card-id]
  (if card-id "content-column content-column--card" "content-column"))

;; ---------------------------------------------------------------------------
;; The page load's state
;; ---------------------------------------------------------------------------

;; nil or {:topic-id :card-id}. See the namespace doc.
(defonce !state (atom nil))

(defn opener
  "The card row click of a session's Hierarchy Panel over topic `topic-id`,
   or nil outside a session (`in-session?` false), where a click opens the
   card's route (ticket 04)."
  [in-session? topic-id]
  (when in-session?
    (fn [card-id] (swap! !state open topic-id card-id) nil)))

(defn back!
  "Back to topic. The Card Page's unmount writes the Pending Edit."
  []
  (swap! !state back)
  nil)

(defn leave-shown!
  "Write the shown card's Pending Edit, then show the body. Next, Postpone
   and Done call it at their tap, before their own action. Returns nil."
  []
  (let [state @!state]
    (swap! save/!cards #(:cards (leave-shown % state editor/client-id)))
    (reset! !state (:state (leave-shown nil state editor/client-id)))
    nil))

(defn reset-session!
  "A session mounted or ended: no card shows."
  []
  (reset! !state nil)
  nil)
