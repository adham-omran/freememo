(ns freememo.session-card-test
  "What the body of a Learn Session or a Subset Review shows when a card row
   is clicked (plans/supermemo-like-view-of-cards.md D8;
   plans/supermemo-like-view-of-cards/issues/10-open-a-card-in-a-learn-session-or-subset-review.md).
   No database."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.card-page :as card-page]
            [freememo.card-page-save :as save]
            [freememo.navigation :as nav]
            [freememo.session-card :as session-card]))

(def ^:private basic-view
  {:id 7 :kind "basic" :question "<p>Q</p>" :answer "<p>A</p>" :cloze ""})

(defn- typed
  "Card 7's entry after the reader typed into its Answer."
  []
  (save/note-edit (save/open-card nil basic-view)
    {:card-id 7 :kind "basic" :field :answer :html "<p>A2</p>"
     :client-id "c" :edit-seq 1 :edit-id "e1"}))

(deftest the-body-shows-the-topic-until-a-card-row-is-clicked
  (is (= [:topic 10] (session-card/body nil 10))))

(deftest a-card-click-shows-the-card-and-back-to-topic-shows-the-body
  (let [opened (session-card/open nil 10 7)]
    (is (= [:card 7] (session-card/body opened 10)))
    (testing "another card row shows that card"
      (is (= [:card 8] (session-card/body (session-card/open opened 10 8) 10))))
    (is (= [:topic 10] (session-card/body (session-card/back opened) 10)))))

(deftest next-with-a-card-open-writes-the-edit-then-shows-the-next-topic
  (let [state (session-card/open nil 10 7)
        {:keys [cards state]} (session-card/leave-shown {7 (typed)} state "c")]
    (testing "the card's Pending Edit is handed to the saver, and ends the visit"
      (is (= {:question "<p>Q</p>" :answer "<p>A2</p>" :cloze ""}
             (get-in cards [7 :edit :fields])))
      (is (true? (get-in cards [7 :edit :end-visit?]))))
    (testing "the current topic and the next one show their body"
      (is (= [:topic 10] (session-card/body state 10)))
      (is (= [:topic 11] (session-card/body state 11))))))

(deftest a-card-opened-over-one-topic-never-covers-the-next
  (is (= [:topic 11] (session-card/body (session-card/open nil 10 7) 11))))

(deftest leaving-with-no-card-open-changes-nothing
  (let [cards {7 (typed)}]
    (is (= {:cards cards :state nil} (session-card/leave-shown cards nil "c")))))

(deftest leaving-twice-sends-one-save
  (testing "the leave of Next, then the leave of the page's unmount, keep one save"
    (let [once (save/leave-card {7 (typed)} 7 "c")]
      (is (= once (save/leave-card once 7 "c"))))))

(deftest a-session-shows-its-card-only-over-the-topic-it-was-opened-on
  (let [state (session-card/open nil 10 7)
        held {:card-id 7 :view {:id 7}}]
    (is (= {:card-id 7 :current-card-id 7 :view {:id 7} :leave :show-body}
           (session-card/layer true state 10 held)))
    (testing "the next topic's body shows, whatever the state still says"
      (is (= {:card-id nil :current-card-id nil :view nil :leave :show-body}
             (session-card/layer true state 11 nil))))
    (testing "card to card: the new card's row is current, the old card still shows"
      (is (= {:card-id 6 :current-card-id 7 :view {:id 6} :leave :show-body}
             (session-card/layer true state 10 {:card-id 6 :view {:id 6}}))))
    (testing "the row is current at once, while the body still shows (D5)"
      (is (= {:card-id nil :current-card-id 7 :view nil :leave :show-body}
             (session-card/layer true state 10 nil))))))

(deftest a-session-card-shows-once-its-read-arrived
  ;; plans/i-don-t-like-how-much-mounting-and-unmounting-happ/issues/04-…:
  ;; the driven run saw the session hide the body before the Card Page had
  ;; its data, an empty middle column. The body, or the previous card, stays
  ;; until the session card's read arrives, as in the Viewer (D5).
  (testing "a click keeps the body while the read is pending"
    (is (nil? (session-card/held nil 7 nil)))
    (is (nil? (session-card/held nil 7 {:card-id 6 :view {:id 6}}))))
  (testing "the read arrives: the card shows with its view"
    (is (= {:card-id 7 :view {:id 7}}
           (session-card/held nil 7 {:card-id 7 :view {:id 7}}))))
  (testing "card to card keeps the old card until the new one arrives"
    (is (= {:card-id 6 :view {:id 6}}
           (session-card/held {:card-id 6 :view {:id 6}} 7 {:card-id 6 :view {:id 6}})))
    (is (= {:card-id 6 :view {:id 6}}
           (session-card/held {:card-id 6 :view {:id 6}} 7 nil))))
  (testing "Back to topic and the next topic show the body at once"
    (is (nil? (session-card/held {:card-id 7 :view {:id 7}} nil {:card-id 7 :view {:id 7}}))))
  (testing "a card that reads nil shows, so the layer can say it is gone"
    (is (= {:card-id 7 :view nil}
           (session-card/held nil 7 {:card-id 7 :view nil})))))

(deftest the-viewer-shows-the-route-card
  (testing "with no card on the route the body shows"
    (is (= {:card-id nil :current-card-id nil :view nil :leave :open-topic}
           (session-card/layer false nil 10 nil))))
  (testing "a card on the route shows once it arrived, and the session state is ignored"
    (is (= {:card-id 7 :current-card-id 7 :view {:id 7} :leave :open-topic}
           (session-card/layer false (session-card/open nil 10 8) 10
             {:route-card-id 7 :card-id 7 :view {:id 7}}))))
  (testing "the route's card row is current at once, while the body or the
            previous card still shows (D5)"
    (is (= {:card-id nil :current-card-id 7 :view nil :leave :open-topic}
           (session-card/layer false nil 10 {:route-card-id 7})))
    (is (= {:card-id 6 :current-card-id 7 :view {:id 6} :leave :open-topic}
           (session-card/layer false nil 10
             {:route-card-id 7 :card-id 6 :view {:id 6}})))))

(deftest a-session-leave-shows-the-body-and-keeps-the-route
  (is (= [:show-body] (session-card/leave-step :show-body 3))))

(deftest the-viewer-leave-opens-the-cards-own-topic
  (is (= [:navigate :viewer (nav/nav-topic 3 nil)]
         (session-card/leave-step :open-topic 3)))
  (testing "with no topic to open there is nothing to do"
    (is (nil? (session-card/leave-step :open-topic nil)))))

(deftest the-bar-goes-back-to-the-topic-in-a-session-and-opens-the-topic-on-the-route
  (let [shown (atom :card)
        back! (fn [] (reset! shown :body) nil)
        opened (atom nil)
        navigate! (fn [& args] (reset! opened args))]
    (testing "in a session the last button is Back to topic, and it shows the body"
      (is (= "Back to topic" (card-page/leave-label :show-body)))
      ((card-page/leave-to :show-body back! navigate! 3))
      (is (= :body @shown))
      (is (nil? @opened) "the route does not change"))
    (testing "on the route it is Open topic, and it opens the card's topic"
      (is (= "Open topic" (card-page/leave-label :open-topic)))
      ((card-page/leave-to :open-topic back! navigate! 3))
      (is (= [:viewer (nav/nav-topic 3 nil)] @opened)))
    (testing "nil when it cannot act"
      (is (nil? (card-page/leave-to :open-topic back! nil 3))))))
