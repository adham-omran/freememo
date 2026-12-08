(ns freememo.navigation-test
  "The pure route rules of `freememo.navigation`. DB-free: the namespace
   requires nothing but clojure.string."
  (:require
   [clojure.test :refer [deftest is testing]]
   [freememo.navigation :as nav]))

(deftest route-id-parses-only-integers
  ;; router5 decodes each path segment as EDN, so a segment arrives as a
  ;; number, a symbol or nil (plans/do-not-resolve-what-does-not-exist.md D3).
  (testing "an integer segment, as router5 gives it or as a string, parses"
    (is (= 42 (nav/route-id 42)))
    (is (= 42 (nav/route-id "42")))
    (is (= -1 (nav/route-id -1))))
  (testing "a word, nothing, a fraction and an integer too big for a long do not"
    (is (nil? (nav/route-id 'abc)))
    (is (nil? (nav/route-id "abc")))
    (is (nil? (nav/route-id nil)))
    (is (nil? (nav/route-id 1.5)))
    (is (nil? (nav/route-id "1.5")))
    (is (nil? (nav/route-id 99999999999999999999N)))
    (is (nil? (nav/route-id "99999999999999999999")))))

(deftest the-card-nav-type-gives-the-card-route
  ;; /viewer/card/<id>, a Viewer sub-route that names one card
  ;; (plans/supermemo-like-view-of-cards.md D3). ViewerContent reads the id
  ;; segment back through route-id.
  (testing "nav-card names the card, and its route is /viewer/card/<id>"
    (is (= {:type :card :card-id 42} (nav/nav-card 42)))
    (is (= '(viewer card 42) (nav/card-route (nav/nav-card 42)))))
  (testing "the id segment reads back as the card"
    (let [[_viewer _card seg] (nav/card-route (nav/nav-card 42))]
      (is (= 42 (nav/route-id seg)))))
  (testing "a word or a missing segment reads as no card"
    (is (nil? (nav/route-id 'abc)))
    (is (nil? (nav/route-id nil)))))

;; One Viewer branch for /viewer/topic/<id>[/<page>] and /viewer/card/<id>
;; (plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md, D2, D5,
;; D12, D16, D17). router5 gives each segment decoded as EDN.

(deftest the-viewer-address-parses-a-topic-and-a-card
  (testing "a topic address gives its topic id and page"
    (is (= {:card? false :topic-id 5 :page 3 :walkthrough-id nil :card-id nil}
           (nav/viewer-address '[topic 5 3])))
    (is (= {:card? false :topic-id 5 :page nil :walkthrough-id nil :card-id nil}
           (nav/viewer-address '[topic 5]))))
  (testing "the walkthrough sub-route gives its id and no page"
    (is (= {:card? false :topic-id 5 :page nil :walkthrough-id 9 :card-id nil}
           (nav/viewer-address '[topic 5 walkthrough 9]))))
  (testing "a card address gives its card id and no topic"
    (is (= {:card? true :topic-id nil :page nil :walkthrough-id nil :card-id 42}
           (nav/viewer-address '[card 42]))))
  (testing "a word or a missing segment reads as nothing"
    (is (nil? (:topic-id (nav/viewer-address '[topic abc]))))
    (is (nil? (:topic-id (nav/viewer-address '[topic]))))
    (is (nil? (:page (nav/viewer-address '[topic 5 abc]))))
    (is (nil? (:walkthrough-id (nav/viewer-address '[topic 5 walkthrough abc]))))
    (is (nil? (:card-id (nav/viewer-address '[card abc]))))
    (is (nil? (:card-id (nav/viewer-address '[card]))))
    (is (:card? (nav/viewer-address '[card abc])))
    (is (nil? (nav/viewer-address '[learn-session])))))

(deftest topic-and-card-share-one-viewer-page
  (is (nav/viewer-page? 'topic))
  (is (nav/viewer-page? 'card))
  (is (not (nav/viewer-page? 'learn-session)))
  (is (not (nav/viewer-page? 'subset-review)))
  (is (not (nav/viewer-page? nil))))

(def ^:private card-7 {:id 7 :topic-id 12 :under-topic-id 10})

(defn- arrive [card-id view] {:card-id card-id :view view})

(deftest the-shown-step-keeps-the-old-page-until-the-card-arrives
  (let [topic (nav/viewer-shown nil (nav/viewer-address '[topic 10 3]) nil)]
    (testing "a topic address shows its topic and page at once"
      (is (= {:topic-id 10 :page 3} topic)))
    (testing "a card address keeps the topic body until the card's data arrives"
      (is (= topic (nav/viewer-shown topic (nav/viewer-address '[card 7]) nil))))
    (testing "then the card shows over the topic under it, on the same page"
      (is (= {:topic-id 10 :page 3 :card-id 7 :view card-7}
             (nav/viewer-shown topic (nav/viewer-address '[card 7]) (arrive 7 card-7)))))
    (testing "a card under another topic passes no page"
      (is (= {:topic-id 20 :page nil :card-id 8 :view {:id 8 :under-topic-id 20}}
             (nav/viewer-shown topic (nav/viewer-address '[card 8])
               (arrive 8 {:id 8 :under-topic-id 20}))))))
  (let [shown-7 {:topic-id 10 :page 3 :card-id 7 :view card-7}]
    (testing "card to card keeps the old card until the next one arrives"
      (is (= shown-7 (nav/viewer-shown shown-7 (nav/viewer-address '[card 8]) nil)))
      (is (= shown-7 (nav/viewer-shown shown-7 (nav/viewer-address '[card 8])
                       (arrive 7 card-7)))
          "the old card's answer is not the new card's"))
    (testing "Back to the topic takes only the card away"
      (is (= {:topic-id 10 :page 3}
             (nav/viewer-shown shown-7 (nav/viewer-address '[topic 10 3]) nil)))))
  (testing "a card that reads nil is not found"
    (is (:not-found? (nav/viewer-shown nil (nav/viewer-address '[card 7]) (arrive 7 nil)))))
  (testing "a card address with a word names no card"
    (is (:not-found? (nav/viewer-shown nil (nav/viewer-address '[card abc]) nil))))
  (testing "a cold card address shows nothing until the card arrives"
    (is (nil? (nav/viewer-shown nil (nav/viewer-address '[card 7]) nil)))))

(deftest the-viewer-page-state
  (let [topic-addr (nav/viewer-address '[topic 10])
        card-addr (nav/viewer-address '[card 7])]
    (testing "a topic the reader may open is ready, any other is not found"
      (is (= :ready (nav/viewer-state {:topic-id 10} true)))
      (is (= :not-found (nav/viewer-state {:topic-id 10} false)))
      (is (= :not-found (nav/viewer-state {:topic-id 10} nil)))
      (is (= :not-found (nav/viewer-state (nav/viewer-shown nil (nav/viewer-address '[topic abc]) nil) nil))))
    (testing "a pending card read is neither empty nor not found"
      (is (= :pending (nav/viewer-state (nav/viewer-shown nil card-addr nil) nil))))
    (testing "a card that read nil is not found"
      (is (= :not-found (nav/viewer-state (nav/viewer-shown nil card-addr (arrive 7 nil)) true))))
    (is (some? topic-addr))))

(deftest the-route-owns-the-title
  (is (= [:topic 10] (nav/viewer-title (nav/viewer-address '[topic 10 3]))))
  (is (= [:card 7] (nav/viewer-title (nav/viewer-address '[card 7]))))
  (is (= [:walkthrough 9] (nav/viewer-title (nav/viewer-address '[topic 5 walkthrough 9])))))
