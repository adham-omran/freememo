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
