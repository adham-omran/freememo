(ns freememo.page-title-format-test
  "Tab title format and vocabulary (plans/reactive-page-title.md §1).

   Needs no database: freememo.page-title-format has no requires."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [freememo.page-title-format :as fmt]))

(deftest a-name-is-followed-by-the-brand
  (is (= "Thermodynamics, ch. 3 | FreeMemo" (fmt/page-title "Thermodynamics, ch. 3"))))

(deftest a-name-with-no-visible-character-reads-untitled
  (doseq [blank ["" " " "\t\n "]]
    (is (= "Untitled | FreeMemo" (fmt/page-title blank)) (pr-str blank))))

(deftest a-missing-item-reads-not-found
  (is (= "Not found | FreeMemo" (fmt/page-title nil))))

(deftest every-tab-has-its-label
  (is (= {:home "Home" :viewer "Viewer" :library "Library" :learn "Learn"
          :schedule "Schedule" :curriculum "Curriculum" :quiz "Quiz" :comprehension "Comprehension"
          :search "Search" :knowledge "Knowledge" :graph "Graph"
          :import "Import" :help "Help" :settings "Settings" :credits "Credits"}
        fmt/tab-labels)))

(deftest an-unknown-tab-reads-not-found
  (is (= "Not found | FreeMemo" (fmt/page-title (get fmt/tab-labels :foo)))))

(deftest a-self-titled-tab-has-a-label-for-its-list-view
  (is (every? fmt/tab-labels fmt/self-titled-tabs)))

(deftest every-tab-main-renders-has-a-label
  ;; The same branch shape playwright/support/counts-from-source.mjs counts as
  ;; Routes. A tab added there without a label reads "Not found" in its tab.
  (let [source (slurp (io/file "src/freememo/main.cljc"))
        tabs (set (map (comp keyword second)
                    (re-seq #"\(when \(= active-tab :([a-z-]+)\)" source)))]
    (is (seq tabs) "no (when (= active-tab :kw) …) branch found in main.cljc")
    (is (empty? (remove fmt/tab-labels tabs))
      (str "tabs with no label: " (vec (remove fmt/tab-labels tabs))))))

(deftest known-tab-is-true-for-a-labelled-tab-only
  (doseq [tab [:home :viewer :library :learn :schedule :curriculum :quiz :comprehension
               :search :knowledge :graph :import :help :settings :credits]]
    (is (true? (fmt/known-tab? tab)) (pr-str tab)))
  (doseq [other [:does-not-exist :privacy nil "home" 'home 42]]
    (is (false? (fmt/known-tab? other)) (pr-str other))))

(defn- main-branch-tabs
  "The tabs `Main` mounts a page for: each `(when (= active-tab :kw)` branch
   and each kept page's `shown? (= active-tab :kw)` test (Learn, Library)."
  [source]
  (set (map (comp keyword second)
         (concat (re-seq #"\(when \(= active-tab :([a-z-]+)\)" source)
                 (re-seq #"shown\? \(= active-tab :([a-z-]+)\)" source)))))

(deftest every-label-has-a-main-branch
  ;; A label with no branch mounts nothing in #main-content, and the
  ;; "Loading placeholders" CSS spins there forever
  ;; (plans/do-not-resolve-what-does-not-exist.md D4).
  (let [tabs (main-branch-tabs (slurp (io/file "src/freememo/main.cljc")))
        unmounted (remove tabs (keys fmt/tab-labels))]
    (is (contains? tabs :learn) "the kept Learn page's shown? test is not counted")
    (is (contains? tabs :library) "the kept Library page's shown? test is not counted")
    (is (empty? unmounted) (str "labels with no Main branch: " (vec unmounted)))))

(deftest main-mounts-the-not-found-page-for-an-unknown-tab
  ;; One when-not beside the tab branches, never a case (D1).
  (let [source (slurp (io/file "src/freememo/main.cljc"))]
    (is (= 1 (count (re-seq #"\(when-not \(page-title-format/known-tab\? active-tab\)" source))))))

(deftest a-walkthrough-is-titled-by-its-name-then-its-repository
  (is (= "Split hold (owner/grid) | FreeMemo"
        (fmt/page-title (fmt/walkthrough-name "Split hold" "owner/grid"))))
  (is (= "Not found | FreeMemo" (fmt/page-title (fmt/walkthrough-name nil nil)))))

(deftest a-card-is-titled-by-its-label-then-its-kind
  ;; The Card Page's tab (plans/supermemo-like-view-of-cards.md D3): the
  ;; card's one-line label, then its kind in parentheses.
  (is (= "What is entropy? (Basic card) | FreeMemo"
        (fmt/page-title (fmt/card-name "What is entropy?" "Basic"))))
  (is (= "Image occlusion (3 masks) (Occlusion card) | FreeMemo"
        (fmt/page-title (fmt/card-name "Image occlusion (3 masks)" "Occlusion"))))
  (testing "no card reads Not found"
    (is (= "Not found | FreeMemo" (fmt/page-title (fmt/card-name nil nil))))))
