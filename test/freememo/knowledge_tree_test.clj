(ns freememo.knowledge-tree-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [freememo.knowledge-tree :as tree]))

(def ^:private roots-and-child
  [{:topics/id 1 :topics/parent_id nil :topics/title "Alpha"
    :topics/kind "basic" :topics/created_at 1 :has_children true}
   {:topics/id 2 :topics/parent_id nil :topics/title "Beta"
    :topics/kind "basic" :topics/created_at 2 :has_children false}
   {:topics/id 3 :topics/parent_id 1 :topics/title "Child"
    :topics/kind "basic" :topics/created_at 3 :has_children false}])

(def ^:private progress
  {1 {:total-items 2 :done-items 1 :total-cards 2 :synced-cards 1}
   2 {:total-items 1 :done-items 1 :total-cards 1 :synced-cards 1}})

(deftest tree-read-model-contract
  (testing "collapsed roots keep undisclosed-child metadata"
    (let [rows (tree/build-tree-rows roots-and-child progress
                 "" "all" "all" :added :desc {:mode :set :ids #{}})]
      (is (= [2 1] (mapv #(get-in % [:topic :topics/id]) rows)))
      (is (true? (:has-children (second rows))))))
  (testing "expansion adds only the loaded branch"
    (let [rows (tree/build-tree-rows roots-and-child progress
                 "" "all" "all" :document :asc {:mode :set :ids #{1}})]
      (is (= [1 3 2] (mapv #(get-in % [:topic :topics/id]) rows)))))
  (testing "maintained progress drives an exact completion sort"
    (let [rows (tree/build-tree-rows roots-and-child progress
                 "" "all" "all" :done :desc {:mode :set :ids #{}})]
      (is (= [2 1] (mapv #(get-in % [:topic :topics/id]) rows)))))
  (testing "one row DTO excludes the nested source row"
    (let [row (first (tree/build-tree-rows roots-and-child progress
                       "" "all" "all" :document :asc {:mode :set :ids #{}}))
          dto (tree/tree-row-dto row)]
      (is (= 1 (:id dto)))
      (is (nil? (:topic dto)))
      (is (= 2 (:total-items dto))))))

;; The rows that db/get-library-search-items returns for "cases": the match
;; at depth 2 and its ancestors, and a match under a PDF page stub.
(def ^:private search-hits
  [{:topics/id 1 :topics/parent_id nil :topics/title "Alpha"
    :topics/kind "basic" :topics/created_at 1 :has_children true}
   {:topics/id 3 :topics/parent_id 1 :topics/title "Child"
    :topics/kind "basic" :topics/created_at 3 :has_children true}
   {:topics/id 4 :topics/parent_id 3 :topics/title "The Cases"
    :topics/kind "basic" :topics/created_at 4 :has_children true}
   {:topics/id 10 :topics/parent_id nil :topics/title "Book"
    :topics/kind "pdf" :topics/created_at 0 :has_children true}
   {:topics/id 11 :topics/parent_id 10 :topics/title "Page 1"
    :topics/kind "page" :topics/created_at 5 :has_children true}
   {:topics/id 12 :topics/parent_id 11 :topics/title "cases in court"
    :topics/kind "basic" :topics/created_at 6 :has_children false}])

(defn- ids [rows] (mapv #(get-in % [:topic :topics/id]) rows))

(deftest search-finds-nested-matches
  (testing "a deep match shows under its open ancestors"
    (let [rows (tree/build-tree-rows search-hits progress
                 " cases " "all" "all" :document :asc {:mode :all :ids #{}})]
      (is (= [1 3 4 10 12] (ids rows)))
      (testing "ancestors that do not match are context rows"
        (is (= [true true false true false] (mapv :context? rows))))
      (testing "an arrow shows only over kept rows, the menu keeps the real fact"
        (let [deep (tree/tree-row-dto (nth rows 2))]
          (is (false? (:has-children deep)))
          (is (true? (:subtree? deep)))
          (is (true? (:has-children? (tree/tree-row-subject deep))))))))
  (testing "a row the user collapsed hides its matches"
    (is (= [1 3 10 12]
           (ids (tree/build-tree-rows search-hits progress
                  "cases" "all" "all" :document :asc {:mode :all :ids #{3}})))))
  (testing "the root filters still apply to a root that holds a match"
    (is (= [10 12]
           (ids (tree/build-tree-rows search-hits progress
                  "cases" "pdf" "all" :document :asc {:mode :all :ids #{}}))))))

(deftest search-query-is-the-trimmed-text
  (is (nil? (tree/search-query nil)))
  (is (nil? (tree/search-query "   ")))
  (is (= "cases" (tree/search-query "  cases "))))

(deftest document-kind-filter-covers-root-kinds
  (is (= ["all" "basic" "pdf" "epub" "web" "wikipedia" "markdown"
          "audio" "score" "video" "video-playlist" "youtube" "code" "supermemo"
          "poem"]
         (mapv first tree/document-kind-options))))

(deftest search-collapse-belongs-to-its-query
  (let [state (tree/toggle-search-collapsed {:q nil :ids #{}} "cases" 3)]
    (is (= #{3} (tree/search-collapsed-ids state "cases")))
    (testing "a new search text opens every path again"
      (is (= #{} (tree/search-collapsed-ids state "case"))))
    (testing "a second toggle opens the row"
      (is (= #{} (tree/search-collapsed-ids
                   (tree/toggle-search-collapsed state "cases" 3) "cases"))))))

(deftest a-search-keeps-the-browse-expansion-apart
  (let [browse {:mode :set :ids #{7}}]
    (is (= {:mode :all :ids #{3}} (tree/tree-expansion "cases" #{3} browse)))
    (is (= browse (tree/tree-expansion nil #{3} browse)))))

(deftest a-returned-to-query-opens-every-path
  (let [state (-> {:q nil :ids #{}}
                (tree/open-for-query "cases")
                (tree/toggle-search-collapsed "cases" 3))]
    (is (= state (tree/open-for-query state "cases")))
    (is (= #{} (-> state
                 (tree/open-for-query "case")
                 (tree/open-for-query "cases")
                 (tree/search-collapsed-ids "cases"))))))
