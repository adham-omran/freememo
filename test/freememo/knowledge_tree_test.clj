(ns freememo.knowledge-tree-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [freememo.knowledge-tree :as tree]
   [freememo.tree-dnd :as tree-dnd]))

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

;; A drag greys out the dragged row and its shown descendants. The server sends
;; their [k, k+n) range of display orders, not the id set of the whole subtree
;; (plans/hierarchy-needs-to-be-virtual-scroll-and-only-what.md, D3).
(def ^:private nested-roots
  [{:topics/id 1 :topics/parent_id nil :topics/title "Alpha"
    :topics/kind "basic" :topics/created_at 1 :has_children true}
   {:topics/id 2 :topics/parent_id nil :topics/title "Beta"
    :topics/kind "basic" :topics/created_at 2 :has_children false}
   {:topics/id 3 :topics/parent_id 1 :topics/title "Child"
    :topics/kind "basic" :topics/created_at 3 :has_children true}
   {:topics/id 4 :topics/parent_id 3 :topics/title "Grandchild"
    :topics/kind "basic" :topics/created_at 4 :has_children false}
   {:topics/id 5 :topics/parent_id 1 :topics/title "Second child"
    :topics/kind "basic" :topics/created_at 5 :has_children false}])

;; The PDF root of search-hits, its page stub and the extract under it.
(def ^:private search-hits-pdf (filterv #(#{10 11 12} (:topics/id %)) search-hits))

(defn- forbidden-rows
  "The topic ids of the rows inside the drag range of drag-src."
  [rows drag-src]
  (let [r (tree-dnd/drag-range rows drag-src)]
    (into [] (keep-indexed (fn [i row] (when (tree-dnd/in-range? r i)
                                         (get-in row [:topic :topics/id]))))
      rows)))

(deftest a-library-drag-range-holds-the-row-and-its-shown-descendants
  (let [browse (tree/build-tree-rows nested-roots progress
                 "" "all" "all" :document :asc {:mode :set :ids #{1 3}})]
    (is (= [1 3 4 5 2] (ids browse)))
    (testing "a leaf is a range of one row"
      (is (= [2 3] (tree-dnd/drag-range browse 4)))
      (is (= [4] (forbidden-rows browse 4))))
    (testing "a root with expanded children holds its shown subtree, not the next root"
      (is (= [0 4] (tree-dnd/drag-range browse 1)))
      (is (= [1 3 4 5] (forbidden-rows browse 1))))
    (testing "the last row"
      (is (= [4 5] (tree-dnd/drag-range browse 2))))
    (testing "a collapsed topic is its own row only"
      (let [collapsed (tree/build-tree-rows nested-roots progress
                        "" "all" "all" :document :asc {:mode :set :ids #{1}})]
        (is (= [1 3 5 2] (ids collapsed)))
        (is (= [3] (forbidden-rows collapsed 3))))))
  (testing "Expand all shows a depth-first flatten too"
    (let [all (tree/build-tree-rows nested-roots progress
                "" "all" "all" :document :asc {:mode :all :ids #{}})]
      (is (= [1 3 4 5 2] (ids all)))
      (is (= [3 4] (forbidden-rows all 3)))))
  (testing "a row in search mode"
    (let [rows (tree/build-tree-rows search-hits progress
                 "cases" "all" "all" :document :asc {:mode :all :ids #{}})]
      (is (= [1 3 4 10 12] (ids rows)))
      (is (= [3 4] (forbidden-rows rows 3)))
      (testing "a match under a flattened page stub belongs to its PDF root"
        (is (= [10 12] (forbidden-rows rows 10))))
      (is (= [4 5] (tree-dnd/drag-range rows 12)))))
  (testing "a PDF root's range holds the extracts its page stubs flatten to"
    (let [rows (tree/build-tree-rows (into nested-roots search-hits-pdf) progress
                 "" "all" "all" :document :asc {:mode :set :ids #{10}})]
      (is (= [1 2 10 12] (ids rows)))
      (is (= [10 12] (forbidden-rows rows 10)))
      (is (= [12] (forbidden-rows rows 12)))))
  (testing "no drag and a dragged id that is not a row grey out nothing"
    (let [rows (tree/build-tree-rows nested-roots progress
                 "" "all" "all" :document :asc {:mode :set :ids #{}})]
      (is (= [] (forbidden-rows rows nil)))
      (is (= [] (forbidden-rows rows 99))))))

(deftest a-page-row-is-never-offered-a-checkbox
  (testing "D6: every topic row of the Documents View is selectable, a PDF page row is not"
    (let [subject (fn [dto] (tree/tree-row-subject (merge {:id 1 :title "T" :status "active"} dto)))]
      (is (tree/selectable? (subject {:kind "pdf" :is-root true})) "a root")
      (is (tree/selectable? (subject {:kind "basic" :is-root false})) "an extract")
      (is (not (tree/selectable? (subject {:kind "page" :is-root false}))) "a page row"))))

(deftest shown-selection-counts-the-selected-ids-among-the-shown-rows
  (let [rows (tree/build-tree-rows roots-and-child progress
               nil "all" "all" :document :asc {:mode :set :ids #{}})]
    (is (= {:shown 0 :hidden 0} (tree/shown-selection-counts rows #{})))
    (is (= {:shown 2 :hidden 1} (tree/shown-selection-counts rows #{1 2 3}))
      "the collapsed child 3 is not in this list")))

(def ^:private flat-with-page
  "Flattened rows as build-tree-rows makes them: a PDF root, its page row and
   an extract under the page, then a second root."
  [{:depth 0 :is-root true :has-children true
    :topic {:topics/id 10 :topics/title "Book" :topics/kind "pdf" :topics/status "active"}}
   {:depth 1 :is-root false :has-children true
    :topic {:topics/id 11 :topics/title "Page 3" :topics/kind "page" :topics/status "active"}}
   {:depth 2 :is-root false :has-children false
    :topic {:topics/id 12 :topics/title "Extract" :topics/kind "basic" :topics/status "done"
            :topics/dismissed true}}
   {:depth 0 :is-root true :has-children false
    :topic {:topics/id 2 :topics/title "Notes" :topics/kind "web" :topics/status "active"}}])

(deftest select-all-subjects-skip-page-rows-in-shown-order
  (testing "D9: one subject per selectable shown row, in the order the list shows"
    (let [subjects (tree/select-all-subjects flat-with-page)]
      (is (= [10 12 2] (mapv :topic-id subjects)))
      (is (= (tree/tree-row-subject (tree/tree-row-dto (nth flat-with-page 2)))
             (second subjects))
        "the subject a tick of that row captures")
      (is (true? (:dismissed? (second subjects))))
      (is (= "done" (:status (second subjects))))))
  (testing "no rows, no subjects"
    (is (= [] (tree/select-all-subjects [])))))

(deftest shown-list-counts-count-the-rows-a-select-all-reaches
  (testing "the header is checked when every selectable shown row is selected"
    (is (= {:shown 3 :hidden 1 :selectable 3}
           (tree/shown-list-counts flat-with-page #{10 12 2 99}))))
  (testing "a page row is never counted, so it cannot keep the header mixed"
    (is (= {:shown 1 :hidden 0 :selectable 3}
           (tree/shown-list-counts flat-with-page #{2})))))

(deftest toggle-subject-adds-then-removes-the-row
  (let [!sel (atom {})
        s (tree/tree-row-subject {:id 7 :title "T" :kind "basic" :is-root true})]
    (tree/toggle-subject! !sel s)
    (is (= {7 s} @!sel))
    (tree/toggle-subject! !sel s)
    (is (= {} @!sel))))

(deftest a-selected-row-acts-on-the-whole-row-selection
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D11, D14,
  ;; stories 28-30, 33: the Cards view's rule (library-cards/selection-subjects).
  (let [s (fn [id] (tree/tree-row-subject {:id id :title (str "T" id) :kind "basic" :is-root true}))
        three {1 (s 1) 2 (s 2) 3 (s 3)}
        one {1 (s 1)}]
    (testing "a selected row with a selection of three gets all three"
      (is (= #{1 2 3} (set (map :topic-id (tree/row-subjects (s 2) three (tree/selection-subjects three)))))))
    (testing "a selected row with a selection of one gets its own"
      (is (= [(s 1)] (tree/row-subjects (s 1) one (tree/selection-subjects one)))))
    (testing "an unselected row gets its own whatever the selection"
      (doseq [sel [{} one three]]
        (is (= [(s 9)] (tree/row-subjects (s 9) sel (tree/selection-subjects sel))))))
    (testing "the shared subjects are built once, and only for more than one row"
      (is (nil? (tree/selection-subjects one)))
      (is (nil? (tree/selection-subjects {})))
      (is (= 3 (count (tree/selection-subjects three)))))))

(deftest escape-in-the-table-ends-the-row-selection
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D14, story 14.
  (let [base {:key "Escape" :default-prevented? false :menu-open? false
              :modal-open? false :selected 2}]
    (is (true? (tree/escape-ends-selection? base)))
    (testing "a menu or a modal that is open takes Escape first"
      (is (false? (tree/escape-ends-selection? (assoc base :menu-open? true))))
      (is (false? (tree/escape-ends-selection? (assoc base :modal-open? true))))
      (is (false? (tree/escape-ends-selection? (assoc base :default-prevented? true)))))
    (testing "no Row Selection, nothing to end, so Escape stays the page's"
      (is (false? (tree/escape-ends-selection? (assoc base :selected 0)))))
    (testing "other keys, Ctrl+A among them, are left alone"
      (is (false? (tree/escape-ends-selection? (assoc base :key "a"))))
      (is (false? (tree/escape-ends-selection? (assoc base :key " ")))))))
