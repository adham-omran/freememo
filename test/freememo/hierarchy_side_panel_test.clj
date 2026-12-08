(ns freememo.hierarchy-side-panel-test
  "The viewer's hierarchy panel once read the whole root on every topic open
   and every expand click. With `t.*`, that read loaded every topic's `content`
   and `content_text`. On a 59,000-topic SuperMemo root, the container passed its
   3 GiB limit and the kernel killed the JVM (502s on 2026-10-31).

   These tests keep the read narrow, and keep the narrow list complete. The
   shown-set read is checked in hierarchy_shown_set_test (no database) and
   hierarchy_shown_read_db_test. They
   also check the drag range, the [k, k+n) pair that replaced the dragged
   subtree's id set."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]
            [freememo.db :as db]
            [freememo.hierarchy-side-panel :as hsp]
            [freememo.tree-dnd :as tree-dnd]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(deftest the-subtree-read-names-its-columns
  (let [!columns (atom ::not-called)
        !old-reads (atom [])]
    (with-redefs [db/get-hierarchy-shown-topics (fn [_ _ _ columns & _] (reset! !columns columns) [])
                  db/get-root-topic-id (fn [& _] (swap! !old-reads conj :get-root-topic-id) 1)
                  db/get-topic (fn [& _] (swap! !old-reads conj :get-topic) nil)
                  db/get-subtree (fn [& _] (swap! !old-reads conj :get-subtree) [])]
      (hsp/build-hierarchy-rows* 0 7 1 #{}))
    (testing "the panel passes a column list, so the query is not t.*"
      (is (seq @!columns)))
    (testing "the list holds no content column"
      (is (empty? (set/intersection (set @!columns) #{:content :content_text}))))
    (testing "the panel reads only the shown topics, not the whole root"
      (is (= [] @!old-reads)))))

(deftest every-topic-key-the-panel-reads-is-selected
  ;; A key read in the panel but missing from the list is nil on every row,
  ;; with no error. No content key appears in the panel.
  (let [src (slurp "src/freememo/hierarchy_side_panel.cljc")
        read-keys (->> (re-seq #":topics/([a-z_]+)" src)
                       (map (comp keyword second))
                       set)]
    (is (= #{}
           (set/difference read-keys
                           (set hsp/panel-topic-columns)
                           #{:content :content_text})))))

(deftest the-columns-exist-in-the-schema
  (if-not (db-up?)
    (println "SKIP the-columns-exist-in-the-schema: no database")
    (is (= [] (db/get-hierarchy-shown-topics -1 -1 #{} hsp/panel-topic-columns)))))

(deftest current-index-finds-the-open-topic
  ;; reveal-current! scrolls to this index after a topic opens. A click on a
  ;; row opened that topic and the old reset key sent the panel to the top.
  (let [row (fn [id current?] {:topic {:topics/id id} :current? current?})]
    (testing "the display order of the current row"
      (is (= 2 (hsp/current-index [(row 1 false) (row 2 false) (row 3 true)]))))
    (testing "nil when no row is current, as for a flattened PDF page"
      (is (nil? (hsp/current-index [(row 1 false) (row 2 false)]))))))

(deftest drag-range-holds-the-dragged-row-and-its-shown-descendants
  ;; A drag greys out these rows. Only the pair crosses to the browser, not
  ;; the id set of the dragged subtree (about 59,000 ids for a SuperMemo root).
  ;;   0 root        depth 0
  ;;   1   a         depth 1
  ;;   2     a1      depth 2
  ;;   3       a1x   depth 3
  ;;   4     a2      depth 2
  ;;   5   b         depth 1
  ;;   6     b1      depth 2
  (let [rows (mapv (fn [[id depth]] {:depth depth :topic {:topics/id id}})
               [[10 0] [11 1] [12 2] [13 3] [14 2] [15 1] [16 2]])
        empty-range? (fn [[lo hi]] (= lo hi))]
    (testing "a leaf is a range of one row"
      (is (= [4 5] (tree-dnd/drag-range rows 14))))
    (testing "a topic's run ends at the next row of equal or smaller depth"
      (is (= [1 5] (tree-dnd/drag-range rows 11)))
      (is (= [2 4] (tree-dnd/drag-range rows 12))))
    (testing "the root holds every row"
      (is (= [0 7] (tree-dnd/drag-range rows 10))))
    (testing "the last row"
      (is (= [6 7] (tree-dnd/drag-range rows 16)))
      (is (= [5 7] (tree-dnd/drag-range rows 15))))
    (testing "a dragged id that is not a row gives an empty range"
      (is (empty-range? (tree-dnd/drag-range rows 99))))
    (testing "no drag gives an empty range"
      (is (empty-range? (tree-dnd/drag-range rows nil)))
      (is (empty-range? (tree-dnd/drag-range nil nil))))
    (testing "a row is forbidden only inside the range"
      (is (= [false true true true true false false]
             (mapv #(tree-dnd/in-range? (tree-dnd/drag-range rows 11) %) (range 7)))))))
