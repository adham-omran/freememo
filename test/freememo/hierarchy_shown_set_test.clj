(ns freememo.hierarchy-shown-set-test
  "The Hierarchy Panel reads only the topics it shows (D1). `build-rows` over
   that shown set must give the rows it gives over the whole Source Document
   (D4). This suite needs no database. It models the shown-set read in
   Clojure, by the open rule of `db/get-hierarchy-shown-topics`, and compares
   the two `build-rows` results."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.hierarchy-side-panel :as hsp]))

(def ^:private pdf-like #{"pdf" "epub" "web" "wikipedia"})

(defn- topic
  ([id parent kind] (topic id parent kind nil))
  ([id parent kind page]
   {:topics/id id :topics/parent_id parent :topics/kind kind
    :topics/title (str "t" id) :topics/page_number page :topics/status "active"}))

(defn- sorted
  "Today's read order: parent_id (nulls first), page_number (nulls last), id."
  [topics]
  (sort-by (juxt #(some? (:topics/parent_id %)) #(or (:topics/parent_id %) 0)
                 #(nil? (:topics/page_number %)) #(or (:topics/page_number %) 0)
                 :topics/id)
           topics))

(defn- children-of [topics id]
  (filter #(= id (:topics/parent_id %)) topics))

(defn- root-of [by-id id]
  (loop [id id]
    (when-let [t (by-id id)]
      (if-let [p (:topics/parent_id t)] (recur p) t))))

(defn- subtree
  "The old read: the root and every descendant."
  [topics root-id]
  (let [by-id (into {} (map (juxt :topics/id identity)) topics)]
    (sorted (filter #(= root-id (:topics/id (root-of by-id (:topics/id %)))) topics))))

(defn- shown-set
  "A model of the new read: walk down from the root, and read a topic's
   children only when the topic is open. Each topic carries has_children."
  [topics open-id expanded]
  (let [by-id (into {} (map (juxt :topics/id identity)) topics)
        root (root-of by-id open-id)
        path (set (take-while some? (iterate #(:topics/parent_id (by-id %)) open-id)))
        open? (fn [t] (or (= t root)
                          (contains? path (:topics/id t))
                          (contains? expanded (:topics/id t))
                          (and (= "page" (:topics/kind t))
                               (= (:topics/id root) (:topics/parent_id t))
                               (pdf-like (:topics/kind root)))))
        walk (fn walk [t]
               (cons t (when (open? t) (mapcat walk (children-of topics (:topics/id t))))))]
    (->> (walk root)
         (map #(assoc % :has_children (boolean (seq (children-of topics (:topics/id %))))))
         sorted)))

(defn- strip [rows]
  (mapv #(update % :topic dissoc :has_children) rows))

(defn- rows-over [items open-id expanded]
  (let [root (first (filter #(nil? (:topics/parent_id %)) items))]
    (hsp/build-rows root open-id (group-by :topics/parent_id items) expanded items)))

(defn- same-rows? [topics open-id expanded]
  (let [root-id (:topics/id (root-of (into {} (map (juxt :topics/id identity)) topics) open-id))
        old (rows-over (subtree topics root-id) open-id expanded)
        new (rows-over (shown-set topics open-id expanded) open-id expanded)]
    (is (seq old))
    (is (= old (strip new)))))

;; A PDF root (1) with three pages. Extracts 5 and 6 sit on page 2, 7 on page
;; 3. Extract 5 has a child 8, extract 7 a child 10. 9 is a plain child of the
;; root, with a child 11.
(def pdf-root
  [(topic 1 nil "pdf")
   (topic 2 1 "page" 1) (topic 3 1 "page" 2) (topic 4 1 "page" 3)
   (topic 5 2 "basic") (topic 6 2 "basic") (topic 7 3 "basic")
   (topic 8 5 "basic") (topic 10 7 "basic")
   (topic 9 1 "basic") (topic 11 9 "basic")])

;; A folder three levels deep: 20 > 21 > 22 > 23, with a sibling 24 > 25.
(def nested-folder
  [(topic 20 nil "dir") (topic 21 20 "dir") (topic 22 21 "dir") (topic 23 22 "basic")
   (topic 24 20 "dir") (topic 25 24 "basic") (topic 26 23 "basic")])

;; A chain 40 > 41 > ... > 50, ten levels below the root. Each level also has
;; a leaf sibling with a child, collapsed.
(def deep-chain
  (into [(topic 40 nil "supermemo")]
        (mapcat (fn [i]
                  [(topic (+ 40 i) (+ 39 i) "basic")
                   (topic (+ 100 i) (+ 39 i) "basic")
                   (topic (+ 200 i) (+ 100 i) "basic")]))
        (range 1 11)))

;; Two roots: 60 > 61 > 62 and 70 > 71 > 72.
(def two-roots
  [(topic 60 nil "basic") (topic 61 60 "basic") (topic 62 61 "basic")
   (topic 70 nil "basic") (topic 71 70 "basic") (topic 72 71 "basic")])

(deftest a-collapsed-topic-keeps-its-arrow-from-has-children
  ;; 21 is collapsed. Its children are not read, so only has_children tells
  ;; the panel to draw an arrow.
  (let [rows (rows-over (shown-set nested-folder 20 #{}) 20 #{})]
    (is (= [[20 true] [21 true] [24 true]]
           (mapv (juxt (comp :topics/id :topic) :has-children) rows)))))

(deftest the-shown-set-gives-the-rows-of-the-whole-root
  (testing "a PDF root, open on a page and then on an extract"
    (same-rows? pdf-root 3 #{})
    (same-rows? pdf-root 5 #{})
    (same-rows? pdf-root 5 #{9 7}))
  (testing "a folder three levels deep"
    (same-rows? nested-folder 23 #{})
    (same-rows? nested-folder 21 #{24}))
  (testing "an expanded topic under a collapsed parent"
    (same-rows? nested-folder 20 #{22})
    (is (= #{20 21 24} (set (map :topics/id (shown-set nested-folder 20 #{22}))))))
  (testing "an open topic ten levels deep"
    (same-rows? deep-chain 50 #{})
    (same-rows? deep-chain 50 #{103}))
  (testing "an expanded id from another root"
    (same-rows? two-roots 61 #{71})
    (is (= #{60 61 62} (set (map :topics/id (shown-set two-roots 61 #{71})))))))

(defn- random-forest
  "A seeded random forest: roots of several kinds, page topics under PDF-like
   roots, and topics nested a few levels."
  [^java.util.Random rnd n]
  (let [kinds ["basic" "dir" "pdf" "epub" "web" "supermemo"]]
    (loop [i 1 acc []]
      (if (> i n)
        acc
        (let [parent (when (and (seq acc) (pos? (.nextInt rnd 6)))
                       (:topics/id (nth acc (.nextInt rnd (count acc)))))
              pk (some #(when (= parent (:topics/id %)) (:topics/kind %)) acc)
              page? (and (pdf-like pk) (.nextBoolean rnd))]
          (recur (inc i)
                 (conj acc (if page?
                             (topic i parent "page" (.nextInt rnd 20))
                             (topic i parent (if parent "basic" (nth kinds (.nextInt rnd (count kinds)))))))))))))

(deftest the-shown-set-matches-on-random-trees
  (let [rnd (java.util.Random. 42)]
    (dotimes [_ 300]
      (let [topics (random-forest rnd (+ 5 (.nextInt rnd 60)))
            ids (mapv :topics/id topics)
            pick #(nth ids (.nextInt rnd (count ids)))
            open-id (pick)
            expanded (set (repeatedly (.nextInt rnd 8) pick))]
        (same-rows? topics open-id expanded)))))
