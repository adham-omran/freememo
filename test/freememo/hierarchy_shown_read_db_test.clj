(ns freememo.hierarchy-shown-read-db-test
  "The Hierarchy Panel's shown-set read, against PostgreSQL.

   Oracle (D4): the rows from `build-hierarchy-rows*`, which reads only the
   shown topics, equal the rows from the old pipeline, `get-subtree` over the
   whole root plus `build-rows`. Bound (D1): the read returns the shown rows
   and the flattened page topics, not the root. Ownership (D13): an expanded
   id of another user's topic adds no row.

   Each test prints SKIP when no database answers, so the suite runs with
   `DB_PORT=1`. Run it with `DB_PORT=$(scripts/test-db)`."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.db :as db]
            [freememo.hierarchy-side-panel :as hsp]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(defmacro ^:private with-db
  "Run `body` in a transaction that rolls back, or print SKIP with no database."
  [test-name & body]
  `(if-not (db-up?)
     (println "SKIP" ~test-name ": no database")
     (jdbc/with-transaction [tx# db/ds {:rollback-only true}]
       (with-redefs [db/ds tx#] ~@body))))

(defn- one [sql & params]
  (jdbc/execute-one! db/ds (into [sql] params) {:builder-fn rs/as-unqualified-lower-maps}))

(defn- user! []
  (:id (one "INSERT INTO users(username) VALUES (?) RETURNING id" (str "hier-shown-" (random-uuid)))))

(defn- seed!
  "Insert `spec`, a seq of [key parent-key kind page-number], in order.
   Returns {key id}."
  [user-id spec]
  (reduce (fn [ids [k parent kind page]]
            (assoc ids k (:id (one "INSERT INTO topics(user_id, parent_id, kind, title, page_number)
                                    VALUES (?, ?, ?, ?, ?) RETURNING id"
                                   user-id (get ids parent) kind (name k) page))))
          {} spec))

(defn- stage! [user-id topic-id]
  (let [undo (:id (one "INSERT INTO undo_log(user_id, action_type, entity_type, entity_refs, snapshot)
                        VALUES (?, 'delete-document', 'document', '{}'::jsonb, '{}'::jsonb) RETURNING id"
                       user-id))]
    (one "UPDATE topics SET staged_delete_id = ? WHERE id = ?" undo topic-id)))

(defn- strip [rows]
  (mapv #(update % :topic dissoc :has_children) rows))

(defn- old-rows
  "The pipeline before the shown-set read: the whole root, then build-rows."
  [user-id open-id expanded]
  (let [root-id (db/get-root-topic-id open-id)
        items (db/get-subtree user-id root-id hsp/panel-topic-columns)
        root (first (filter #(= root-id (:topics/id %)) items))]
    (when root
      (hsp/build-rows root open-id (group-by :topics/parent_id items) expanded items))))

(defn- same-rows? [user-id open-id expanded]
  (let [old (old-rows user-id open-id expanded)
        new (hsp/build-hierarchy-rows* 0 user-id open-id expanded)]
    (is (seq old))
    (is (= old (strip new)))))

(def ^:private pdf-root
  [[:pdf nil "pdf"]
   [:p1 :pdf "page" 1] [:p3 :pdf "page" 3] [:p2 :pdf "page" 2]
   [:e1 :p1 "basic"] [:e2 :p1 "basic"] [:e3 :p2 "basic"]
   [:e1a :e1 "basic"] [:e3a :e3 "basic"]
   [:loose :pdf "basic"] [:loose-a :loose "basic"]])

(def ^:private nested-folder
  [[:d0 nil "dir"] [:d1 :d0 "dir"] [:d2 :d1 "dir"] [:leaf :d2 "basic"] [:leaf-a :leaf "basic"]
   [:s1 :d0 "dir"] [:s1a :s1 "basic"]])

(def ^:private deep-chain
  (into [[:c0 nil "supermemo"]]
        (mapcat (fn [i]
                  (let [c (keyword (str "c" i)) prev (keyword (str "c" (dec i)))
                        side (keyword (str "side" i)) side-a (keyword (str "side-a" i))]
                    [[c prev "basic"] [side prev "basic"] [side-a side "basic"]])))
        (range 1 11)))

(def ^:private two-roots
  [[:r1 nil "basic"] [:r1a :r1 "basic"] [:r1b :r1a "basic"]
   [:r2 nil "basic"] [:r2a :r2 "basic"] [:r2b :r2a "basic"]])

(deftest the-shown-read-gives-the-rows-of-the-whole-root
  (with-db "the-shown-read-gives-the-rows-of-the-whole-root"
    (let [u (user!)
          pdf (seed! u pdf-root)
          dir (seed! u nested-folder)
          deep (seed! u deep-chain)
          two (seed! u two-roots)]
      (testing "a PDF root, open on a page and then on an extract"
        (same-rows? u (:p2 pdf) #{})
        (same-rows? u (:e1 pdf) #{})
        (same-rows? u (:e1 pdf) #{(:loose pdf) (:e3 pdf)}))
      (testing "a nested folder three levels deep"
        (same-rows? u (:leaf dir) #{})
        (same-rows? u (:d1 dir) #{(:s1 dir)}))
      (testing "an expanded topic under a collapsed parent"
        (same-rows? u (:d0 dir) #{(:d2 dir)})
        (is (= #{(:d0 dir) (:d1 dir) (:s1 dir)}
               (set (map :topics/id (db/get-hierarchy-shown-topics u (:d0 dir) #{(:d2 dir)}
                                                                    hsp/panel-topic-columns))))))
      (testing "an open topic ten levels deep"
        (same-rows? u (:c10 deep) #{})
        (same-rows? u (:c10 deep) #{(:side3 deep)}))
      (testing "an expanded id from another root"
        (same-rows? u (:r1a two) #{(:r2a two)})
        (is (not-any? #{(:r2 two) (:r2a two) (:r2b two)}
                      (map :topics/id (db/get-hierarchy-shown-topics u (:r1a two) #{(:r2a two)}
                                                                      hsp/panel-topic-columns)))))
      (testing "a child staged for delete"
        (stage! u (:d1 dir))
        (stage! u (:e3a pdf))
        (same-rows? u (:d0 dir) #{(:d1 dir) (:d2 dir)})
        (same-rows? u (:e3 pdf) #{})
        (same-rows? u (:leaf dir) #{})))))

(deftest a-topic-with-no-root-gives-no-rows
  (with-db "a-topic-with-no-root-gives-no-rows"
    (let [u (user!)
          ids (seed! u [[:r nil "basic"] [:a :r "basic"]])]
      (stage! u (:r ids))
      (is (nil? (hsp/build-hierarchy-rows* 0 u (:a ids) #{})))
      (is (nil? (hsp/build-hierarchy-rows* 0 u -1 #{}))))))

(defn- seed-wide!
  "Insert `n` children under `parent-id` in one statement."
  [user-id parent-id n]
  (one "INSERT INTO topics(user_id, parent_id, kind, title)
        SELECT ?, ?, 'basic', 'wide ' || n FROM generate_series(1, ?) n"
       user-id parent-id n))

(deftest the-read-returns-the-shown-rows-not-the-root
  (with-db "the-read-returns-the-shown-rows-not-the-root"
    (let [u (user!)
          ids (seed! u (into [[:root nil "pdf"] [:wide :root "basic"] [:other :root "basic"]]
                             (concat
                               [[:c0 :root "basic"]]
                               (for [p (range 1 21)]
                                 [(keyword (str "p" p)) :root "page" p])
                               (for [p (range 1 21)]
                                 [(keyword (str "x" p)) (keyword (str "p" p)) "basic"])
                               (rest deep-chain))))
          _ (seed-wide! u (:wide ids) 1500)
          _ (seed-wide! u (:other ids) 1500)
          _ (seed-wide! u (:c5 ids) 500)
          root-size (count (db/get-subtree u (:root ids) [:id]))
          pages 20
          read-count (fn [open expanded]
                       (count (db/get-hierarchy-shown-topics u open expanded hsp/panel-topic-columns)))
          row-count (fn [open expanded] (count (hsp/build-hierarchy-rows* 0 u open expanded)))]
      (is (> root-size 3500))
      (testing "the open topic ten levels deep, the wide topics collapsed"
        (is (= (+ pages (row-count (:c10 ids) #{})) (read-count (:c10 ids) #{})))
        (is (< (read-count (:c10 ids) #{}) 600)))
      (testing "one wide topic expanded"
        (is (= (+ pages (row-count (:c10 ids) #{(:wide ids)}))
               (read-count (:c10 ids) #{(:wide ids)})))
        (is (< (read-count (:c10 ids) #{(:wide ids)}) 2100))))))

(deftest another-users-topic-adds-no-row
  (with-db "another-users-topic-adds-no-row"
    (let [u (user!)
          v (user!)
          mine (seed! u [[:r nil "basic"] [:a :r "basic"] [:b :r "basic"]])
          theirs (seed! v [[:r nil "basic"] [:a :r "basic"] [:a1 :a "basic"]])
          ;; Another user's topic placed inside this user's tree, with a child.
          inside (seed! v [[:x nil "basic"]])
          _ (one "UPDATE topics SET parent_id = ? WHERE id = ?" (:b mine) (:x inside))
          _ (seed-wide! v (:x inside) 3)
          base (hsp/build-hierarchy-rows* 0 u (:a mine) #{})]
      (testing "an expanded id in another user's root"
        (is (= base (hsp/build-hierarchy-rows* 0 u (:a mine) #{(:a theirs) (:r theirs)}))))
      (testing "an expanded id of another user's topic inside this tree"
        (let [b-open (hsp/build-hierarchy-rows* 0 u (:a mine) #{(:b mine)})]
          (is (= b-open (hsp/build-hierarchy-rows* 0 u (:a mine) #{(:b mine) (:x inside)})))
          (is (= (count base) (count b-open)))
          (is (not-any? #{(:x inside)} (map (comp :topics/id :topic) b-open)))
          (is (= [false] (keep #(when (= (:b mine) (:topics/id (:topic %))) (:has-children %))
                               base))
              "the other user's child gives :b no arrow")))
      (testing "another user's open topic gives no rows"
        (is (nil? (hsp/build-hierarchy-rows* 0 u (:a theirs) #{})))))))

(defn- card!
  "A Basic card on `topic-id` under `root-id`, made `created` (a timestamp
   string). Returns its id."
  [topic-id root-id question created]
  (:id (one "INSERT INTO flashcards(kind, question, answer, topic_id, root_topic_id, created_at)
             VALUES ('basic', ?, 'a', ?, ?, ?::timestamp) RETURNING id"
            question topic-id root-id created)))

(deftest with-cards-the-read-gives-the-cards-of-open-topics-only
  ;; Cards in Hierarchy (plans/supermemo-like-view-of-cards.md D10, D22).
  (with-db "with-cards-the-read-gives-the-cards-of-open-topics-only"
    (let [u (user!)
          other (user!)
          ids (seed! u [[:r nil "basic"] [:a :r "basic"] [:b :r "basic"] [:b1 :b "basic"]])
          pdf (seed! u [[:pdf nil "pdf"] [:p1 :pdf "page" 1] [:e1 :p1 "basic"]])
          theirs (seed! other [[:x nil "basic"]])
          new-a (card! (:a ids) (:r ids) "<p>newer</p>" "2026-12-02")
          old-a (card! (:a ids) (:r ids) "<p>older</p>" "2026-12-01")
          b1-card (card! (:b1 ids) (:r ids) "deep" "2026-12-01")
          page-card (card! (:p1 pdf) (:pdf pdf) "on a page" "2026-12-01")
          _ (card! (:x theirs) (:x theirs) "not yours" "2026-12-01")
          read (fn [user open expanded]
                 (into {} (map (juxt :topics/id identity))
                       (db/get-hierarchy-shown-topics user open expanded hsp/panel-topic-columns true)))]
      (testing "an open topic lists its cards oldest first, by created time"
        (let [by-id (read u (:a ids) #{})]
          (is (= [old-a new-a] (mapv :flashcards/id (:cards (by-id (:a ids))))))
          (is (= "<p>older</p>" (:label_src (first (:cards (by-id (:a ids)))))))
          (testing "and only what a row needs"
            (is (not-any? #(contains? % :flashcards/question) (:cards (by-id (:a ids))))))))
      (testing "a topic that is not open has the fact, not the cards"
        (let [by-id (read u (:a ids) #{})]
          (is (true? (:has_cards (by-id (:a ids)))))
          (is (false? (:has_cards (by-id (:b ids)))))
          (is (nil? (:cards (by-id (:b ids)))))
          (is (nil? (by-id (:b1 ids))))))
      (testing "expanding a topic reads its cards"
        (let [by-id (read u (:a ids) #{(:b ids) (:b1 ids)})]
          (is (= [b1-card] (mapv :flashcards/id (:cards (by-id (:b1 ids))))))))
      (testing "a page's cards come on the page row, and build-rows lists them under the root"
        (is (= [page-card] (mapv :flashcards/id (:cards ((read u (:e1 pdf) #{}) (:p1 pdf))))))
        (let [rows (hsp/build-hierarchy-rows* 0 u (:e1 pdf) #{} true)]
          (is (= [[0 nil] [1 nil] [1 [:card page-card]]]
                 (mapv (juxt :depth :card-key) rows)))))
      (testing "nothing of another account"
        (is (empty? (read u (:x theirs) #{})))
        (is (every? #(empty? (:cards %)) (vals (read other (:a ids) #{(:b ids)})))))
      (testing "without the flag, no card part"
        (is (not-any? #(or (contains? % :cards) (contains? % :has_cards))
                      (db/get-hierarchy-shown-topics u (:a ids) #{} hsp/panel-topic-columns)))))))
