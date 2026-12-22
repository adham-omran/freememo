(ns freememo.kg-dedup-keeper-db-test
  "Which fact of a duplicate pair the sweep keeps, against PostgreSQL. A synced
   id is not a time (.claude/rules/synced-ids.md), so the sweep keeps the fact
   that a peer made first."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.db :as db]
            [freememo.kg-dedup :as kg-dedup]
            [freememo.synced-row :refer [desktop-id insert-synced!]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(def ^:private opts {:builder-fn rs/as-unqualified-maps})

(def ^:private day (* 24 60))

(defn- with-document
  "Call `f` with a new user and a document of that user. Then delete the user and
   all that belongs to it."
  [f]
  (let [tag (str "kg-keeper-" (random-uuid))
        user-id (:id (jdbc/execute-one! db/ds
                       ["INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
                        tag (str tag "@example.test")] opts))]
    (try
      (f {:user-id user-id
          :doc-id (:id (jdbc/execute-one! db/ds
                         ["INSERT INTO topics (user_id, kind, title) VALUES (?, 'basic', 'Fevers') RETURNING id"
                          user-id] opts))
          :predicate-id (:id (db/get-or-create-kg-predicate! user-id "causes" "causes"))
          :entities (db/get-or-create-kg-entities! user-id ["malaria" "fever"])})
      (finally (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id])))))

(defn- insert-fact!
  "The fact `malaria causes fever`, that a peer made `minutes-ago`. `object` is
   :entity or :literal, the two ways to store one text, because the unique
   indexes refuse the same way twice. A nil `id` takes the server's next id.
   Returns the id."
  [{:keys [user-id doc-id predicate-id entities]} object id minutes-ago]
  (insert-synced! "kg_facts"
    (cond-> {:user_id user-id :graph_topic_id doc-id :status "approved"
             :subject_entity_id (get entities "malaria") :predicate_id predicate-id}
      (= object :entity) (assoc :object_entity_id (get entities "fever"))
      (= object :literal) (assoc :object_literal "fever")
      id (assoc :id id))
    minutes-ago 0))

(defn- fact-ids [{:keys [user-id doc-id]} status]
  (mapv :id (jdbc/execute! db/ds
              ["SELECT id FROM kg_facts WHERE user_id = ? AND graph_topic_id = ? AND status = ?"
               user-id doc-id status] opts)))

(deftest ^:db the-sweep-keeps-the-earlier-fact
  (if-not (db-up?)
    (println "SKIP the-sweep-keeps-the-earlier-fact — no database")
    (do (db/setup-schema)
        (testing "a desktop made the earlier fact, so it has the larger id"
          (with-document
            (fn [{:keys [user-id doc-id] :as doc}]
              (let [earlier (insert-fact! doc :entity (desktop-id) (* 30 day))
                    later (insert-fact! doc :literal nil 10)]
                (is (= 1 (:marked (kg-dedup/sweep-document! user-id doc-id))))
                (is (= [earlier] (fact-ids doc "approved")))
                (is (= [later] (fact-ids doc "duplicate"))))))))))

(defn- pairs
  "The [keep dup] ids of each candidate pair. `new-ids` is nil for the sweep of
   the full document."
  [{:keys [user-id doc-id]} new-ids]
  (mapv (juxt :keep_id :dup_id)
    (db/kg-duplicate-candidate-pairs user-id doc-id new-ids 100 db/sweep-statuses)))

(deftest ^:db the-automatic-sweep-compares-each-new-fact-with-each-old-one
  (if-not (db-up?)
    (println "SKIP the-automatic-sweep-compares-each-new-fact-with-each-old-one — no database")
    (do (db/setup-schema)
        (testing "the new fact is the later one, with the smaller id"
          (with-document
            (fn [doc]
              (let [old-fact (insert-fact! doc :entity (desktop-id) (* 30 day))
                    new-fact (insert-fact! doc :literal nil 10)]
                (is (= [[old-fact new-fact]] (pairs doc [new-fact])))))))
        (testing "a sync brought a later fact before the sweep of the run started"
          (with-document
            (fn [doc]
              (let [new-fact (insert-fact! doc :entity nil 10)
                    synced-fact (insert-fact! doc :literal (desktop-id) 5)]
                (is (= [[new-fact synced-fact]] (pairs doc [new-fact])))))))
        (testing "two facts of one run are not compared"
          (with-document
            (fn [doc]
              (let [run [(insert-fact! doc :entity nil 10) (insert-fact! doc :literal nil 10)]]
                (is (= [] (pairs doc run))))))))))

(deftest ^:db each-pair-appears-once
  (if-not (db-up?)
    (println "SKIP each-pair-appears-once — no database")
    (do (db/setup-schema)
        (testing "facts of one time go by id, and a fact with no time is the earliest"
          (with-document
            (fn [{:keys [entities] :as doc}]
              (let [entity (insert-fact! doc :entity (desktop-id) (* 2 day))
                    literal (insert-fact! doc :literal nil (* 2 day))
                    other (insert-fact! (assoc-in doc [:entities "malaria"] (get entities "fever"))
                            :literal nil 10)]
                (jdbc/execute! db/ds
                  ["UPDATE kg_facts SET created_at = '2026-01-01' WHERE id IN (?, ?)" entity literal])
                (is (= #{[literal entity] [literal other] [entity other]} (set (pairs doc nil))))
                (is (= 3 (count (pairs doc nil))))
                (jdbc/with-transaction [tx db/ds]
                  ;; A row that is older than sync has the default `mtime`.
                  (jdbc/execute! tx ["SELECT set_config('freememo.sync_apply', 'on', true)"])
                  (jdbc/execute! tx ["UPDATE kg_facts SET created_at = NULL, mtime = 'epoch' WHERE id = ?" other]))
                (is (= #{[other literal] [other entity] [literal entity]} (set (pairs doc nil))))
                (is (= 3 (count (pairs doc nil)))))))))))
