(ns freememo.question-root-order-db-test
  "The order of the roots of a question map against PostgreSQL. A synced id is
   not a time (.claude/rules/synced-ids.md), so each reader takes the roots by
   the time that a peer made them."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.db :as db]
            [freememo.document-ref :as docref]
            [freememo.question-map :as qm]
            [freememo.synced-row :refer [desktop-id insert-synced!]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import [org.postgresql.util PGobject]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(def ^:private day (* 24 60))

(defn- insert-id! [sql & params]
  (:id (jdbc/execute-one! db/ds (into [(str sql " RETURNING id")] params)
         {:builder-fn rs/as-unqualified-maps})))

(defn- with-map
  "Call `f` with a new user's file that has an empty question map, then delete
   the user. `f` gets {:user-id :file :ref :map-id}."
  [f]
  (let [tag (str "root-order-" (random-uuid))
        user-id (insert-id! "INSERT INTO users (username, email) VALUES (?, ?)"
                  tag (str tag "@example.test"))]
    (try
      (let [topic! (fn [kind parent-id path]
                     (insert-id! "INSERT INTO topics (user_id, kind, title, parent_id, repo_path)
                                  VALUES (?, ?, ?, ?, ?)"
                       user-id kind kind parent-id path))
            repo (topic! "repo" nil nil)
            file (topic! "code" (topic! "commit" repo "") "a.md")]
        (f {:user-id user-id :file file :ref (docref/for-topic user-id file)
            :map-id (db/ensure-question-map! user-id repo "a.md")}))
      (finally (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id])))))

(defn- insert-root!
  "A root that a peer made `minutes-ago`. A nil `id` takes the server's next id.
   Returns the id."
  [map-id id label minutes-ago & {:as columns}]
  (insert-synced! "question_roots"
    (cond-> (merge {:map_id map-id :label label :in_document true} columns)
      id (assoc :id id))
    minutes-ago 0))

(defn- pane-labels [{:keys [user-id ref]}]
  (mapv :label (:roots (qm/map-card user-id ref))))

(deftest ^:db the-oldest-root-comes-first
  (if-not (db-up?)
    (println "SKIP the-oldest-root-comes-first — no database")
    (do (db/setup-schema)
        (testing "a desktop made the older root, so it has the larger id"
          (with-map
            (fn [{:keys [user-id map-id] :as m}]
              (insert-root! map-id (desktop-id) "Older" (* 30 day))
              (insert-root! map-id nil "Newer" 10)
              (is (= ["Older" "Newer"] (pane-labels m)))
              (testing "and \"I know this\" moves next to it"
                (let [current (insert-root! map-id nil "Current" 5 :status "next")
                      entity (db/ensure-question-root-entity! user-id current)]
                  (is (db/mark-root-known! user-id current entity nil))
                  (is (= [["Current" "known"] ["Older" "next"] ["Newer" "open"]]
                        (mapv (juxt :label :state)
                          (:roots (qm/map-card user-id (:ref m))))))))))))))

(defn- citation [quote]
  (doto (PGobject.)
    (.setType "jsonb")
    (.setValue (str "[{\"quote\": \"" quote "\", \"anchor\": \"a\"}]"))))

(deftest ^:db idea-material-follows-the-map
  (if-not (db-up?)
    (println "SKIP idea-material-follows-the-map — no database")
    (do (db/setup-schema)
        (testing "two roots of one idea give their quotes in the order of the pane"
          (with-map
            (fn [{:keys [user-id map-id file] :as m}]
              (let [entity (first (db/insert-kg-entities! user-id ["Ports"]))]
                (insert-root! map-id (desktop-id) "Older" (* 30 day)
                  :entity_id entity :citations (citation "Older quote"))
                (insert-root! map-id nil "Newer" 10
                  :entity_id entity :citations (citation "Newer quote"))
                (db/create-question-pin! user-id map-id {:snapshot-topic-id file :quote "Pin quote"})
                (db/apply-question-map-plan! user-id map-id
                  {:new-roots [] :pin-roots {1 "Newer"} :learned #{} :next nil})
                (is (= ["Older" "Newer"] (pane-labels m)))
                (is (= ["Older quote" "Newer quote" "Pin quote"]
                      (:quotes (db/idea-material user-id entity)))))))))))
