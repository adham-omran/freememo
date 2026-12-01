(ns freememo.library-search-db-test
  "db/get-library-search-items against PostgreSQL: a match at any depth comes
   with its ancestors, page stubs never match, and another user's topics stay
   out. Every test skips when the database is down."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.db :as db]
            [freememo.knowledge-tree :as tree]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(def ^:private opts {:builder-fn rs/as-unqualified-maps})

(defn- create-user! []
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
          (str "library-search-test-" (random-uuid))
          (str (random-uuid) "@example.test")]
         opts)))

(defn- topic! [user-id kind title parent-id]
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO topics (user_id, kind, title, parent_id) VALUES (?, ?, ?, ?) RETURNING id"
          user-id kind title parent-id]
         opts)))

(deftest search-reaches-every-depth
  (if-not (db-up?)
    (println "SKIP library-search-db-test: database down")
    (let [user (create-user!)
          other (create-user!)
          root (topic! user "basic" "Law notes" nil)
          mid (topic! user "basic" "Chapter 2" root)
          deep (topic! user "basic" "Leading CASES" mid)
          leaf (topic! user "basic" "Unrelated" deep)
          pdf (topic! user "pdf" "Casebook" nil)
          page (topic! user "page" "cases page" pdf)
          extract (topic! user "basic" "two cases" page)
          _other-root (topic! user "basic" "Nothing here" nil)
          _foreign (topic! other "basic" "cases elsewhere" nil)
          rows (db/get-library-search-items user "cases")
          by-id (into {} (map (juxt :topics/id identity)) rows)]
      (testing "matches and their ancestors, and nothing else"
        (is (= #{root mid deep pdf page extract} (set (keys by-id)))))
      (testing "the match keeps the real child fact for the context menu"
        (is (true? (:has_children (by-id deep))))
        (is (false? (:has_children (by-id extract)))))
      (testing "the Library tree shows the deep match under open ancestors"
        (let [flat (tree/build-tree-rows rows {} "cases" "all" "all"
                     :document :asc {:mode :all :ids #{}})]
          (is (= [pdf extract root mid deep]
                 (mapv #(get-in % [:topic :topics/id]) flat)))
          (is (not (contains? (set (map #(get-in % [:topic :topics/id]) flat)) leaf))))))))
