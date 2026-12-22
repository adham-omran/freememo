(ns freememo.assistant-repo-reference-db-test
  "The query behind the assistant's @ picker for repo files. Skips with the
   database down."
  (:require [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.db :as db]
            [freememo.synced-row :refer [desktop-id insert-synced!]]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(defn- insert-user! []
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO users (username) VALUES (?) RETURNING id"
          (str "assistant-repo-ref-test-" (System/nanoTime))]
         {:builder-fn rs/as-unqualified-maps})))

(defn- insert-topic! [user-id kind title parent-id repo-path]
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO topics (user_id, kind, title, parent_id, repo_path)
           VALUES (?, ?, ?, ?, ?) RETURNING id"
          user-id kind title parent-id repo-path]
         {:builder-fn rs/as-unqualified-maps})))

(defn- insert-source! [topic-id source]
  (jdbc/execute-one! db/ds
    ["INSERT INTO topic_code (topic_id, source, byte_size, lang) VALUES (?, ?, ?, ?)"
     topic-id source (count source) "markdown"]))

(defn- repo!
  "A repository with an older and a newer commit. Post: the ids by name."
  [user-id title]
  (let [repo (insert-topic! user-id "repo" title nil nil)
        old-commit (insert-topic! user-id "commit" "aaaaaaa" repo "")
        old-file (insert-topic! user-id "code" "a.md" old-commit "docs/a.md")
        new-commit (insert-topic! user-id "commit" "bbbbbbb" repo "")
        docs (insert-topic! user-id "dir" "docs" new-commit "docs")
        new-file (insert-topic! user-id "code" "a.md" docs "docs/a.md")
        readme (insert-topic! user-id "code" "README.md" new-commit "README.md")
        _empty-leaf (insert-topic! user-id "code" "logo.png" new-commit "logo.png")]
    (doseq [id [old-file new-file readme]]
      (insert-source! id "# A"))
    {:new-file new-file :readme readme}))

(deftest the-picker-reads-only-the-newest-commit-of-the-users-repositories
  (if-not (db-up?)
    (is true "PostgreSQL is unavailable; integration assertion skipped")
    (let [user-id (insert-user!)
          other-id (insert-user!)]
      (try
        (let [{:keys [new-file readme]} (repo! user-id "adham/atlas")
              _ (repo! other-id "other/atlas")]
          (testing "the older commit's copy of a path is not offered"
            (is (= [{:id new-file :label "adham/atlas/docs/a.md"}]
                  (db/get-referenceable-repo-files user-id "a.md" 50))))
          (testing "the repository title matches; a shallower path comes first;
                    an empty leaf never comes"
            (is (= [readme new-file]
                  (map :id (db/get-referenceable-repo-files user-id "atlas" 50)))))
          (testing "the limit bounds the list"
            (is (= [readme]
                  (map :id (db/get-referenceable-repo-files user-id "atlas" 1)))))
          (testing "another user's repository never matches"
            (is (= [] (db/get-referenceable-repo-files user-id "other/" 50)))))
        (finally
          (jdbc/execute! db/ds ["DELETE FROM topics WHERE user_id IN (?, ?)" user-id other-id])
          (jdbc/execute! db/ds ["DELETE FROM users WHERE id IN (?, ?)" user-id other-id]))))))

(def ^:private day (* 24 60))

(defn- with-user
  "Call `f` with the id of a new user, then delete the user and the topics."
  [f]
  (let [user-id (insert-user!)]
    (try (f user-id)
      (finally
        (jdbc/execute! db/ds ["DELETE FROM topics WHERE user_id = ?" user-id])
        (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" user-id])))))

(defn- insert-commit!
  "A commit of `repo-id` with the file a.md, that a peer imported `minutes-ago`.
   A nil `id` takes the server's next id. Returns the id of the file."
  [user-id repo-id id minutes-ago]
  (let [commit-id (insert-synced! "topics"
                    (cond-> {:user_id user-id :kind "commit" :title "aaaaaaa" :parent_id repo-id
                             :repo_path ""}
                      id (assoc :id id))
                    minutes-ago 0)
        file-id (insert-topic! user-id "code" "a.md" commit-id "a.md")]
    (insert-source! file-id "# A")
    file-id))

(deftest ^:db the-newest-commit-is-the-one-imported-last
  (if-not (db-up?)
    (println "SKIP the-newest-commit-is-the-one-imported-last — no database")
    (do (db/setup-schema)
        (testing "a desktop imported the older commit, so it has the larger id"
          (with-user
            (fn [user-id]
              (let [repo-id (insert-topic! user-id "repo" "adham/atlas" nil nil)
                    _old-file (insert-commit! user-id repo-id (desktop-id) (* 30 day))
                    new-file (insert-commit! user-id repo-id nil 10)]
                (is (= [new-file]
                      (map :id (db/get-referenceable-repo-files user-id "a.md" 50)))))))))))

(deftest ^:db the-files-of-the-newest-repository-come-first
  (if-not (db-up?)
    (println "SKIP the-files-of-the-newest-repository-come-first — no database")
    (do (db/setup-schema)
        (testing "a desktop imported the older repository, so it has the larger id"
          (with-user
            (fn [user-id]
              (let [repo {:user_id user-id :kind "repo"}
                    old-repo (insert-synced! "topics"
                               (assoc repo :id (desktop-id) :title "adham/old") (* 30 day) 0)
                    new-repo (insert-synced! "topics" (assoc repo :title "adham/new") (* 2 day) 0)
                    ;; The older repository has the newer commit, so only the
                    ;; time of the repository can put it last.
                    new-file (insert-commit! user-id new-repo nil day)
                    old-file (insert-commit! user-id old-repo nil 10)]
                (is (= [new-file old-file]
                      (map :id (db/get-referenceable-repo-files user-id "a.md" 50)))))))))))
