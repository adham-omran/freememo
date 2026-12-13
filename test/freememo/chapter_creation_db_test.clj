(ns freememo.chapter-creation-db-test
  (:require [clojure.test :refer [deftest is]]
            [freememo.db :as db]
            [freememo.schedule :as schedule]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- one [sql & args]
  (jdbc/execute-one! db/ds (into [sql] args) {:builder-fn rs/as-unqualified-maps}))

(defn- new-user []
  (:id (one "INSERT INTO users(username) VALUES (?) RETURNING id" (str (random-uuid)))))

(defn- with-book [test!]
  (when (try (one "SELECT 1") (catch Exception _ nil))
    (db/setup-schema)
    (let [user (new-user) other (new-user)]
      (try
        (let [root (:id (one "INSERT INTO topics(user_id,kind,title,priority,interval_days,a_factor)
                              VALUES (?,'pdf','Book',17,42,3) RETURNING id" user))
              today (java.time.LocalDate/now)
              finish (str (.plusDays today 2))]
          (one "INSERT INTO topic_files(topic_id,file_data,mime_type) VALUES (?,?,'application/pdf')"
            root (.getBytes "%PDF-a"))
          (one "INSERT INTO topics(user_id,parent_id,kind,title,page_number,status)
                SELECT ?,?,'page','Page',n,CASE WHEN n=1 THEN 'done' ELSE 'active' END
                FROM generate_series(1,4) n" user root)
          (test! user other
            {:root root :source-version (:source-version (schedule/chapter-inventory user root))
             :confirmation-id (str (random-uuid)) :finish finish
             :chapters [{:title "Alpha" :start 1 :end 2 :daily-capacity 30
                         :deadline (str today) :first-learn (str today)}
                        {:title "Beta" :start 3 :end 4 :daily-capacity 20
                         :deadline finish :first-learn (str (.plusDays today 1))}]}))
        (finally
          (one "DELETE FROM topics WHERE user_id=?" user)
          (one "DELETE FROM users WHERE id IN (?,?)" user other))))))

(deftest simultaneous-submissions-create-one-independent-pair
  (with-book
    (fn [user other request]
      (let [start (promise)
            submit #(future @start (schedule/create-chapters! user request))
            a (submit) b (submit)]
        (deliver start true)
        (let [{:keys [ok created undo-id] :as receipt} @a
              [x y] created
              plans (schedule/list-schedules nil user)]
          (is ok)
          (is (= receipt @b (schedule/create-chapters! user request)))
          (is (= created (mapv :id plans)))
          (is (= created (:entity_refs (db/get-undo-entry undo-id))))
          (is (= [["Alpha" 1 2 30] ["Beta" 3 4 20]]
                (mapv (juxt :chapter-name :first-page :last-page :capacity) plans)))
          (is (= (mapv :deadline (:chapters request)) (mapv :target-date plans)))
          (is (= #{1} (:covered (schedule/chapter-inventory user (:root request)))))
          (is (= [1 0] (mapv :start-known plans)))
          (is (= [1 0] (mapv :start-covered plans)))
          (doseq [[id row] (map vector [x y] (:chapters request))]
            (is (= {:item [:chapter id] :priority 17.0 :interval-days 1.0 :a-factor 2.0
                    :due (:first-learn row) :last-review nil}
                  (schedule/chapter-state user id)))
            (is (nil? (schedule/chapter-state other id))))
          (doseq [changed [(assoc request :confirmation-id (str (random-uuid)))
                           (assoc-in request [:chapters 0 :title] "Changed")]]
            (is (false? (:ok (schedule/create-chapters! user changed)))))
          (is (false? (:ok (schedule/create-chapters! other request)))))))))

(deftest recheck-the-source-before-writing
  (with-book
    (fn [user other {:keys [root] :as request}]
      (is (false? (:ok (schedule/create-chapters! other request))))
      (one "UPDATE topic_files SET file_data=? WHERE topic_id=?" (.getBytes "%PDF-b") root)
      (is (false? (:ok (schedule/create-chapters! user request))))
      (let [updated (assoc request :source-version (:source-version (schedule/chapter-inventory user root)))]
        (db/stage-topic-for-deletion! user root)
        (is (false? (:ok (schedule/create-chapters! user updated)))))
      (is (empty? (filter #(= "split-chapters" (:action_type %)) (db/get-undo-entries user)))))))

(deftest competing-confirmations-cannot-both-win
  (with-book
    (fn [user _ request]
      (let [start (promise)
            submit #(future @start (schedule/create-chapters! user
                                    (assoc request :confirmation-id (str (random-uuid)))))
            a (submit) b (submit)]
        (deliver start true)
        (is (= {true 1 false 1} (frequencies (map :ok [@a @b]))))
        (is (= 2 (count (schedule/list-schedules nil user))))
        (is (= 1 (count (db/get-undo-entries user))))))))

(deftest failure-after-first-insert-rolls-back-the-batch-and-allows-retry
  (with-book
    (fn [user _ request]
      ;; Fail at the JDBC boundary after PostgreSQL has actually returned an ID.
      (let [execute! jdbc/execute-one!
            inserted (atom nil)]
        (with-redefs [jdbc/execute-one!
                      (fn [conn [sql & params :as statement] & options]
                        (let [result (apply execute! conn statement options)]
                          (when (and (= user (first params))
                                  (re-find #"(?i)insert into study_schedules" sql))
                            (reset! inserted (:id result))
                            (throw (java.sql.SQLException. "Lost connection after insert")))
                          result))]
          (is (false? (:ok (schedule/create-chapters! user request)))))
        (is (pos-int? @inserted))
        (is (nil? (schedule/chapter-state user @inserted)))
        (is (empty? (schedule/list-schedules nil user)))
        (is (empty? (db/get-undo-entries user)))
        (is (:ok (schedule/create-chapters! user request)))
        (is (= 2 (count (schedule/list-schedules nil user))))))))
