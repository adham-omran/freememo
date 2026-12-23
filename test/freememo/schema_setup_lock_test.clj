(ns freememo.schema-setup-lock-test
  "Two servers can start on one database at the same moment. After a restart of
   the host, Docker starts both colors together, and each one runs `setup-schema`."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [freememo.db :as db]
            [next.jdbc :as jdbc]))

;; With no database this throws "refused", so ci-runner skips the suite.
(use-fixtures :once (fn [run-tests] (db/setup-schema) (run-tests)))

(defn- together
  "Start each of `fs` on a thread of its own, at the same moment.
   Post: for each one, its value, or the exception that it threw."
  [& fs]
  (let [start (promise)
        runs (mapv (fn [f] (future @start (try (f) (catch Throwable t t)))) fs)]
    (deliver start true)
    (mapv #(deref % 120000 ::never-ended) runs)))

(deftest two-servers-set-up-one-database
  (dotimes [_ 5]
    (let [failed (remove nil? (map #(when (or (instance? Throwable %) (= ::never-ended %)) %)
                                (together db/setup-schema db/setup-schema)))]
      (is (empty? failed) (str (first (map #(if (instance? Throwable %) (ex-message %) %) failed)))))))

(deftest one-server-at-a-time
  (let [inside (atom 0)
        most (atom 0)
        work (fn [] (@#'db/with-schema-setup-lock
                     (fn [] (swap! most max (swap! inside inc))
                       (Thread/sleep 150)
                       (swap! inside dec)
                       :done)))]
    (is (= [:done :done :done] (together work work work)))
    (is (= 1 @most))))

(deftest a-failed-setup-gives-the-lock-up
  (is (thrown-with-msg? Exception #"broken step"
        (@#'db/with-schema-setup-lock #(throw (ex-info "broken step" {})))))
  (is (= [:next] (together #(@#'db/with-schema-setup-lock (constantly :next))))))

(deftest a-server-that-waits-does-not-stop-a-concurrent-index
  ;; `setup-schema-undo!` runs CREATE INDEX CONCURRENTLY, which waits for each
  ;; statement that runs at that moment. A wait inside pg_advisory_lock is one.
  (jdbc/execute! db/ds ["DROP TABLE IF EXISTS schema_setup_lock_test"])
  (jdbc/execute! db/ds ["CREATE TABLE schema_setup_lock_test (n int)"])
  (try
    (let [waiter (atom nil)
          built (@#'db/with-schema-setup-lock
                 (fn []
                   (reset! waiter (future (@#'db/with-schema-setup-lock (constantly :waited))))
                   (Thread/sleep 1500)
                   (with-open [conn (jdbc/get-connection db/ds)]
                     (jdbc/execute! conn ["SET statement_timeout = '10s'"])
                     (try
                       (jdbc/execute! conn ["CREATE INDEX CONCURRENTLY ON schema_setup_lock_test (n)"])
                       :built
                       (catch java.sql.SQLException e (ex-message e))
                       (finally (jdbc/execute! conn ["RESET statement_timeout"]))))))]
      (is (= :built built))
      (is (= :waited (deref @waiter 30000 ::never-ended))))
    (finally (jdbc/execute! db/ds ["DROP TABLE IF EXISTS schema_setup_lock_test"]))))

(deftest a-server-does-not-wait-forever
  (testing "it stops, so that Docker starts it again"
    (with-redefs [db/schema-setup-wait-ms 400]
      (is (= [:held]
            (together
              #(@#'db/with-schema-setup-lock
                (fn []
                  (is (thrown-with-msg? Exception #"Another server"
                        (@#'db/with-schema-setup-lock (constantly :never))))
                  :held))))))))
