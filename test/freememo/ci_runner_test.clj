(ns freememo.ci-runner-test
  "The CI selection rule: behavior with the database refused."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.ci-runner :as r]
            [freememo.db :as db]
            [next.jdbc :as jdbc]))

(def refused-block
  "ERROR in (a-test) (PSQLException.java:1)\nexpected: x\n  actual: org.postgresql.util.PSQLException: Connection to localhost:1 refused.\n")

(def wrong-block "FAIL in (b-test) (b.clj:3)\nexpected: (= 1 2)\n  actual: (not (= 1 2))\n")

(def pass-text "\nTesting x\n\nRan 1 tests containing 1 assertions.\n0 failures, 0 errors.\n")

(deftest classify-by-behavior
  (testing "no failure is a pass"
    (is (= :pass (r/classify pass-text nil))))
  (testing "only refused connections mean the suite needs the database"
    (is (= :skipped (r/classify (str pass-text refused-block) nil)))
    (is (= :skipped (r/classify pass-text (java.net.ConnectException. "Connection refused"))))
    (is (= :skipped (r/classify "FAIL in (c) (c.clj:1)\n  actual: :freememo.shell/missing-shadow-build-manifest\n" nil))))
  (testing "a SQL error is red, though it is a PSQLException"
    (is (= :fail (r/classify "ERROR in (d) (d.clj:1)\n  actual: org.postgresql.util.PSQLException: ERROR: column \"x\" does not exist\n" nil)))
    (is (= :fail (r/classify pass-text (java.sql.SQLException. "duplicate key value violates unique constraint")))))
  (testing "a Hikari line without a refusal is red"
    (is (= :fail (r/classify "ERROR in (e) (e.clj:1)\n  actual: HikariPool-1 - Pool misconfigured\nsome Exception text\n" nil))))
  (testing "a missing build beside another failure is red"
    (is (= :fail (r/classify (str "FAIL in (c) (c.clj:1)\n  actual: :freememo.shell/missing-shadow-build-manifest\n" wrong-block) nil))))
  (testing "any other failure is red, even beside a refusal"
    (is (= :fail (r/classify wrong-block nil)))
    (is (= :fail (r/classify (str refused-block wrong-block) nil)))
    (is (= :fail (r/classify pass-text (IllegalStateException. "boom"))))))

(deftest with-a-database-a-refused-connection-is-red
  (let [opts {:database? true}]
    (testing "the database is there, so nothing excuses a refusal"
      (is (= :fail (r/classify (str pass-text refused-block) nil opts)))
      (is (= :fail (r/classify pass-text (java.net.ConnectException. "Connection refused") opts))))
    (testing "the job still builds no client"
      (is (= :skipped (r/classify "FAIL in (c) (c.clj:1)\n  actual: :freememo.shell/missing-shadow-build-manifest\n" nil opts))))
    (is (= :pass (r/classify pass-text nil opts)))
    (is (= :fail (r/classify wrong-block nil opts)))))

(deftest a-database-run-stops-when-the-database-does-not-answer
  ;; A suite with a `db-up?` guard passes with no database, so a run that went
  ;; on would be green and check nothing.
  (let [before db/ds]
    (try
      (with-redefs [db/db-config (assoc db/db-config :port 1)]
        (r/install-unpooled-ds!))
      (is (thrown-with-msg? Exception #"needs PostgreSQL" (r/require-database!)))
      (finally (alter-var-root #'db/ds (constantly before))))))

(deftest seam-1-suites-are-left-out
  (is (r/excluded-ns? 'freememo.local-install-test))
  (is (r/excluded-ns? 'freememo.local-postgres-test))
  (is (not (r/excluded-ns? 'freememo.local-login-test)))
  (is (not (some r/excluded-ns? (r/test-namespaces "test")))))

(deftest finds-this-suite
  (is (some #{'freememo.ci-runner-test} (r/test-namespaces "test"))))

(deftest a-refused-query-fails-at-once-under-the-unpooled-data-source
  (let [before db/ds]
    (try
      ;; Port 1 is refused on any host, so the test does not depend on the
      ;; DB_PORT that the JVM started with.
      (with-redefs [db/db-config (assoc db/db-config :port 1)]
        (r/install-unpooled-ds!))
      (let [t0 (System/nanoTime)
            thrown (try (jdbc/execute! db/ds ["SELECT 1"]) nil
                        (catch Throwable e e))
            ms (/ (- (System/nanoTime) t0) 1e6)
            text (some-> thrown r/ex-text)]
        (is (some? thrown) "port 1 refuses the query")
        (is (< ms 500) (str "the refused query took " ms " ms"))
        (is (re-find r/unavailable-re (str text)) text)
        (is (= :skipped (r/classify (str "ERROR in (q) (q.clj:1)\n  actual: " text "\n") nil)))
        (is (= :skipped (r/classify "" thrown))))
      (finally (alter-var-root #'db/ds (constantly before))))
    (is (identical? before db/ds) "later suites see the data source they saw before")))

(deftest slowest-suites-are-the-largest-by-seconds-descending
  (let [results (mapv (fn [i] {:ns (symbol (str "s" i)) :secs (double (mod (* 7 i) 13))}) (range 13))
        top (r/slowest results)]
    (is (= 10 (count top)))
    (is (= (take 10 (sort > (map :secs results))) (map :secs top)))
    (is (= 's11 (:ns (first top))) "7 * 11 mod 13 = 12, the largest")
    (testing "fewer than 10 suites are all returned"
      (is (= ['b 'a] (map :ns (r/slowest [{:ns 'a :secs 1.0} {:ns 'b :secs 2.0}])))))))

(deftest summary-line-holds-the-counts-and-the-seconds
  (let [results (concat (repeat 3 {:class :pass}) (repeat 2 {:class :skipped}) [{:class :fail}])]
    (is (= "ci-runner: 6 suites, 3 passed, 2 cannot run here, 1 failed in 107 s"
           (r/summary-line results 107.4)))))

(deftest run-suite-records-its-seconds
  (let [{:keys [secs class]} (r/run-suite 'freememo.ci-runner-test-fixture-absent)]
    (is (= :fail class) "a missing namespace is red")
    (is (number? secs))
    (is (<= 0 secs 60))))
