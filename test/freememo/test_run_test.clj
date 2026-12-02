(ns freememo.test-run-test
  "What `freememo.test-run` decides from results, with no database and no `-main`."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.ci-runner :as ci]
            [freememo.test-run :as r]))

(def green {:ns 'a :test 2 :pass 3 :fail 0 :error 0 :load-error? false})

(deftest exit-code-from-results
  (testing "0 only when no suite failed, errored or failed to load"
    (is (= 0 (r/exit-code [green green])))
    (is (= 0 (r/exit-code []))))
  (testing "1 for a failure"
    (is (= 1 (r/exit-code [green (assoc green :fail 1)]))))
  (testing "1 for an error"
    (is (= 1 (r/exit-code [(assoc green :error 1) green]))))
  (testing "1 for a suite that did not load"
    (is (= 1 (r/exit-code [green {:ns 'b :test 0 :pass 0 :fail 0 :error 0 :load-error? true}])))))

(deftest totals-add-the-suites
  (is (= {:test 4 :pass 6 :fail 1 :error 2 :load-errors 1}
         (r/totals [green
                    (assoc green :fail 1 :error 1)
                    {:ns 'c :test 0 :pass 0 :fail 0 :error 1 :load-error? true}]))))

(deftest suite-list
  (testing "with no arguments, the suites of ci-runner"
    (is (= (ci/test-namespaces "test") (r/suites [])))
    (is (not (some #{'freememo.test-run} (r/suites [])))))
  (testing "with arguments, exactly those, in the order given"
    (is (= '[freememo.b-test freememo.a-test]
           (r/suites ["freememo.b-test" "freememo.a-test"])))))

(deftest a-suite-that-does-not-load-is-counted
  (let [res (binding [*out* (java.io.StringWriter.)]
              (r/run-suite 'freememo.no-such-suite-anywhere-test))]
    (is (:load-error? res))
    (is (= 1 (r/exit-code [res])))))
