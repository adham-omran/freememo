(ns freememo.test-run
  "Runs named suites, or every suite, and exits at once with 0 or 1.

    clj -M:test -m freememo.test-run freememo.commands-test freememo.anki-lease-test
    clj -M:test -m freememo.test-run

  With arguments it runs exactly those suites, in the order given. With none it
  runs ci-runner's `test-namespaces`, so the Seam 1 suites are left out.

  Each suite is required and run on its own. A load error, or a fixture or test
  that throws, is printed with the suite's name and counted as an error, and the
  run goes on to the next suite. `clojure.test` alone would end the run there.

  It has no skip rule and swaps no data source: a refused database is red here.
  ci-runner is the runner that skips such suites.

  `-main` calls `shutdown-agents` and `System/exit`. Without them, a suite that
  started a `future` keeps the JVM alive for 60 s after the tests end, and the
  exit status is 0 even on a red run.

  The file name does not end in `_test.clj`, so neither runner takes it for a
  suite."
  (:require [clojure.test :as t]
            [freememo.ci-runner :as ci]))

(defn suites
  "The suites to run: the named ones, in order, or ci-runner's list when none."
  [args]
  (if (seq args)
    (mapv symbol args)
    (ci/test-namespaces "test")))

(defn- run-loaded-suite
  "Like `clojure.test/test-ns`, but the counters live outside the call, so a
  fixture or hook that throws keeps the counts made before it and adds an error."
  [ns-sym]
  (binding [t/*report-counters* (ref t/*initial-report-counters*)]
    (let [ns-obj (the-ns ns-sym)]
      (t/do-report {:type :begin-test-ns :ns ns-obj})
      (try
        (if-let [v (find-var (symbol (str ns-sym) "test-ns-hook"))]
          ((var-get v))
          (t/test-all-vars ns-obj))
        (catch Throwable e
          (println "ERROR in suite" ns-sym "(a fixture or test threw outside a test body)")
          (t/do-report {:type :error :message (str "uncaught in suite " ns-sym)
                        :expected nil :actual e})))
      (t/do-report {:type :end-test-ns :ns ns-obj}))
    @t/*report-counters*))

(defn run-suite
  "Require and run one suite. Return {:ns :test :pass :fail :error :load-error?}."
  [ns-sym]
  (let [zero {:ns ns-sym :test 0 :pass 0 :fail 0 :error 0}]
    (if-let [e (try (require ns-sym) nil (catch Throwable e e))]
      (do (println "\nLOAD ERROR in suite" ns-sym)
          (println (str e))
          (loop [c (ex-cause e)]
            (when c (println "  caused by:" (str c)) (recur (ex-cause c))))
          (assoc zero :load-error? true))
      (merge zero (select-keys (run-loaded-suite ns-sym) [:test :pass :fail :error])
             {:load-error? false}))))

(defn totals
  "Sum the results: tests, assertions that passed, failures, errors, and suites
  that did not load."
  [results]
  {:test (reduce + (map :test results))
   :pass (reduce + (map :pass results))
   :fail (reduce + (map :fail results))
   :error (reduce + (map :error results))
   :load-errors (count (filter :load-error? results))})

(defn exit-code
  "0 when failures, errors and load errors are all 0, else 1."
  [results]
  (let [{:keys [fail error load-errors]} (totals results)]
    (if (= 0 fail error load-errors) 0 1)))

(defn total-line [results]
  (let [{:keys [test pass fail error load-errors]} (totals results)]
    (format "test-run: %d suites, %d tests, %d assertions, %d failures, %d errors, %d suites did not load"
            (count results) test (+ pass fail error) fail error load-errors)))

(defn -main [& args]
  (let [results (mapv run-suite (suites args))]
    (println)
    (doseq [{:keys [ns]} (filter :load-error? results)] (println "did not load:" ns))
    (doseq [{:keys [ns]} (filter #(pos? (+ (:fail %) (:error %))) results)] (println "red:" ns))
    (println (total-line results))
    (flush)
    (shutdown-agents)
    (System/exit (exit-code results))))
