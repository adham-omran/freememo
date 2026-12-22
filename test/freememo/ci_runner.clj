(ns freememo.ci-runner
  "Runs every suite that needs no PostgreSQL. CI calls `-main`.
  With the argument `with-database` it runs every suite against PostgreSQL.

  The rule is behavior, not a list. Each suite runs with the database port
  refused. A suite that passes is database-free. A suite cannot run in CI when
  every failure is a refused database connection or a missing client build.
  The run skips that suite. Any other failure is red. A new suite is classified
  with no edit here.

  Seam 1 suites (`local-install*`, `local-postgres*`) start child JVMs and have
  their own command in test/CLAUDE.md. `excluded-ns?` leaves them out.

  Before the first suite loads, `-main` swaps `freememo.db/ds` for a data
  source with no pool, because HikariCP sleeps 1 s on each refused query and a
  plain next.jdbc source fails at once with the same PgJDBC text.

  A run `with-database` keeps the pool and stops at once when PostgreSQL does
  not answer. There a refused connection is red, and only a missing client
  build skips a suite.

  The run ends with its 10 slowest suites and a summary line that holds the
  whole run's seconds. The forge does not serve the CI log anonymously, so
  these lines are the record of how long a run took."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :as t]
            [freememo.db :as db]
            [next.jdbc :as jdbc]))

(def unavailable-re
  "Text that a refused or unreachable database leaves in a report. The job has
  no PostgreSQL. A failure that matches this cannot be a bug in the suite. A
  SQL error does not match, because it proves that a database answered."
  #"Connection to \S+ refused|java\.net\.ConnectException|HikariPool\S* - Connection is not available, request timed out")

(def no-build-re
  "Text that a missing client build leaves in a report. The job builds no
  client, so a failure that matches this cannot run there."
  #"missing-shadow-build-manifest")

(defn excluded-ns?
  "True for a suite that has its own command (Seam 1)."
  [ns-sym]
  (boolean (re-find #"^freememo\.local-(install|postgres)" (name ns-sym))))

(defn test-namespaces
  "Every `*_test.clj` namespace under `dir`, sorted, as symbols."
  [dir]
  (->> (file-seq (io/file dir))
       (map #(.getPath ^java.io.File %))
       (filter #(str/ends-with? % "_test.clj"))
       (map #(-> % (subs (inc (count (str dir)))) (str/replace #"\.clj$" "")
                 (str/replace "/" ".") (str/replace "_" "-") symbol))
       (remove excluded-ns?)
       sort))

(defn install-unpooled-ds!
  "Set the root of `freememo.db/ds` to an unpooled next.jdbc data source built
  from `freememo.db/db-config`. next.jdbc reads the user from `:user`, and the
  pool keys mean nothing without a pool. Returns the new data source."
  []
  (let [cfg (-> db/db-config
                (assoc :user (:username db/db-config))
                (dissoc :username :maximumPoolSize))]
    (alter-var-root #'db/ds (constantly (jdbc/get-datasource cfg)))))

(defn ex-text
  "One line per throwable in the cause chain of `e`: its class and message."
  [^Throwable e]
  (str/join "\n" (map #(str (class %) " " (ex-message %)) (take-while some? (iterate ex-cause e)))))

(defn- failure-blocks
  "Split the text that `run-tests` printed into one string per FAIL or ERROR block."
  [out]
  (->> (str/split out #"(?m)^(?=(?:FAIL|ERROR) in )")
       (filter #(re-find #"^(?:FAIL|ERROR) in " %))))

(defn classify
  "Return :pass, :skipped or :fail from the text that `run-tests` printed and
  the exception that it threw, if any. It reads text, because a rebound
  `clojure.test/report` breaks the Hyperfiddle RCF reporter.
  With `:database?` in `opts`, a refused connection is a failure."
  ([out thrown] (classify out thrown nil))
  ([out thrown {:keys [database?]}]
   (let [texts (concat (failure-blocks out) (when thrown [(ex-text thrown)]))
         excused? #(or (re-find no-build-re %)
                       (and (not database?) (re-find unavailable-re %)))]
     (cond (empty? texts) :pass
           (every? excused? texts) :skipped
           :else :fail))))

(defn require-database!
  "Throw unless PostgreSQL answers a query on `freememo.db/ds`."
  []
  (try (jdbc/execute-one! db/ds ["SELECT 1"])
       (catch Exception e
         (throw (ex-info "This run needs PostgreSQL, and it does not answer."
                         (select-keys db/db-config [:host :port :dbname]) e)))))

(defn- secs-since [t0] (/ (- (System/nanoTime) t0) 1e9))

(defn run-suite
  "Run one suite. Return {:ns :class :out :thrown :secs}, where `:secs` is the
  time to load and run it. `opts` go to `classify`."
  [ns-sym & [opts]]
  (let [out (java.io.StringWriter.)
        thrown (atom nil)
        t0 (System/nanoTime)]
    (binding [*out* out
              t/*test-out* out]
      (try (require ns-sym) (t/run-tests ns-sym)
           (catch Throwable e (reset! thrown e))))
    {:ns ns-sym :class (classify (str out) @thrown opts) :out (str out)
     :thrown @thrown :secs (secs-since t0)}))

(defn slowest
  "The 10 results with the most `:secs`, slowest first."
  [results]
  (take 10 (sort-by :secs > results)))

(defn summary-line
  "The last line of a run: the four counts and the whole run's seconds."
  [results secs]
  (let [by (group-by :class results)]
    (format "ci-runner: %d suites, %d passed, %d cannot run here, %d failed in %d s"
            (count results) (count (:pass by)) (count (:skipped by)) (count (:fail by))
            (Math/round (double secs)))))

(defn -main [& args]
  (when-let [unknown (seq (remove #{"with-database"} args))]
    (throw (ex-info "Unknown argument. The only one is with-database." {:args unknown})))
  (let [database? (some? (seq args))
        _ (if database? (require-database!) (install-unpooled-ds!))
        t0 (System/nanoTime)
        results (mapv #(run-suite % {:database? database?}) (test-namespaces "test"))
        by (group-by :class results)]
    (doseq [{:keys [ns out thrown]} (:fail by)]
      (println "FAILED" ns)
      (println out)
      (when thrown (println (ex-text thrown))))
    (doseq [{:keys [ns]} (:skipped by)]
      (println (if database? "skipped (needs client build)" "skipped (needs database or client build)") ns))
    (println "slowest suites:")
    (doseq [{:keys [ns secs]} (slowest results)] (println (format "  %6.1f s  %s" secs ns)))
    (println (summary-line results (secs-since t0)))
    (shutdown-agents)
    (System/exit (if (seq (:fail by)) 1 0))))
