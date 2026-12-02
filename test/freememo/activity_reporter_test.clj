(ns freememo.activity-reporter-test
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [taoensso.telemere :as tel]
   [freememo.activity :as activity]
   [freememo.activity-registry :as registry]
   [freememo.activity-reporter :as reporter]
   [freememo.user-state :as us]))

(def foreign-exam-row
  {:id 449
   :user_id 8
   :type "exam-form-generation"
   :work_key "material/2"})

(defn- reset-local-activity-ownership! []
  (reset! (var-get
            (ns-resolve 'freememo.activity-reporter
              'locally-observed-activity-ids))
    #{}))

(defn- reset-failing-pairs! []
  (reset! (var-get
            (ns-resolve 'freememo.activity-reporter 'failing-pairs))
    #{}))

(defn- reset-tick-pass-failing! []
  (reset! (var-get
            (ns-resolve 'freememo.activity-reporter 'tick-pass-failing?))
    false))

(use-fixtures :each
  (fn [test-fn]
    (reset-local-activity-ownership!)
    (reset-failing-pairs!)
    (reset-tick-pass-failing!)
    (try
      (test-fn)
      (finally
        (reset-local-activity-ownership!)
        (reset-failing-pairs!)
        (reset-tick-pass-failing!)))))

(deftest reporter-does-not-close-work-owned-by-another-process
  (let [terminations (atom [])]
    (with-redefs [us/users-with-state (constantly #{})
                  registry/server-tier-types
                  (constantly #{"exam-form-generation"})
                  activity/live-rows-for-tick (fn [_types] [foreign-exam-row])
                  registry/read-state (fn [& _args] nil)
                  activity/terminate!
                  (fn [& args] (swap! terminations conj args))]
      (is (= {:opened 0 :refreshed 0 :closed 0}
            (reporter/tick-once!)))
      (is (empty? @terminations)
        "a foreign row must become interrupted through staleness"))))

(deftest reporter-closes-work-that-this-process-observed
  (let [state-reads (atom 0)
        terminations (atom [])]
    (with-redefs [us/users-with-state (constantly #{8})
                  registry/server-tier-types
                  (constantly #{"exam-form-generation"})
                  registry/live-work
                  (fn [_type _user-id]
                    [{:work-key "material/2" :subject-id nil}])
                  registry/read-state
                  (fn [& _args]
                    (when (= 1 (swap! state-reads inc))
                      {:phase "generating" :cancellable false}))
                  activity/start! (fn [& _args] 450)
                  activity/live-rows-for-tick
                  (fn [_types] [(assoc foreign-exam-row :id 450)])
                  registry/work-error (fn [& _args] nil)
                  activity/terminate!
                  (fn [& args] (swap! terminations conj args))]
      (is (= {:opened 1 :refreshed 0 :closed 1}
            (reporter/tick-once!)))
      (is (= [[8 450 "success" {:error nil :retry nil :summary nil}]] @terminations)))))

(deftest reporter-closes-with-the-owner-summary-unless-it-failed
  (doseq [[err summary expected]
          [[nil "12 sent to Anki" ["success" {:error nil :retry nil :summary "12 sent to Anki"}]]
           ["boom" "12 sent to Anki" ["failure" {:error "boom" :retry nil :summary nil}]]]]
    (reset-local-activity-ownership!)
    (let [state-reads (atom 0)
          terminations (atom [])]
      (with-redefs [us/users-with-state (constantly #{8})
                    registry/server-tier-types (constantly #{"anki-reconcile"})
                    registry/live-work
                    (fn [_type _user-id] [{:work-key "collection" :subject-id nil}])
                    registry/read-state
                    (fn [& _args]
                      (when (= 1 (swap! state-reads inc)) {:phase "writing"}))
                    activity/start! (fn [& _args] 452)
                    activity/live-rows-for-tick
                    (fn [_types] [{:id 452 :user_id 8 :type "anki-reconcile"
                                   :work_key "collection"}])
                    registry/work-error (fn [& _args] err)
                    registry/work-summary (fn [& _args] summary)
                    activity/terminate!
                    (fn [& args] (swap! terminations conj args))]
        (reporter/tick-once!)
        (is (= [(into [8 452] expected)] @terminations) (pr-str err))))))

(def anki-row
  {:id 451 :user_id 8 :type "anki-reconcile" :work_key "collection"})

(deftest reporter-leaves-a-stale-reading-for-staleness
  ;; An Anki sync whose driver stopped heartbeating still names its work in the
  ;; lease. The row must neither be refreshed (that would keep a dead run
  ;; looking alive) nor closed (that would record it as a success): leaving it
  ;; is what lets the staleness rule mark it interrupted.
  (let [reports (atom [])
        starts (atom [])
        terminations (atom [])]
    (swap! (var-get (ns-resolve 'freememo.activity-reporter
                      'locally-observed-activity-ids))
      conj 451)
    (with-redefs [us/users-with-state (constantly #{8})
                  registry/server-tier-types (constantly #{"anki-reconcile"})
                  registry/live-work
                  (fn [_type _user-id] [{:work-key "collection" :subject-id nil}])
                  registry/read-state
                  (fn [& _args] {:phase "writing" :stale? true :cancellable true})
                  activity/start! (fn [& args] (swap! starts conj args) 451)
                  activity/report! (fn [& args] (swap! reports conj args) :done)
                  activity/live-rows-for-tick (fn [_types] [anki-row])
                  registry/work-error (fn [& _args] nil)
                  activity/terminate! (fn [& args] (swap! terminations conj args))]
      (is (= {:opened 0 :refreshed 0 :closed 0} (reporter/tick-once!)))
      (is (empty? @starts) "discovery must not reopen a dead run")
      (is (empty? @reports) "a stale row must not be refreshed")
      (is (empty? @terminations) "a stale row must not be closed as a success"))))

;; ---------------------------------------------------------------------------
;; A failing (user, type) pair logs once until it succeeds
;; (plans/quieter-ci-logs-rate-limit-the-activity-reporter-e.md)

(defn- signals-with [id signals]
  (filterv #(= id (:id %)) signals))

(defn- open-rows-signals
  "Runs `f` with `failing` (an atom holding a set of [user-id type]) deciding
   which pairs throw from `registry/live-work`. Every other pair has one piece
   of live work. Returns `{:value :signals}` from `tel/with-signals`, with the
   signals trapped."
  [types failing f]
  (with-redefs [registry/server-tier-types (constantly types)
                registry/live-work
                (fn [type user-id]
                  (if (contains? @failing [user-id type])
                    (throw (ex-info "connection refused" {:type type}))
                    [{:work-key "k" :subject-id nil}]))
                registry/read-state (fn [& _args] {:phase "running"})
                registry/retained-run-atom (fn [& _args] nil)
                activity/start! (fn [& _args] 900)]
    ;; Trapped, so these deliberate failures print no trace into the CI log.
    (tel/with-signals false true (f))))

(deftest a-failing-pair-logs-once-with-its-trace
  (let [failing (atom #{[8 "video-process"]})
        {:keys [value signals]}
        (open-rows-signals #{"video-process"} failing
          #(vector (reporter/open-rows! 8) (reporter/open-rows! 8)))
        failed (signals-with ::reporter/open-type-failed signals)]
    (is (= [0 0] value))
    (is (= 1 (count failed)))
    (is (= :error (:level (first failed))))
    (is (= {:user-id 8 :type "video-process"} (:data (first failed))))
    (is (= "connection refused" (ex-message (:error (first failed)))))))

(deftest a-recovery-logs-once-and-only-after-a-failure
  (let [failing (atom #{[8 "video-process"]})
        {:keys [value signals]}
        (open-rows-signals #{"video-process"} failing
          #(vector (reporter/open-rows! 8)
             (do (reset! failing #{}) (reporter/open-rows! 8))
             (reporter/open-rows! 8)))
        recovered (signals-with ::reporter/open-type-recovered signals)]
    (is (= [0 1 1] value))
    (is (= 1 (count recovered)))
    (is (= :info (:level (first recovered))))
    (is (= {:user-id 8 :type "video-process"} (:data (first recovered)))))
  (testing "a success with no earlier failure logs nothing"
    (let [{:keys [signals]}
          (open-rows-signals #{"video-process"} (atom #{})
            #(reporter/open-rows! 9))]
      (is (empty? (signals-with ::reporter/open-type-recovered signals))))))

(deftest a-second-pair-logs-while-the-first-is-latched
  (let [failing (atom #{[8 "video-process"]})
        {:keys [signals]}
        (open-rows-signals #{"video-process"} failing
          #(do (reporter/open-rows! 8)
               (swap! failing conj [9 "video-process"])
               (reporter/open-rows! 8)
               (reporter/open-rows! 9)))]
    (is (= [{:user-id 8 :type "video-process"} {:user-id 9 :type "video-process"}]
          (mapv :data (signals-with ::reporter/open-type-failed signals))))))

(deftest a-failure-after-a-recovery-logs-again
  (let [failing (atom #{[8 "video-process"]})
        {:keys [signals]}
        (open-rows-signals #{"video-process"} failing
          #(do (reporter/open-rows! 8)
               (reset! failing #{})
               (reporter/open-rows! 8)
               (reset! failing #{[8 "video-process"]})
               (reporter/open-rows! 8)))]
    (is (= [::reporter/open-type-failed ::reporter/open-type-recovered
            ::reporter/open-type-failed]
          (mapv :id (filter #(#{::reporter/open-type-failed
                                ::reporter/open-type-recovered} (:id %))
                      signals))))))

(deftest a-failing-type-costs-only-that-type
  (let [starts (atom [])
        failing (atom #{[8 "video-process"]})
        {:keys [value]}
        (open-rows-signals #{"video-process" "repo-import"} failing
          #(with-redefs [activity/start!
                         (fn [_user-id type & _args] (swap! starts conj type) 901)]
             (reporter/open-rows! 8)))]
    (is (= 1 value) "the count counts only the type that opened its row")
    (is (= ["repo-import"] @starts))))

(deftest concurrent-failures-of-one-pair-log-exactly-once
  (let [n 8
        barrier (java.util.concurrent.CyclicBarrier. n)
        ;; Each future captures its own signals: `with-signals` collects into a
        ;; volatile, which would lose signals that two threads emit at once.
        results
        (with-redefs [registry/server-tier-types (constantly #{"video-process"})
                      registry/live-work
                      (fn [_type _user-id]
                        ;; Every caller fails at the same moment, so their
                        ;; latch updates race.
                        (.await barrier 10 java.util.concurrent.TimeUnit/SECONDS)
                        (throw (ex-info "connection refused" {})))]
          (mapv deref
            (doall (repeatedly n #(future (tel/with-signals false true (reporter/open-rows! 8)))))))]
    (is (= (repeat n 0) (map :value results)))
    (is (= 1 (count (signals-with ::reporter/open-type-failed
                      (mapcat :signals results)))))))

;; ---------------------------------------------------------------------------
;; A failing timer pass logs once until a pass works again (D6)

(defn- pass-signals
  "Runs `f` with `failing?` (an atom holding a boolean) deciding whether
   `activity/live-rows-for-tick` throws. No user has state and no row is live,
   so a good pass touches nothing. Returns `{:value :signals}`, signals trapped."
  [failing? f]
  (with-redefs [us/users-with-state (constantly #{})
                registry/server-tier-types (constantly #{"video-process"})
                activity/live-rows-for-tick
                (fn [_types]
                  (if @failing?
                    (throw (ex-info "connection refused" {}))
                    []))]
    (tel/with-signals false true (f))))

(def ^:private run-pass! #'reporter/run-pass!)

(defn- pass-ids [signals]
  (mapv :id (filter #(#{::reporter/tick-pass-failed ::reporter/tick-pass-recovered}
                       (:id %))
              signals)))

(deftest a-failing-pass-logs-once-with-its-trace
  (let [{:keys [signals]} (pass-signals (atom true) #(do (run-pass!) (run-pass!)))
        failed (signals-with ::reporter/tick-pass-failed signals)]
    (is (= 1 (count failed)))
    (is (= :error (:level (first failed))))
    (is (= "connection refused" (ex-message (:error (first failed)))))))

(deftest a-good-pass-logs-a-recovery-only-after-a-failure
  (let [failing? (atom true)
        {:keys [value signals]}
        (pass-signals failing?
          #(vector (run-pass!)
             (do (reset! failing? false) (run-pass!))
             (run-pass!)))
        recovered (signals-with ::reporter/tick-pass-recovered signals)]
    (is (= [nil {:opened 0 :refreshed 0 :closed 0} {:opened 0 :refreshed 0 :closed 0}]
          value))
    (is (= 1 (count recovered)))
    (is (= :info (:level (first recovered)))))
  (testing "a good pass with no earlier failure logs nothing"
    (let [{:keys [signals]} (pass-signals (atom false) #(run-pass!))]
      (is (empty? (pass-ids signals))))))

(deftest a-failing-pass-after-a-recovery-logs-again
  (let [failing? (atom true)
        {:keys [signals]}
        (pass-signals failing?
          #(do (run-pass!)
               (reset! failing? false)
               (run-pass!)
               (reset! failing? true)
               (run-pass!)
               (run-pass!)))]
    (is (= [::reporter/tick-pass-failed ::reporter/tick-pass-recovered
            ::reporter/tick-pass-failed]
          (pass-ids signals)))))

(deftest start-and-stop-keep-their-contract
  ;; The first pass runs `tick-ms` (20 s) after start, so none runs here.
  (let [{:keys [value]}
        (tel/with-signals false true
          (try
            [(reporter/start!) (reporter/start!) (reporter/stop!) (reporter/stop!)]
            (finally (reporter/stop!))))]
    (is (= [:started :already-running :stopped :stopped] value))))
