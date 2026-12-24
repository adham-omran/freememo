(ns freememo.browser-jobs
  "Jobs that a browser starts with an id of its own, for the app at `/app/`.

   A reply can get lost, so a browser must be able to ask again. The browser makes
   the id, and the insert of the row decides which request starts the job. Each
   other request with that id gets the state of the job, and it runs nothing.

   | Route                      | Takes                | Does                              |
   |----------------------------|----------------------|-----------------------------------|
   | GET  /api/web/jobs         | `ids`, with commas   | the state of these jobs           |
   | POST /api/web/jobs/cancel  | `job`                | cancels one, if it still runs     |

   A kind of job has a route of its own that starts it, such as
   `freememo.browser-generate`, `freememo.browser-scan`, `freememo.browser-import` and
   `freememo.browser-assistant`. Each route takes the token of the browser, or its web
   session. Each answer is {jobs: [{id, state, message, reason}], credits}. A job that
   is not in `jobs` never started. `credits` is the balance, or null when this server
   has no credits. A job that made a document has its id in `topic` too.

   | State     | Means                                                                 |
   |-----------|-----------------------------------------------------------------------|
   | running   | a process works on it, or it waits for its turn there                 |
   | done      | its result is in the database. The message says what it did           |
   | failed    | the message says why. The reason is `insufficient-credits`, a code    |
   |           | of the import, such as `over-quota`, or null                          |
   | cancelled | a person cancelled it. The reason is `not-started` when no credits    |
   |           | were spent, or null                                                   |
   | stopped   | its process ended before the job did                                  |

   THE ROW DECIDES. The last write of a job runs through `commit!`, which locks the
   row and writes nothing if the job does not run any more. So Cancel works when
   another process has the job, as during a deployment, and a job that a browser
   heard is stopped never saves something later. `:settled` (`start!`) gives an end that
   another part of the app decides, such as a deadline. The Assistant is the exception to
   `commit!`: it saves the text of a turn itself."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [freememo.activity :as activity]
            [freememo.config :as config]
            [freememo.db :as db]
            [freememo.desktop-auth :as desktop-auth]
            [freememo.local-http :as local-http]
            [freememo.work-run :as run]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [taoensso.telemere :as tel])
  (:import (java.util.concurrent ScheduledExecutorService TimeUnit)))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(def ^:private beat-ms 5000)

(def ^:private lost-after-s
  "A job whose heartbeat is older than this has no process. Four beats can fail."
  20)

(def ^:private keep-days
  "How long a row stays. A browser that was away for longer hears that there is no such job."
  7)

(defonce ^:private !live
  ;; The jobs that this process runs: {[user-id id] {:cancel! :settled}}, as `start!` got them.
  (atom {}))

(defn failed
  "The end of a job that failed with `error`. `fallback` is the message of an error that has none."
  [error fallback]
  {:state "failed" :message (or (activity/error-message error) fallback) :reason (activity/error-kind error)})

(defn- uuid-text
  "`value` as the text of a UUID in lower case, or nil."
  [value]
  (some-> (when (string? value) (parse-uuid value)) str))

(defn- uuids
  "`ids` as a parameter that PostgreSQL casts to uuid[]."
  [ids]
  (str "{" (str/join "," ids) "}"))

;; ── The heartbeat ──────────────────────────────────────────────────

(defn- lost-jobs
  "Write the heartbeat of the jobs `ids`, a collection of [user-id id].
   Post: those that do not run any more in the table."
  [ids]
  (let [running (into #{} (map (juxt :user_id :id))
                  (jdbc/execute! db/ds
                    ["UPDATE browser_jobs j SET alive_at = now()
                        FROM unnest(CAST(? AS bigint[]), CAST(? AS uuid[])) AS live(user_id, id)
                       WHERE j.user_id = live.user_id AND j.id = live.id AND j.state = 'running'
                      RETURNING j.user_id, j.id::text AS id"
                     (uuids (map first ids)) (uuids (map second ids))]
                    opts))]
    (remove running ids)))

(declare end!)

(defn beat!
  "Say that this process still runs its jobs, stop those that ended in the table: another process
   took their cancel, and end those whose work is over (`:settled`). Total: a failure is logged,
   and the next beat tries again."
  []
  (try
    (let [live @!live]
      (doseq [lost (when (seq live) (lost-jobs (keys live)))]
        (swap! !live dissoc lost)
        ((:cancel! (get live lost))))
      (doseq [[[user-id id :as job] {:keys [settled]}] live
              :when (and settled (contains? @!live job))]
        (when-let [end (settled)] (end! user-id id end))))
    (catch Exception e (tel/error! {:id ::beat} e))))

(defonce ^:private heart
  (delay
    (.scheduleAtFixedRate ^ScheduledExecutorService (local-http/daemon-scheduler "freememo-browser-jobs")
      ^Runnable (fn [] (beat!)) beat-ms beat-ms TimeUnit/MILLISECONDS)))

;; ── The life of a job ──────────────────────────────────────────────

(defn- write-end! [connectable user-id id {:keys [state message reason topic]}]
  (jdbc/execute-one! connectable
    ["UPDATE browser_jobs SET state = ?, message = ?, reason = ?, topic_id = ?
       WHERE user_id = ? AND id = CAST(? AS uuid) AND state = 'running'"
     state message reason topic user-id id]))

(defn end!
  "End the job, unless it ended before.
   Pre:  `end` is {:state :message :reason :topic}. `:topic` is the id of the document that
         the job made, if it made one.
   Post: total. When the write fails, the job has no heartbeat, so it becomes `stopped`."
  [user-id id end]
  (try
    (write-end! db/ds user-id id end)
    (catch Exception e (tel/error! {:id ::end :data {:user-id user-id :job id}} e))
    (finally (swap! !live dissoc [user-id id])))
  nil)

(defn commit!
  "Run `write!`, the last write of the job, if the job still runs.
   Pre:  `write!` takes the transaction for its writes, and it gives a result map with
         :success. `end-of` gives the end of the job for a result with success.
   Post: the result of `write!`, or {:success false :cancelled? true} when the job ended.
         The writes and the end of the job commit together, so a crash leaves both or none.
         A request that cancels the job waits until this ends."
  [user-id id write! end-of]
  (jdbc/with-transaction [tx db/ds]
    (if (jdbc/execute-one! tx
          ["SELECT 1 FROM browser_jobs WHERE user_id = ? AND id = CAST(? AS uuid) AND state = 'running' FOR UPDATE"
           user-id id])
      (let [result (write! tx)]
        (when (:success result) (write-end! tx user-id id (end-of result)))
        result)
      {:success false :cancelled? true :error "This job ended before it could save."})))

(defn start!
  "Start the job `id`, if no request started it before.
   Pre:  `id` is the text of a UUID. `begin!` starts the work and returns nil, or it
         returns the end of the job when the work cannot start. The work calls `end!`
         at its end. `cancel!` asks the work to stop, and it ends the job too. Work that
         has a durable end of its own can give `settled` in place of the call: it returns
         the end of the job, or nil while the work runs. The heartbeat asks it.
   Post: the row of the job exists. `begin!` ran at most once for this account and id."
  [{:keys [user-id id kind begin! cancel! settled]}]
  (when (jdbc/execute-one! db/ds
          ["INSERT INTO browser_jobs (user_id, id, kind) VALUES (?, CAST(? AS uuid), ?)
            ON CONFLICT (user_id, id) DO NOTHING RETURNING id" user-id id kind])
    @heart
    (swap! !live assoc [user-id id] {:cancel! cancel! :settled settled})
    (when-let [end (try (begin!)
                     (catch Exception e
                       (tel/error! {:id ::begin :data {:user-id user-id :job id :kind kind}} e)
                       {:state "failed" :message "The server could not start this job. Try again later."}))]
      (end! user-id id end)))
  nil)

(defn start-run!
  "`start!` for work that is an attempt of `freememo.work-run`, which the Electric app shows and can
   cancel too. The job ends with the attempt.
   Pre:  `attempt` is new. `begin!` gets a map for the work. `:run` is the attempt. The work runs its
         last write in `:commit!`, and it gives its result to `:on-settled`. `begin!` returns nil, or
         the end of the job when the work cannot start. `cancel!` cancels this attempt alone.
         `asked?` tells whether the model has its question, so that a cancel costs credits. `done`
         and `failed` give the end of the job for a result. `settled` is that of `start!`, for work
         that can go on after the end of its attempt."
  [{:keys [user-id id attempt begin! cancel! asked? done failed] :as job}]
  (let [end-job! #(end! user-id id %)
        cancelled #(do {:state "cancelled" :reason (when-not (asked?) "not-started")})
        !cancel (atom nil)]
    ;; The Electric app can cancel the work too, so this follows the attempt and not the route. The
    ;; cancel can hold the lock of a queue, so the database gets its write on another thread.
    (run/on-cancel! attempt
      #(let [end (cancelled)]
         (reset! !cancel (future (end-job! end)))))
    (start! (assoc (select-keys job [:user-id :id :kind :settled])
              :cancel! #(do (cancel!) (some-> @!cancel deref))
              :begin! #(begin! {:run attempt
                                :commit! (fn [write!] (commit! user-id id write! done))
                                :on-settled (fn [result]
                                              (end-job! (cond
                                                          (:success result) (done result)
                                                          (:cancelled? result) (cancelled)
                                                          :else (failed result))))})))))

(defn- cancel-job!
  "Cancel the job, if it still runs. Another process can have it. Its next `beat!` or its
   `commit!` then finds that the job ended."
  [user-id id]
  (if-let [{:keys [cancel!]} (get @!live [user-id id])]
    (cancel!)
    (end! user-id id {:state "cancelled"})))

;; ── The routes ─────────────────────────────────────────────────────

(defn json-response [status body]
  {:status status
   :headers {"Content-Type" "application/json" "Cache-Control" "no-store"}
   :body (json/generate-string body)})

(defn bad-request
  "The answer to a request that no build of the app sends."
  []
  (json-response 400 {:error "bad-job"}))

(defn- refreshed-states!
  "The jobs of `ids` that started. A job that lost its process becomes `stopped` first."
  [user-id ids]
  (when-let [others (seq (remove #(contains? @!live [user-id %]) ids))]
    (jdbc/execute-one! db/ds
      ["UPDATE browser_jobs SET state = 'stopped'
         WHERE user_id = ? AND id = ANY (CAST(? AS uuid[])) AND state = 'running' AND alive_at < now() - make_interval(secs => ?)"
       user-id (uuids others) lost-after-s]))
  (mapv (fn [job] (if (:topic job) job (dissoc job :topic)))
    (jdbc/execute! db/ds
      ["SELECT id::text AS id, state, message, reason, topic_id AS topic FROM browser_jobs
         WHERE user_id = ? AND id = ANY (CAST(? AS uuid[])) ORDER BY created_at, id" user-id (uuids ids)]
      opts)))

(defn states!
  "What each route says about the jobs `ids`: {:jobs :credits}."
  [user-id ids]
  {:jobs (if (seq ids) (refreshed-states! user-id ids) [])
   :credits (when (config/credits-enabled?) (db/get-credit-balance user-id))})

(defn answer
  "The answer of each route about the jobs `ids`."
  [user-id ids]
  (json-response 200 (states! user-id ids)))

(defn with-job
  "The answer to a request about the job that its body names. `work` gets the account,
   the id and the body.
   Post: 401 with no requester, and 400 with no id that is a UUID. `work` does not run then."
  [request work]
  (let [{:keys [user-id]} (desktop-auth/requester request)
        body (when user-id (desktop-auth/request-params request))
        id (uuid-text (get body "job"))]
    (cond
      (nil? user-id) (json-response 401 {:error "unauthorized"})
      (nil? id) (bad-request)
      :else (or (work user-id id body) (answer user-id [id])))))

(defn with-ids
  "The answer to a request about the jobs that its `ids` name, with commas. `work` gets the
   account and the ids.
   Post: 401 with no requester, and 400 with an id that is no UUID or with more than 100. `work`
         does not run then."
  [request work]
  (let [{:keys [user-id]} (desktop-auth/requester request)
        named (remove str/blank? (str/split (or (local-http/query-param request "ids") "") #","))
        ids (keep uuid-text named)]
    (cond
      (nil? user-id) (json-response 401 {:error "unauthorized"})
      (or (not= (count ids) (count named)) (> (count ids) 100)) (bad-request)
      :else (work user-id ids))))

(defn list-handler
  "GET /api/web/jobs?ids=ID,ID"
  [request]
  (with-ids request answer))

(defn cancel-handler
  "POST /api/web/jobs/cancel"
  [request]
  (with-job request (fn [user-id id _] (cancel-job! user-id id) nil)))

;; ── The sweep ──────────────────────────────────────────────────────

(defn sweep!
  "Delete the rows that no browser asks for any more."
  []
  (jdbc/execute-one! db/ds ["DELETE FROM browser_jobs WHERE created_at < now() - make_interval(days => CAST(? AS int))" keep-days]))

(db/register-sweep-job! ::old-jobs #'sweep!)
