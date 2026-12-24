(ns freememo.browser-beta-test
  "What the server records during the beta of the browser app. That is each change that a sync
   of a browser lost, the daily comparison of the row counts, and the first follow of the
   link. Needs PostgreSQL with the server schema. The database tests skip when it is down."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.api :as api]
            [freememo.db :as db]
            [freememo.desktop-auth :as desktop-auth]
            [freememo.browser-beta :as beta]
            [freememo.settings :as settings]
            [freememo.sync-server :as server]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [taoensso.telemere :as tel])
  (:import (java.io ByteArrayInputStream)))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))

(defn- db-up? []
  (try (one "SELECT 1 FROM desktop_tokens LIMIT 1") true (catch Exception _ false)))

(defn- user! []
  (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "beta-" (System/nanoTime)))))

(defn- sign-in!
  "A sign-in of `user` of the kind `web` (a browser) or `desktop` (a Local Install).
   Post: {:user :token :token-id}."
  [user kind]
  (let [token (str "beta-token-" user "-" (System/nanoTime))]
    (one "INSERT INTO desktop_accounts (user_id, scm) VALUES (?, 'beta') ON CONFLICT DO NOTHING" user)
    {:user user :token token
     :token-id (:id (one "INSERT INTO desktop_tokens (user_id, kind, token_hash) VALUES (?, ?, ?) RETURNING id"
                      user kind (desktop-auth/sha256-hex token)))}))

(defn- ask!
  "The answer of the app's route `path` to one request with the token of a sign-in and the
   text `body`.
   Post: {:status :json :lines}. `:lines` has the log lines of `freememo.browser-beta`,
         each as [level id data]."
  [{:keys [token]} method path body]
  (let [bytes (.getBytes ^String body "UTF-8")
        {:keys [value signals]}
        (tel/with-signals
          (api/api-routes
            {:request-method method :uri path
             :headers {"content-type" "application/json" "content-length" (str (count bytes))
                       "authorization" (str "Bearer " token)}
             :body (ByteArrayInputStream. bytes)}))]
    {:status (:status value)
     :json (json/parse-string (:body value) true)
     :lines (for [{:keys [ns level id data]} signals :when (= ns "freememo.browser-beta")] [level id data])}))

(defn- post! [sign-in path body] (ask! sign-in :post path (json/generate-string body)))

(defn- topic-row [id title & [columns]]
  {:t "topics" :k {:id id} :b {}
   :r (merge {:id id :title title :kind "basic" :mtime "2026-12-20T10:00:00Z"} columns)})

;; ── The rows that the server refuses ───────────────────────────────

(deftest each-refused-row-of-a-browser-is-in-the-log-with-its-reason
  (when (db-up?)
    (let [user (user!)
          {:keys [token-id] :as browser} (sign-in! user "web")
          {:keys [start]} (desktop-auth/allocate-block! db/ds user token-id)
          orphans [start (inc start)]
          bad-value (+ start 2)
          no-topic (+ start 9)   ; from the block of this browser, so no other test makes this id
          rows (conj (mapv #(topic-row % "Secret title" {:parent_id no-topic}) orphans)
                 (topic-row bad-value "Secret title" {:priority 101}))
          upload (fn [sign-in more] (post! sign-in "/api/sync/upload" (merge {:base 0 :rows rows} more)))
          line (fn [reason ids goes-again]
                 [(if goes-again :info :warn) ::beta/rejected-rows
                  {:user-id user :token-id token-id :table "topics" :reason reason
                   :keys (mapv #(array-map "id" %) ids) :count (count ids) :goes-again goes-again}])]
      (testing "a later round of the same upload can help a row with no parent, and not a row with a bad value"
        (is (= #{(line "parent-deleted" orphans true)
                 (line "invalid:23514" [bad-value] false)}
               (set (:lines (upload browser {}))))))
      (testing "after the last round, each row is refused for good"
        (is (= #{(line "parent-deleted" orphans false)
                 (line "invalid:23514" [bad-value] false)}
               (set (:lines (upload browser {:keep_place true}))))))
      (testing "the early upload only asks for the places, and each row goes again"
        (is (every? (fn [[level _ data]] (and (= :info level) (:goes-again data)))
              (:lines (upload browser {:deleting [5] :keep_place true})))))
      (testing "the log has no text of the person"
        (is (not (str/includes? (pr-str (:lines (upload browser {}))) "Secret"))))
      (testing "an upload with no refusal writes no line"
        (is (= [] (:lines (post! browser "/api/sync/upload" {:base 0 :rows [(topic-row (+ start 3) "Good")]})))))
      (testing "a Local Install is not part of the beta"
        (is (= [] (:lines (upload (sign-in! user "desktop") {}))))))))

(deftest a-file-that-does-not-fit-in-the-storage-is-in-the-log
  ;; The browser sends no row before its file is on the server, so no upload names this row.
  (when (db-up?)
    (let [user (user!)
          {:keys [token-id] :as browser} (sign-in! user "web")
          sha (desktop-auth/sha256-hex "Secret file")
          send! (fn [sign-in] ((juxt :status :lines) (ask! sign-in :put (str "/api/sync/blob/" sha) "Secret file")))]
      (is (= [200 []] (send! browser)))
      (one "UPDATE users SET quota_bytes = 1 WHERE id = ?" user)
      (is (= [413 [[:warn ::beta/rejected-file {:user-id user :token-id token-id :reason "storage-quota" :sha256 sha :bytes 11}]]]
             (send! browser)))
      (testing "a Local Install is not part of the beta"
        (is (= [413 []] (send! (sign-in! user "desktop"))))))))

;; ── The changes that a browser lost ────────────────────────────────

(deftest each-conflict-row-that-a-browser-reports-is-in-the-log
  (when (db-up?)
    (let [user (user!)
          {:keys [token-id] :as browser} (sign-in! user "web")
          report (fn [rows] (post! browser "/api/sync/conflicts" {:rows rows}))
          {:keys [status lines]} (report [{:t "topics" :k {:id 7} :reason "newer-elsewhere"}
                                          {:t "topics" :k {:id 8} :reason "newer-elsewhere"}
                                          {:t "settings" :k {:user_id user :key "theme"} :reason "deleted-elsewhere"}])]
      (is (= 200 status))
      (is (= #{[:warn ::beta/conflict-rows {:user-id user :token-id token-id :table "topics" :reason "newer-elsewhere"
                                            :keys [{"id" 7} {"id" 8}] :count 2}]
               [:warn ::beta/conflict-rows {:user-id user :token-id token-id :table "settings" :reason "deleted-elsewhere"
                                            :keys [{"user_id" user "key" "theme"}] :count 1}]}
             (set lines)))
      (testing "a list that is not one of rows writes nothing"
        (doseq [bad [nil "topics" [1] [{:t "users" :k {:id 7} :reason "x"}] [{:t "topics" :k 7 :reason "x"}]
                     [{:t "topics" :k {:id 7}}] (repeat 501 {:t "topics" :k {:id 7} :reason "x"})]]
          (is (= [400 []] ((juxt :status :lines) (report bad))) (pr-str (if (sequential? bad) (take 2 bad) bad)))))
      (testing "it needs a token"
        (is (= 401 (:status (post! {:token "none"} "/api/sync/conflicts" {:rows []}))))))))

;; ── The daily comparison of the row counts ─────────────────────────

(defn- topic! [user title]
  (:id (one "INSERT INTO topics (user_id, title) VALUES (?, ?) RETURNING id" user title)))

(defn- in-sync!
  "What a browser sends that just took everything of the account: the counts of three of
   its tables, and the end of its window.
   Post: every later write is at or above `:to`."
  [topics]
  (let [written (:x (one "SELECT pg_current_xact_id()::text::bigint AS x"))
        deadline (+ (System/currentTimeMillis) 20000)]
    ;; Another session can hold the window back.
    (while (and (<= (server/snapshot-xmin db/ds) written) (< (System/currentTimeMillis) deadline))
      (Thread/sleep 20))
    {:to (server/snapshot-xmin db/ds) :counts {:topics topics :flashcards 0 :settings 0}}))

(defn- lose!
  "Delete a topic with no trigger, so nothing says that it is gone."
  [id]
  (jdbc/with-transaction [tx db/ds]
    (jdbc/execute! tx ["SET LOCAL session_replication_role = replica"])
    (jdbc/execute! tx ["DELETE FROM topics WHERE id = ?" id])))

(deftest the-counts-of-a-browser-are-compared-with-those-of-the-server
  (when (db-up?)
    (let [user (user!)
          {:keys [token-id] :as browser} (sign-in! user "web")
          send! (fn [body] ((juxt :status :json :lines) (post! browser "/api/sync/counts" body)))
          _ (topic! user "One")
          two (topic! user "Two")
          body (in-sync! 2)]
      (testing "the same numbers"
        (is (= [200 {:compared true} [[:info ::beta/counts-agree {:user-id user :token-id token-id :rows 2}]]] (send! body))))
      (testing "a row that is only on one side is in the log, as [the browser, the server]"
        (is (= [200 {:compared true} [[:warn ::beta/counts-differ {:user-id user :token-id token-id :tables {"topics" [3 2]}}]]]
               (send! (assoc-in body [:counts :topics] 3))))
        (lose! two)
        (is (= [200 {:compared true} [[:warn ::beta/counts-differ {:user-id user :token-id token-id :tables {"topics" [2 1]}}]]]
               (send! body))))
      (testing "a row of the account at or above the window: the counts say nothing, and the browser tries again later"
        (let [added (topic! user "Three")]
          (is (= [200 {:compared false} []] (send! body)))
          (testing "and so does a delete"
            (let [body (in-sync! 2)]
              (one "DELETE FROM topics WHERE id = ?" added)
              (is (= [200 {:compared false} []] (send! body)))))))
      (testing "a change of another account counts for nothing"
        (let [body (in-sync! 1)]
          (topic! (user!) "Not mine")
          (is (= [200 {:compared true}] (take 2 (send! body))))))
      (testing "a body with no counts or no window is refused"
        (doseq [bad [{} (dissoc body :to) (dissoc body :counts) (assoc body :counts {})
                     (assoc body :counts {:users 1}) (assoc body :counts {:topics "2"})]]
          (is (= [400 []] ((juxt :status :lines) (post! browser "/api/sync/counts" bad))) (pr-str bad)))))))

;; ── The setting and the link ───────────────────────────────────────

(defn- follows [user]
  (:n (one "SELECT count(*) AS n FROM user_events WHERE user_id = ? AND event_type = 'browser_app_followed'" user)))

(deftest the-first-time-that-an-account-follows-the-link-is-recorded
  (when (db-up?)
    (let [user (user!)
          follow! (fn [] (tel/with-signals (beta/followed! user)))
          line? (fn [{:keys [signals]}] (some #(= [::beta/first-follow {:user-id user}] [(:id %) (:data %)]) signals))]
      (is (line? (follow!)))
      (is (= 1 (follows user)))
      (testing "the second time changes nothing, so the date stays"
        (let [at (:created_at (one "SELECT created_at FROM user_events WHERE user_id = ? AND event_type = 'browser_app_followed'" user))]
          (is (not (line? (follow!))))
          (is (= [1 at] [(follows user)
                         (:created_at (one "SELECT created_at FROM user_events WHERE user_id = ? AND event_type = 'browser_app_followed'" user))]))))
      (testing "two clicks at the same moment are one"
        (let [other (user!)]
          (run! deref (doall (repeatedly 8 #(future (beta/followed! other)))))
          (is (= 1 (follows other)))))
      (testing "a failure is in the log, and the page does not see it"
        (is (some #(= ::beta/followed (:id %)) (:signals (tel/with-signals (beta/followed! -1)))))))))

(deftest the-setting-is-off-until-the-reader-turns-it-on
  (when (db-up?)
    (let [user (user!)]
      (is (false? (settings/get-try-browser-app user)))
      (is (= {:success true} (settings/save-try-browser-app user true)))
      (is (true? (settings/get-try-browser-app user)))
      (settings/save-try-browser-app user false)
      (is (false? (settings/get-try-browser-app user))))))
