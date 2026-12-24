(ns freememo.browser-sign-in-test
  "Browser Sign-in: the token that one browser syncs with, its cookie, its row
   in Settings, and the way back to `/app/` after a sign-in. Needs PostgreSQL
   with the server schema; the database tests skip when it is down."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.ai-proxy :as ai-proxy]
            [freememo.api :as api]
            [freememo.auth :as auth]
            [freememo.browser-sign-in :as browser]
            [freememo.credits :as credits]
            [freememo.db :as db]
            [freememo.desktop-auth :as desktop-auth]
            [freememo.desktop-license :as license]
            [freememo.google-oauth :as google-oauth]
            [freememo.browser-beta :as beta]
            [freememo.sync-server :as sync-server]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [taoensso.telemere :as tel])
  (:import (java.io ByteArrayInputStream)
           (java.sql Timestamp)
           (java.time Duration Instant)))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(def ^:private chrome-on-linux
  "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/143.0.0.0 Safari/537.36")

(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))

(defn- db-up? []
  (try (one "SELECT 1 FROM desktop_tokens LIMIT 1") true (catch Exception _ false)))

(defn- user! []
  (one "INSERT INTO users (username) VALUES (?) RETURNING id, username" (str "browser-" (System/nanoTime))))

(defn- call
  "The answer of the app's routes to one request, with its JSON body read.
   `:session` is the web session, `:token` goes out as a bearer token, and `:cookie`
   is the value of the cookie of `/app/`."
  [method uri & {:keys [session token body cookie]}]
  (let [response (api/api-routes
                   {:request-method method :uri uri :session session
                    :cookies (if cookie {browser/cookie-name {:value cookie}} {})
                    :headers (cond-> {"content-type" "application/json" "user-agent" chrome-on-linux}
                               token (assoc "authorization" (str "Bearer " token)))
                    :body (some-> body json/generate-string (.getBytes "UTF-8") ByteArrayInputStream.)})]
    (assoc response :json (when (string? (:body response))
                            (try (json/parse-string (:body response) true) (catch Exception _ nil))))))

(defn- sign-in!
  "A Browser Sign-in of `user`: the answer of the token route."
  [user & [body]]
  (call :post "/api/web/token" :session {:user-id (:id user)} :body (or body {})))

(defn- token-of [response] (get-in response [:json :access_token]))

(defn- cookie-of [response] (get-in response [:cookies browser/cookie-name :value]))

(defn- live?
  "True while the server takes `token`. This call is a use of the token."
  [token]
  (= 200 (:status (call :post "/api/sync/meta" :token token :body {:protocol 1}))))

;; ── The token ──────────────────────────────────────────────────────

(deftest a-web-session-gets-a-token-of-kind-web
  (when (db-up?)
    (let [user (user!)
          response (sign-in! user)
          row (one "SELECT id, user_id, kind, device_name FROM desktop_tokens WHERE token_hash = ?"
                (desktop-auth/sha256-hex (token-of response)))]
      (is (= 200 (:status response)))
      (is (= {:user_id (:id user) :username (:username user)}
             (select-keys (:json response) [:user_id :username])))
      (is (= {:user_id (:id user) :kind "web" :device_name "Chrome on Linux"} (dissoc row :id)))
      (is (= "no-store" (get-in response [:headers "Cache-Control"])))
      (testing "the cookie lives long, no script reads it, and it holds the row id and not the token"
        (let [cookie (get-in response [:cookies browser/cookie-name])]
          (is (str/starts-with? (:value cookie) (str (:id row) ".")))
          (is (= {:http-only true :same-site :lax :path "/"} (select-keys cookie [:http-only :same-site :path])))
          (is (< (* 365 24 3600) (:max-age cookie))))
        (is (not (str/includes? (pr-str (:cookies response)) (token-of response))))))))

(deftest a-browser-with-no-web-session-gets-no-token
  (is (= 401 (:status (call :post "/api/web/token" :session {} :body {}))))
  (when (db-up?)
    (testing "a token does not mint a token"
      (is (= 401 (:status (call :post "/api/web/token" :token (token-of (sign-in! (user!))) :body {})))))
    (testing "the session of an account that is gone ends, so the sign-in page can show its form"
      (let [response (call :post "/api/web/token" :session {:user-id -1} :body {})]
        (is (= 401 (:status response)))
        (is (= [:session nil] (find response :session)))))))

(deftest a-browser-that-holds-an-account-names-it
  (when (db-up?)
    (let [ada (user!) bob (user!)]
      (testing "the same account gets a new token and a new id block"
        (let [response (sign-in! ada {:account (:id ada)})
              {:keys [start end]} (get-in response [:json :id_block])]
          (is (= 200 (:status response)))
          (is (< 1099511627775 start end))
          (is (= (:id ada) (:user_id (one "SELECT user_id FROM id_blocks WHERE block_start = ?" start))))))
      (testing "another account gets its name, and no token"
        (let [response (sign-in! bob {:account (:id ada)})]
          (is (= 409 (:status response)))
          (is (= {:error "other-account" :username (:username bob)} (:json response)))
          (is (zero? (:n (one "SELECT count(*) AS n FROM desktop_tokens WHERE user_id = ?" (:id bob))))))))))

(deftest a-browser-has-a-name-that-a-person-knows
  (doseq [[agent name]
          {chrome-on-linux "Chrome on Linux"
           "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/143.0.0.0 Safari/537.36 Edg/143.0.0.0" "Edge on Windows"
           "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/26.1 Safari/605.1.15" "Safari on Mac"
           "Mozilla/5.0 (iPhone; CPU iPhone OS 18_7 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) CriOS/143.0.0.0 Mobile/15E148 Safari/604.1" "Chrome on iPhone"
           "Mozilla/5.0 (Android 15; Mobile; rv:145.0) Gecko/145.0 Firefox/145.0" "Firefox on Android"
           "curl/8.15.0" "Browser"
           nil "Browser"}]
    (is (= name (browser/browser-name agent)))))

;; ── The report of a page that stopped ─────────────────────────────

(deftest a-browser-with-no-web-session-can-report-that-the-browser-app-stopped
  (let [report (fn [cookie]
                 (tel/with-signals false true
                   (api/api-routes
                     {:request-method :post :uri "/api/client-reactor-failure" :session {}
                      :cookies (if cookie {browser/cookie-name {:value cookie}} {})
                      :params {"app" "browser" "termination" "no-start" "message" "refused"}})))
        users (fn [{:keys [signals]}]
                (map #(get-in % [:data :user-id])
                  (filter #(= :freememo.client-failure-http/client-reactor-failure (:id %)) signals)))]
    (testing "with no cookie, the server does not know the browser and writes nothing"
      (let [answer (report nil)]
        (is (= 401 (:status (:value answer))))
        (is (empty? (users answer)))))
    (when (db-up?)
      (let [user (user!)
            cookie (cookie-of (sign-in! user))
            forged (str/replace cookie #"\..*" (str "." (apply str (repeat 32 "0"))))]
        (testing "the cookie names the account in the log"
          (let [answer (report cookie)]
            (is (= 202 (:status (:value answer))))
            (is (= [(:id user)] (users answer)))))
        (testing "a cookie with another hash names no account"
          (is (= 401 (:status (:value (report forged))))))
        (testing "the cookie of a sign-in that ended names no account"
          (one "UPDATE desktop_tokens SET revoked_at = now() WHERE user_id = ? RETURNING id" (:id user))
          (is (= 401 (:status (:value (report cookie))))))))))

;; ── The license ────────────────────────────────────────────────────

(defn- license-state! [user state]
  (case state
    :never-signed-in nil
    :trial-ended (one "INSERT INTO desktop_accounts (user_id, scm, trial_started_at) VALUES (?, 'x', ?) RETURNING user_id"
                   (:id user) (Timestamp/from (.minus (Instant/now) (Duration/ofDays 400))))
    :trial (one "INSERT INTO desktop_accounts (user_id, scm) VALUES (?, 'x') RETURNING user_id" (:id user))
    :licensed (one "INSERT INTO desktop_licenses (user_id, source) VALUES (?, 'credits') RETURNING id" (:id user))))

(defn- ai-status [token credits?]
  (with-redefs [ai-proxy/allowed-models (constantly #{"a-model"})
                ai-proxy/forward (fn [_ _ _] {:status 200 :body "forwarded"})
                credits/check-cost-billed-balance! (constantly (if credits? {:ok true} {:ok false :error "No credits."}))]
    (:status (call :post "/api/desktop/ai/chat/completions" :token token :body {:model "a-model"}))))

(deftest a-browser-syncs-and-reaches-ai-in-every-license-state
  (when (db-up?)
    (doseq [open? [true false]
            state [:never-signed-in :trial-ended :trial :licensed]]
      (testing (str state (if open? ", with the trial open to all" ", with the 60-day trial"))
        (with-redefs [license/trial-open? open?]
          (let [user (user!)
                _ (license-state! user state)
                token (token-of (sign-in! user))
                meta (call :post "/api/sync/meta" :token token :body {:protocol 1})]
            (is (= [200 "full"] [(:status meta) (get-in meta [:json :sync])]))
            (is (= 200 (:status (call :post "/api/sync/graves" :token token :body {}))))
            (is (= 200 (:status (call :post "/api/sync/upload" :token token :body {:rows []}))))
            (is (= 200 (:status (call :post "/api/sync/download" :token token :body {:from 0}))))
            (is (= [200 402] [(ai-status token true) (ai-status token false)]) "the credits still decide")))))
    (testing "the license still decides for a Computer Sign-in"
      (with-redefs [license/trial-open? false]
        (let [user (user!)]
          (license-state! user :trial-ended)
          (one "INSERT INTO desktop_tokens (user_id, token_hash) VALUES (?, ?) RETURNING id"
            (:id user) (desktop-auth/sha256-hex (str "computer-" (:id user))))
          (is (= 403 (:status (call :post "/api/sync/download" :token (str "computer-" (:id user)) :body {:from 0}))))
          (is (= 403 (ai-status (str "computer-" (:id user)) true))))))))

(deftest a-browser-does-not-start-the-trial-of-the-sync-license
  (when (db-up?)
    (let [user (user!)
          trial-start #(:trial_started_at (one "SELECT trial_started_at FROM desktop_accounts WHERE user_id = ?" (:id user)))]
      (call :post "/api/sync/meta" :token (token-of (sign-in! user)) :body {:protocol 1})
      (is (nil? (trial-start)))
      (testing "the first Computer Sign-in starts it"
        (desktop-auth/start-trial! db/ds (:id user))
        (let [started (trial-start)]
          (is (some? started))
          (desktop-auth/start-trial! db/ds (:id user))
          (is (= started (trial-start)) "and the second one does not start it again"))))))

(deftest a-sync-tells-the-browser-that-the-web-session-is-of-another-account
  (when (db-up?)
    (let [ada (user!) bob (user!)
          token (token-of (sign-in! ada))
          other-session (fn [token session]
                          (let [response (call :post "/api/sync/meta" :token token :session session :body {:protocol 1})]
                            [(:status response) (get-in response [:json :other_session])]))]
      (is (= [200 (:username bob)] (other-session token {:user-id (:id bob)})))
      (is (= [200 nil] (other-session token {:user-id (:id ada)})))
      (is (= [200 nil] (other-session token nil)))
      (testing "a computer has no web session, and its answer says nothing of one"
        (let [desktop (:token (desktop-auth/mint-token! db/ds (:id ada) "desktop" "Laptop" {}))]
          (is (= [200 nil] (other-session desktop {:user-id (:id bob)}))))))))

(deftest a-new-token-replaces-the-one-that-the-browser-had
  (when (db-up?)
    (let [ada (user!) bob (user!)
          first-token (token-of (sign-in! ada))
          elsewhere (token-of (sign-in! ada))]
      (testing "an answer with no token ends nothing"
        (is (= 409 (:status (call :post "/api/web/token" :token first-token :session {:user-id (:id bob)}
                              :body {:account (:id ada)}))))
        (is (live? first-token)))
      (let [replaced (call :post "/api/web/token" :token first-token :session {:user-id (:id bob)} :body {})]
        (is (= (:id bob) (get-in replaced [:json :user_id])))
        (is (live? (token-of replaced))))
      (is (not (live? first-token)))
      (is (live? elsewhere) "the other browsers of the account stay signed in")
      (testing "a computer does not end with it"
        (let [desktop (:token (desktop-auth/mint-token! db/ds (:id ada) "desktop" "Laptop" {}))]
          (call :post "/api/web/token" :token desktop :session {:user-id (:id ada)} :body {})
          (is (live? desktop)))))))

;; ── A browser that deleted its copy of the data ────────────────────

(def ^:private last-use (Instant/parse "2026-12-20T10:30:00Z"))
(def ^:private last-use-ms (.toEpochMilli last-use))

(defn- lose-data!
  "The browser that got `response` from the token route synced at `last-use`. Then it lost its
   data, but not its cookie.
   Post: {:token :token-id :cookie}."
  [response]
  (let [token (token-of response)]
    {:token token :cookie (cookie-of response)
     :token-id (:id (one "UPDATE desktop_tokens SET last_used_at = ? WHERE token_hash = ? RETURNING id"
                      (Timestamp/from last-use) (desktop-auth/sha256-hex token)))}))

(defn- deleted-copy [user] (lose-data! (sign-in! user)))

(defn- start
  "The answer of the token route to a browser that starts. `user` has the web session, or nil.
   With no `body`, the browser has no data."
  [user cookie & [body]]
  (call :post "/api/web/token" :session (if user {:user-id (:id user)} {}) :cookie cookie :body (or body {:empty true})))

(defn- forged-cookies
  "Values that name the sign-in of `cookie`, and that the server did not make."
  [cookie]
  (let [[id proof] (str/split cookie #"\.")]
    [id (str id ".") (str id "." (str/reverse proof)) (str "99999999999999999999." proof) "x" ""]))

(deftest a-browser-that-deleted-its-copy-learns-when-it-last-synced
  (when (db-up?)
    (let [ada (user!) bob (user!)]
      (testing "the time is the last use of the old token, and the new token ends the old one"
        (let [old (deleted-copy ada)
              elsewhere (token-of (sign-in! ada))
              response (start ada (:cookie old))]
          (is (= [200 last-use-ms] [(:status response) (get-in response [:json :deleted_copy_ms])]))
          (is (not (live? (:token old))))
          (is (live? (token-of response)))
          (is (live? elsewhere) "the other browsers of the account stay signed in")
          (testing "and the next start with the new cookie names the new token"
            (is (not= (:cookie old) (cookie-of response))))))
      (testing "a token that was revoked before the deletion still has the time"
        (let [old (deleted-copy ada)]
          (one "UPDATE desktop_tokens SET revoked_at = now() WHERE token_hash = ? RETURNING id" (desktop-auth/sha256-hex (:token old)))
          (is (= last-use-ms (get-in (start ada (:cookie old)) [:json :deleted_copy_ms])))))
      (testing "another account hears nothing of the deleted copy, and the old token ends too"
        (let [old (deleted-copy ada)
              response (start bob (:cookie old))]
          (is (= 200 (:status response)))
          (is (not (contains? (:json response) :deleted_copy_ms)))
          (is (not (live? (:token old))))))
      (testing "a token with no use had no data, because the browser closed before it kept the token"
        (let [unused (sign-in! ada)
              response (start ada (cookie-of unused))]
          (is (not (contains? (:json response) :deleted_copy_ms)))
          (is (not (live? (token-of unused))))))
      (testing "a browser that holds data, and one with no cookie, hear nothing, and no token ends"
        (let [old (deleted-copy ada)]
          (doseq [response [(start ada (:cookie old) {:account (:id ada)}) (start ada (:cookie old) {}) (start ada nil)]]
            (is (= 200 (:status response)))
            (is (not (contains? (:json response) :deleted_copy_ms))))
          (is (live? (:token old)))))
      (testing "a cookie that the server did not make names no sign-in"
        (let [old (deleted-copy ada)]
          (doseq [forged (forged-cookies (:cookie old))]
            (is (not (contains? (:json (start ada forged)) :deleted_copy_ms)) forged))
          (is (live? (:token old))))))))

(defn- start-lines
  "The status of `start`, and the log lines about a deleted copy: [status [[level data] …]]."
  [& args]
  (let [{:keys [value error signals]} (tel/with-signals (apply start args))]
    (when error (throw error))
    [(:status value) (for [{:keys [id level data]} signals :when (= ::beta/deleted-copy id)] [level data])]))

(deftest a-deleted-copy-is-one-line-in-the-log
  (when (db-up?)
    (let [ada (user!) bob (user!)
          line (fn [user old] [:warn {:user-id (:id user) :token-id (:token-id old) :last-used last-use}])]
      (testing "the line names the older sign-in and its last use, and nothing else"
        (let [old (deleted-copy ada)]
          (is (= [200 [(line ada old)]] (start-lines ada (:cookie old))))
          (testing "when the answer is lost, the browser asks again with the old cookie. It hears the time again, with no second line"
            (is (= [200 []] (start-lines ada (:cookie old))))
            (is (= last-use-ms (get-in (start ada (:cookie old)) [:json :deleted_copy_ms]))))))
      (testing "with no web session, the line comes at the sign-in and not before it"
        (let [old (deleted-copy ada)]
          (is (= [401 []] (start-lines nil (:cookie old))))
          (is (= [401 []] (start-lines nil (:cookie old))) "also at the next start")
          (is (= [200 [(line ada old)]] (start-lines ada (:cookie old))))))
      (testing "a sign-in of another account: the line names the account of the deleted copy"
        (let [old (deleted-copy ada)]
          (is (= [200 [(line ada old)]] (start-lines bob (:cookie old))))))
      (testing "a sign-in that was revoked before the deletion"
        (let [old (deleted-copy ada)]
          (desktop-auth/revoke-token! (:id ada) (:token-id old))
          (is (= [200 [(line ada old)]] (start-lines ada (:cookie old))))))
      (testing "a second deleted copy of the same browser is a line of its own"
        (let [again (lose-data! (start ada (:cookie (deleted-copy ada))))]
          (is (= [200 [(line ada again)]] (start-lines ada (:cookie again))))))
      (testing "no line"
        (testing "at a first sign-in"
          (is (= [200 []] (start-lines ada nil))))
        (testing "after a sign-out"
          (let [signed-out (call :post "/api/web/sign-out" :token (:token (deleted-copy ada)))]
            (is (= [200 []] (start-lines ada (cookie-of signed-out))))))
        (testing "for a sign-in with no use"
          (is (= [200 []] (start-lines ada (cookie-of (sign-in! ada))))))
        (testing "for a browser that holds its data, and for a change of the account"
          (let [old (deleted-copy ada)]
            (is (= [200 []] (start-lines ada (:cookie old) {:account (:id ada)})))
            (is (= [200 []] (start-lines bob (:cookie old) {})))))
        (testing "for a cookie that the server did not make"
          (doseq [forged (forged-cookies (:cookie (deleted-copy ada)))]
            (is (= [200 []] (start-lines ada forged)) forged)))))))

(deftest the-sign-in-page-says-that-the-browser-deleted-its-copy
  (when (db-up?)
    (let [ada (user!)
          old (deleted-copy ada)
          refused (start nil (:cookie old))
          page (call :get "/app/sign-in" :session (:session refused))
          post (fn [session password]
                 (with-redefs [auth/authenticate (fn [_ password] (if (= "right" password) {:success true :user-id 7} {:success false :error "Wrong"}))]
                   (api/login-post-handler {:session session :params {"user" "ada" "password" password}})))]
      (is (= 401 (:status refused)))
      (is (= {:deleted-copy-ms last-use-ms :desktop-return "/app/"} (:session page)))
      (testing "also after a wrong password, and no more after the sign-in"
        (let [wrong (post (:session page) "wrong")]
          (is (= last-use-ms (:deleted-copy-ms (:session wrong))))
          (is (= {:user-id 7} (:session (post (:session wrong) "right"))))))
      (testing "a browser that holds data does not get the text"
        (is (nil? (:deleted-copy-ms (:session (start nil (:cookie old) {:account (:id ada)}))))))
      (is (live? (:token old)) "only a new token ends the old one"))))

;; ── Who sends a request ────────────────────────────────────────────

(deftest the-token-comes-first-and-the-session-second
  (when (db-up?)
    (let [ada (user!) bob (user!)
          ada-token (token-of (sign-in! ada))
          requester (fn [token session]
                      (:user-id (desktop-auth/requester
                                  {:session session :headers (if token {"authorization" (str "Bearer " token)} {})})))]
      (is (= (:id ada) (requester ada-token {:user-id (:id bob)})))
      (is (= (:id bob) (requester nil {:user-id (:id bob)})))
      (is (nil? (requester nil {})))
      (testing "a refused token never falls back to the session, which can be of another account"
        (is (nil? (requester "not-a-token" {:user-id (:id bob)}))))
      (testing "a proxy in front of the server can add its own Authorization header"
        (is (= (:id bob) (:user-id (desktop-auth/requester {:session {:user-id (:id bob)}
                                                            :headers {"authorization" "Basic YTpi"}})))))
      (testing "a Computer Sign-in gets nothing here, because its license check is in with-access"
        (one "INSERT INTO desktop_tokens (user_id, token_hash) VALUES (?, ?) RETURNING id"
          (:id ada) (desktop-auth/sha256-hex (str "computer-" (:id ada))))
        (is (nil? (requester (str "computer-" (:id ada)) {})))))))

(deftest the-routes-of-the-web-session-take-the-token
  (when (db-up?)
    (let [token (token-of (sign-in! (user!)))]
      (doseq [uri ["/api/media/999999999" "/api/pdf/999999999"]]
        (is (= 404 (:status (call :get uri :token token))) uri)
        (is (not= 404 (:status (call :get uri :token "not-a-token"))) uri)))))

;; ── Settings ───────────────────────────────────────────────────────

(deftest settings-lists-each-browser-sign-in-and-revokes-one
  (when (db-up?)
    (let [user (user!)
          token (token-of (sign-in! user))
          other (token-of (sign-in! user))
          sign-ins #(get-in (call :get "/api/web/sign-ins" :token token) [:json :sign_ins])]
      (one "INSERT INTO desktop_tokens (user_id, token_hash, device_name) VALUES (?, ?, 'Laptop') RETURNING id"
        (:id user) (str "laptop-" (:id user)))
      (sign-in! (user!))
      (let [[mine theirs :as rows] (sort-by (comp not :current) (sign-ins))]
        (is (= [2 true false] [(count rows) (:current mine) (:current theirs)])
          "no Computer Sign-in, and no browser of another account")
        (is (= "Chrome on Linux" (:name mine) (:name theirs)))
        (is (< (Math/abs (- (System/currentTimeMillis) (:last_used_ms mine))) 60000))
        (is (nil? (:last_used_ms theirs)) "never used yet")
        (testing "a revoke answers with the new list, and the revoked token stops working"
          (let [response (call :post "/api/web/sign-ins/revoke" :token token :body {:id (:id theirs)})]
            (is (= 200 (:status response)))
            (is (= [(:id mine)] (map :id (get-in response [:json :sign_ins]))))
            (is (= 401 (:status (call :post "/api/sync/meta" :token other :body {:protocol 1}))))))
        (testing "a browser of another account cannot revoke it"
          (call :post "/api/web/sign-ins/revoke" :token (token-of (sign-in! (user!))) :body {:id (:id mine)})
          (is (= [(:id mine)] (map :id (sign-ins)))))
        (testing "an id that is not a number is refused"
          (is (= 400 (:status (call :post "/api/web/sign-ins/revoke" :token token :body {:id "x"})))))))
    (is (= 401 (:status (call :get "/api/web/sign-ins"))))))

;; ── Sign-out ───────────────────────────────────────────────────────

(deftest sign-out-ends-the-token-the-session-and-the-cookie
  (when (db-up?)
    (let [token (token-of (sign-in! (user!)))]
      (doseq [[why bearer] [["a live token" token] ["a token that is revoked already" token] ["no token" nil]]]
        (testing why
          (let [response (call :post "/api/web/sign-out" :token bearer :session {:user-id 1})]
            (is (= 200 (:status response)))
            (is (= [:session nil] (find response :session)))
            (is (= {:value "" :max-age 0 :path "/"}
                   (select-keys (get-in response [:cookies browser/cookie-name]) [:value :max-age :path]))))
          (is (nil? (desktop-auth/bearer-token {:headers {"authorization" (str "Bearer " token)}}))))))))

;; ── The way back to /app/ ──────────────────────────────────────────

(defn- location [response] (get-in response [:headers "Location"]))

(deftest the-sign-in-page-of-the-app-comes-back-to-the-app
  (let [page (call :get "/app/sign-in" :session {})]
    (is (= [302 "/"] [(:status page) (location page)]))
    (is (= "/app/" (desktop-auth/return-path (:session page))))
    (testing "the sign-in form"
      (with-redefs [auth/authenticate (fn [_ password] (if (= "right" password) {:success true :user-id 7} {:success false :error "Wrong"}))]
        (let [post (fn [session password]
                     (api/login-post-handler {:session session :params {"user" "ada" "password" password}}))
              wrong (post (:session page) "wrong")
              empty-form (post (:session wrong) "")
              right (post (:session empty-form) "right")]
          (is (= ["/" "/" "/app/"] (map location [wrong empty-form right])))
          (is (= {:user-id 7} (:session right)) "the return path is spent"))))
    (testing "Google sign-in, also after an attempt that failed"
      (with-redefs [google-oauth/configured? (constantly true)
                    google-oauth/auth-url identity
                    google-oauth/exchange-code (fn [code] (if (= "good" code) {:sub "1" :email "a@example.org"} (throw (ex-info "refused" {}))))
                    google-oauth/find-or-create-user (fn [& _] {:user-id 8 :new? false})
                    db/grant-signup-credits! (constantly nil)]
        (let [start (fn [session] (:session (api/google-auth-handler {:session session})))
              back (fn [session params] (api/google-callback-handler {:session session :params params}))
              started (start (:session page))
              failures [(back started {"code" "good" "state" "not mine"})
                        (back started {"code" "" "state" (:oauth-state started)})
                        (back started {"code" "bad" "state" (:oauth-state started)})]]
          (doseq [failure failures]
            (is (= "/" (location failure)))
            (is (string? (:auth-error (:session failure))))
            (let [again (start (:session failure))
                  done (back again {"code" "good" "state" (:oauth-state again)})]
              (is (= "/app/" (location done)))
              (is (= 8 (:user-id (:session done)))))))))
    (testing "a person who is signed in goes back at once"
      (is (= "/app/" (location (call :get "/app/sign-in" :session {:user-id 7})))))))

(deftest only-two-return-paths-are-accepted
  (is (= "/desktop/authorize?a=1" (desktop-auth/return-path {:desktop-return "/desktop/authorize?a=1"})))
  (doseq [path ["//evil.example" "https://evil.example/app/" "/app/../settings" "/app/sign-in" "/app" "/app/?x=1" "/settings" "" nil 7]]
    (is (= "/" (desktop-auth/return-path {:desktop-return path})) (pr-str path))))
