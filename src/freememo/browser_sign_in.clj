(ns freememo.browser-sign-in
  "Browser Sign-in: the right of one browser to sync one account. It needs no
   Sync License (`sync-server/with-access`).

   The page at `/app/` keeps the account's data in the browser and syncs it with a
   token, as a Local Install does. The token is a row of `desktop_tokens` of kind
   `web`. These routes make one, list them and end them.

   | Route                          | Takes                 | Does                                      |
   |--------------------------------|-----------------------|-------------------------------------------|
   | GET  /app/sign-in              | nothing               | the sign-in page, and then back to `/app/` |
   | POST /api/web/token            | the web session       | a token in place of the old one, and the cookie |
   | POST /api/web/sign-out         | the token, if any     | ends the token, the session, the cookie   |
   | GET  /api/web/sign-ins         | the token or session  | the browsers of the account               |
   | POST /api/web/sign-ins/revoke  | the token or session  | revokes one, and answers with the rest    |

   **The cookie** holds the id of the token's row, never the token. A browser can
   delete the data of a page and keep the cookies. So the cookie with no data tells
   the page that this happened."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [freememo.commands :as commands]
            [freememo.config :as config]
            [freememo.db :as db]
            [freememo.desktop-auth :as desktop-auth]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(def cookie-name "freememo-browser")

(def ^:private cookie-seconds
  "400 days, the longest life that a browser gives a cookie."
  (* 400 24 60 60))

(defn- cookie [value max-age]
  {cookie-name {:value value :max-age max-age :path "/" :http-only true :same-site :lax
                :secure (config/cookie-secure?)}})

(defn- json-response [status body]
  {:status status
   :headers {"Content-Type" "application/json" "Cache-Control" "no-store"}
   :body (json/generate-string body)})

(def ^:private unauthorized (json-response 401 {:error "unauthorized"}))

(defn browser-name
  "A name for the browser that sent `user-agent`, such as \"Chrome on Linux\".
   Post: \"Browser\" when the header names no browser that this knows."
  [user-agent]
  (let [named (fn [pairs] (some (fn [[mark name]] (when (str/includes? (str user-agent) mark) name)) pairs))
        ;; The first match wins: Edge also says Chrome, and Chrome also says Safari.
        browser (named [["Edg" "Edge"] ["OPR/" "Opera"] ["SamsungBrowser/" "Samsung Internet"]
                        ["Firefox/" "Firefox"] ["FxiOS/" "Firefox"]
                        ["Chrome/" "Chrome"] ["CriOS/" "Chrome"] ["Safari/" "Safari"]])
        system (named [["Android" "Android"] ["iPhone" "iPhone"] ["iPad" "iPad"] ["Windows" "Windows"]
                       ["CrOS" "ChromeOS"] ["Mac OS X" "Mac"] ["Linux" "Linux"]])]
    (cond (and browser system) (str browser " on " system)
          browser browser
          :else "Browser")))

(defn- refresh-settings!
  "Make the open Settings pages of the account read its sign-ins again."
  [user-id]
  (commands/bump-channels! user-id #{:desktop-mutations}))

(defn token-handler
  "POST /api/web/token — trade the web session for a token.
   `account` in the body is the account whose data this browser holds. A browser
   with no data sends none.
   Post: 200 with the token and the account, and the cookie. With `account`, the
         answer also has a new id block: a browser with no data takes its first
         block after the first download.
         A token that the request carries is revoked, because the new one replaces
         it in this browser.
         401 without a session. 409 `other-account`, with the name of the session's
         account and no token, when `account` is a different one: the data of two
         accounts never mixes in one browser."
  [request]
  (let [user-id (get-in request [:session :user-id])
        username (when user-id
                   (:username (jdbc/execute-one! db/ds ["SELECT username FROM users WHERE id = ?" user-id] opts)))
        {:strs [account]} (desktop-auth/request-params request)]
    (cond
      (nil? user-id) unauthorized
      ;; The account is gone. With its session, `/` would show no sign-in form.
      (nil? username) (assoc unauthorized :session nil)
      (and account (not= account user-id)) (json-response 409 {:error "other-account" :username username})
      :else
      (let [device (browser-name (get-in request [:headers "user-agent"]))
            replaced (desktop-auth/bearer-token request)
            [{:keys [token token-id]} block]
            (jdbc/with-transaction [tx db/ds]
              (let [sign-in (desktop-auth/mint-token! tx user-id "web" device request)]
                [sign-in (when account (desktop-auth/allocate-block! tx user-id (:token-id sign-in)))]))]
        (when (desktop-auth/browser? replaced)
          (desktop-auth/revoke-token! (:user-id replaced) (:token-id replaced))
          (refresh-settings! (:user-id replaced)))
        (refresh-settings! user-id)
        (assoc (json-response 200 (cond-> {:access_token token :user_id user-id :username username}
                                    block (assoc :id_block block)))
          :cookies (cookie (str token-id) cookie-seconds))))))

(defn sign-out-handler
  "POST /api/web/sign-out — end the Browser Sign-in of the token, the web session
   and the cookie. The session ends too, because it could trade itself for a new
   token at the next start.
   Post: 200, also when the token is revoked already."
  [request]
  (when-let [{:keys [user-id token-id]} (desktop-auth/requester request)]
    (when token-id
      (desktop-auth/revoke-token! user-id token-id)
      (refresh-settings! user-id)))
  (assoc (json-response 200 {:ok true})
    :cookies (cookie "" 0)
    :session nil))

(defn- sign-ins
  "The live Browser Sign-ins of the account, the last used first."
  [{:keys [user-id token-id]}]
  (mapv (fn [{:keys [id device_name last_used_ms]}]
          {:id id :name device_name :last_used_ms last_used_ms :current (= id token-id)})
    (jdbc/execute! db/ds ["SELECT id, device_name, (extract(epoch FROM last_used_at) * 1000)::bigint AS last_used_ms
                           FROM desktop_tokens
                           WHERE user_id = ? AND kind = 'web' AND revoked_at IS NULL
                           ORDER BY desktop_tokens.last_used_at DESC NULLS LAST, created_at DESC, id" user-id] opts)))

(defn list-handler
  "GET /api/web/sign-ins. `current` marks the browser that asks."
  [request]
  (if-let [requester (desktop-auth/requester request)]
    (json-response 200 {:sign_ins (sign-ins requester)})
    unauthorized))

(defn revoke-handler
  "POST /api/web/sign-ins/revoke, with the `id` of a sign-in of this account.
   Post: 200 with the browsers that are left."
  [request]
  (let [{:keys [user-id] :as requester} (desktop-auth/requester request)
        {:strs [id]} (desktop-auth/request-params request)]
    (cond
      (nil? requester) unauthorized
      (not (integer? id)) (json-response 400 {:error "bad-id"})
      :else (do (desktop-auth/revoke-token! user-id id)
                (refresh-settings! user-id)
                (json-response 200 {:sign_ins (sign-ins requester)})))))

(defn sign-in-page-handler
  "GET /app/sign-in — send the browser to the sign-in page, which is `/`, and
   remember that it came from `/app/`. A browser with a session goes back at once,
   because `/` shows no sign-in form then."
  [request]
  (let [session (:session request)]
    (if (:user-id session)
      {:status 302 :headers {"Location" desktop-auth/app-path "Cache-Control" "no-store"}}
      {:status 302 :headers {"Location" "/" "Cache-Control" "no-store"}
       :session (assoc session :desktop-return desktop-auth/app-path)})))
