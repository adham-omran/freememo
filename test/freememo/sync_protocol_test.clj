(ns freememo.sync-protocol-test
  "The Sync Protocol (CONTEXT.md). freememo.net refuses a different number on
   sync, sign-in and the AI proxy with one 409 answer, and answers the same
   number normally. It also refuses a request that says its body is a form.
   Needs PostgreSQL with the server schema; the database tests skip when it is
   down."
  (:require [clojure.test :refer [deftest is testing]]
            [cheshire.core :as json]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [ring.middleware.multipart-params :refer [wrap-multipart-params]]
            [ring.middleware.params :refer [wrap-params]]
            [freememo.account-transfer-format :as fmt]
            [freememo.ai-proxy :as ai-proxy]
            [freememo.db :as db]
            [freememo.desktop-auth :as auth]
            [freememo.desktop-version :as desktop-version]
            [freememo.sync-server :as server])
  (:import [java.io ByteArrayInputStream]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})
(def ^:private header "x-freememo-sync-protocol")

(deftest the-protocol-is-compared-as-one-plain-number
  (is (nil? (desktop-version/protocol-error desktop-version/sync-protocol)))
  (is (= "update-required" (desktop-version/protocol-error (dec desktop-version/sync-protocol))))
  (is (= "server-outdated" (desktop-version/protocol-error (inc desktop-version/sync-protocol))))
  (is (= "server-outdated" (desktop-version/protocol-error nil))))

(deftest a-request-without-a-number-passes-unless-it-sends-the-retired-major
  (is (nil? (auth/protocol-refusal {:headers {}} nil)))
  (is (= 409 (:status (auth/protocol-refusal {:headers {"x-freememo-major" "1"}} nil)))
    "an old Local Install sends the major header and no Sync Protocol"))

(deftest a-table-does-not-change-its-number-in-one-protocol
  ;; An installed app counts in its own list when it asks for topics from a given id
  ;; (`sync-client/server-places`). A new table before `topics` needs a new protocol, or
  ;; the app takes each topic for one that the server does not have.
  (is (= [1 2] [desktop-version/sync-protocol (.indexOf ^java.util.List fmt/synced-tables :topics)])))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1 FROM desktop_tokens LIMIT 1"]) true (catch Exception _ false)))

(defn- account! []
  (let [u (:id (jdbc/execute-one! db/ds ["INSERT INTO users (username) VALUES (?) RETURNING id"
                                         (str "protocol-" (System/nanoTime))] opts))
        token (str "protocol-token-" u "-" (System/nanoTime))]
    (jdbc/execute! db/ds ["INSERT INTO desktop_tokens (user_id, token_hash) VALUES (?, ?)" u (auth/sha256-hex token)])
    (jdbc/execute! db/ds ["INSERT INTO desktop_accounts (user_id, scm) VALUES (?, 'protocol')" u])
    token))

(defn- json-body [body]
  (ByteArrayInputStream. (.getBytes (json/generate-string body) "UTF-8")))

(defn- request [token protocol body]
  {:request-method :post
   :uri "/api/desktop/ai/chat/completions"
   :headers (cond-> {"authorization" (str "Bearer " token)}
              protocol (assoc header (str protocol)))
   :body (some-> body json-body)})

(deftest sync-and-the-ai-proxy-refuse-a-different-protocol
  (when (db-up?)
    (let [token (account!)
          mine desktop-version/sync-protocol]
      (doseq [other [(dec mine) (inc mine)]]
        (testing (str "protocol " other)
          (let [meta (server/meta-handler (request token other {}))
                download (server/download-handler (request token other {:from 0}))
                ai (ai-proxy/post-handler (request token other {:model "x"}))]
            (is (= [409 409 409] (map :status [meta download ai])))
            (is (= (:body meta) (:body download) (:body ai))
              "one answer on every path"))))
      (testing "the same protocol works"
        (let [meta (server/meta-handler (request token mine {}))
              ai (ai-proxy/post-handler (request token mine nil))]
          (is (= 200 (:status meta)))
          (is (= mine (get (json/parse-string (:body meta)) "protocol")))
          (is (= 400 (:status ai)) "past the protocol gate, then the empty body is rejected"))))))

(deftest a-body-that-the-form-parser-reads-is-refused
  ;; The two Ring parsers run before every route, as in `prod`, and empty the
  ;; body. The route then saw no fields: `download` ignored `tables` and sent
  ;; the whole account. `curl -d` sends the first content type by default.
  (when (db-up?)
    (let [token (account!)
          mine desktop-version/sync-protocol
          post (fn [handler content-type body]
                 ((wrap-params (wrap-multipart-params handler))
                  (assoc-in (request token mine body) [:headers "content-type"] content-type)))]
      (doseq [content-type ["application/x-www-form-urlencoded"
                            "application/x-www-form-urlencoded; charset=UTF-8"
                            "multipart/form-data; boundary=b"]
              [route handler] {"meta" server/meta-handler
                               "graves" server/graves-handler
                               "upload" server/upload-handler
                               "download" server/download-handler
                               "finish" server/finish-handler
                               "full/upload" server/full-upload-handler
                               "full/download" server/full-download-handler
                               "ai" ai-proxy/post-handler}]
        (testing (str route " with " content-type)
          (let [{:keys [status body]} (post handler content-type {:from 0 :tables ["topics"]})]
            (is (= 415 status))
            (is (= {"error" "json-required"} (json/parse-string body))))))
      (testing "another content type, or none, reaches the route"
        (doseq [content-type ["application/json" "text/plain;charset=UTF-8" nil]]
          (is (= 400 (:status (post server/download-handler content-type {:from 0 :tables ["users"]})))
            (str "the route reads the list and refuses it: " (pr-str content-type))))))))

(deftest sign-in-refuses-a-different-protocol
  (when (db-up?)
    (let [sign-in (fn [protocol]
                    (auth/token-handler
                      {:headers {"content-type" "application/json" header (str protocol)}
                       :body (json-body {"code" "c" "code_verifier" "v" "redirect_uri" "r"})}))
          refused (sign-in 0)]
      (is (= 409 (:status refused)))
      (is (= "update-required" (get (json/parse-string (:body refused)) "error")))
      (testing "the same protocol reaches the code check"
        (is (= 400 (:status (sign-in desktop-version/sync-protocol))))))))
