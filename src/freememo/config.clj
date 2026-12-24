(ns freememo.config
  "Deployment configuration — three buckets (see plans/credits-wayl-payment-system.md §5.3):

   1. Secrets — env vars only, never committed (Wayl token, webhook secret,
      platform OpenRouter key).
   2. Deployment flags — env vars (CREDITS_ENABLED, WAYL_HOST, WAYL_LINK_ENV).
   3. Economic tunables — config.edn; config.example.edn committed. config.edn is
      TRACKED in git, not gitignored — see the warning below.

   config.edn is read once at load from the working directory (or classpath
   fallback). Editing it requires a restart — pricing must not drift mid-run."
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [freememo.launch-env :as launch-env]
   [freememo.peer :as peer]
   [taoensso.telemere :as tel]))

;; Defined further down (defonce config); forward-declared so the env-fallback
;; helpers below can reference it.
(declare config)

;; ── Deployment flags + secrets — env first, config.edn fallback ──
;;
;; Env vars take precedence (matches 12-factor / CI patterns).
;;
;; WARNING: config.edn is NOT gitignored in this repo — `git ls-files config.edn`
;; lists it, and its history already carries the Wayl token, the platform
;; OpenRouter key and the SMTP password. This comment previously claimed the
;; opposite and used that claim to justify putting secrets there. Until the file
;; is untracked and those credentials are rotated, treat every :secrets value as
;; published: prefer env vars for anything newly added.

(defn env-or-config
  "Resolve `env-var` from env, falling back to `config-path` in config.edn.
   Returns nil if neither is set.
   Public because namespaces outside this one resolve their own deployment keys
   and MUST NOT reimplement this precedence."
  [env-var config-path]
  (or (some-> (launch-env/getenv env-var) str/trim not-empty)
      (get-in config config-path)))

(defn credits-enabled?
  "True in official deployment (credits on, platform key). False = self-host.
   Accepts boolean true or string \"true\" (case-insensitive) from either source.
   A desktop is never in credits mode: freememo.net bills its AI calls at the
   proxy (plans/electron-local-db-sync.md 4.10.2), and its local balance is
   not a balance at all."
  []
  (and (not (peer/desktop?))
       (let [v (env-or-config "CREDITS_ENABLED" [:deployment :credits-enabled?])]
         (or (true? v)
             (= "true" (some-> v str str/lower-case str/trim))))))

(defn wayl-host
  "Which Wayl API host to call: \"live\" → api.thewayl.com, \"test\" →
   api.thewayl-staging.com. Defaults to \"live\" because Wayl's staging host
   currently serves a placeholder cert. Sandbox vs real charging is controlled
   independently by `wayl-link-env`, NOT by which host you hit."
  []
  (or (env-or-config "WAYL_HOST" [:deployment :wayl-host]) "live"))

(defn wayl-link-env
  "Per-link environment sent to Wayl as the `env` field: \"test\" = sandbox
   (no real charge), \"live\" = real payment. Defaults to \"test\" so a
   misconfigured deployment cannot charge real money."
  []
  (or (env-or-config "WAYL_LINK_ENV" [:deployment :wayl-link-env]) "test"))

(defn auth-mode
  "Which login controls the landing page surfaces: :password | :google | :both.
   Source: AUTH_MODE env → [:deployment :auth-mode] config.edn → default
   :google in official (credits) deployments, :password in self-host.
   Post: one of :password :google :both (default applied on blank/unknown)."
  []
  (let [raw (some-> (env-or-config "AUTH_MODE" [:deployment :auth-mode])
              str str/lower-case str/trim)]
    (case raw
      "password" :password
      "google"   :google
      "both"     :both
      (if (credits-enabled?) :google :password))))

(defn cookie-secure?
  "Whether the session cookie carries the Secure attribute (HTTPS-only).
   COOKIE_SECURE env, default true. Set false for plain-HTTP localhost/LAN.
   Post: boolean — false only when explicitly set to \"false\"."
  []
  (let [v (env-or-config "COOKIE_SECURE" [:deployment :cookie-secure?])]
    (not (or (false? v)
             (= "false" (some-> v str str/lower-case str/trim))))))

(defn assistant-rich-render?
  "Enable formatted terminal assistant answers.

   ASSISTANT_RICH_RENDER or :deployment :assistant-rich-render? can disable the
   renderer without a code rollback. The default is true."
  []
  (let [v (env-or-config "ASSISTANT_RICH_RENDER"
            [:deployment :assistant-rich-render?])]
    (not (or (false? v)
             (= "false" (some-> v str str/lower-case str/trim))))))

(defn forge-private-hosts-allowed?
  "Whether a git forge import may reach a private, loopback or link-local
   address (plans/git-forge-integration.md §4.2 2.6).

   FORGE_ALLOW_PRIVATE_HOSTS or :deployment :forge-allow-private-hosts?. The
   default is false, and no per-user switch exists: on a hosted instance a user
   who could enable it could probe the network the server sits on. A self-hosted
   operator whose Forgejo runs on the LAN sets it to true.
   Post: true only when set to boolean true or the string \"true\"."
  []
  (let [v (env-or-config "FORGE_ALLOW_PRIVATE_HOSTS"
            [:deployment :forge-allow-private-hosts?])]
    (or (true? v)
        (= "true" (some-> v str str/lower-case str/trim)))))

;; Values a deployment MAY add on top of the app itself are not read here — they
;; belong to `freememo.deployment-hook` and its optional implementation, which
;; resolves them through `env-or-config` above. Keeping their patterns out of
;; this namespace is what lets that implementation be excluded from public
;; history without leaving its vocabulary behind.

(def desktop-proxy-key
  "What a desktop reports as its OpenRouter key. It is never sent anywhere:
   `freememo.openrouter/endpoint` authenticates a desktop with its desktop
   token instead. It exists so the callers that refuse a nil key proceed."
  "freememo-desktop-proxy")

(defn platform-openrouter-api-key
  "OpenRouter key for the OCR model picker (topology A1: all OCR lanes route
   through one OpenRouter key). nil when unconfigured. On a desktop,
   `desktop-proxy-key` (plans/electron-local-db-sync.md 4.10)."
  []
  (if (peer/desktop?)
    desktop-proxy-key
    (env-or-config "PLATFORM_OPENROUTER_API_KEY" [:secrets :platform-openrouter-api-key])))

(defn openrouter-base-url
  "Where the model calls go. A test server sets OPENROUTER_BASE_URL to a stand-in, so
   that no test reaches the provider, which costs money."
  []
  (or (env-or-config "OPENROUTER_BASE_URL" [:deployment :openrouter-base-url])
      "https://openrouter.ai/api/v1"))

(defn import-test-origin
  "The one origin in the network of the server that an import can ask, such as
   \"http://127.0.0.1:8224\", or nil. Only the server of a test sets IMPORT_TEST_ORIGIN,
   so that no test asks a site on the internet. The official deployment ignores it,
   because it is a hole in `url-validate/safe-url?`."
  []
  (when-not (credits-enabled?)
    (some-> (launch-env/getenv "IMPORT_TEST_ORIGIN") str/trim not-empty)))

(defn wayl-merchant-token []
  (env-or-config "WAYL_MERCHANT_TOKEN" [:secrets :wayl-merchant-token]))

(defn wayl-webhook-secret []
  (env-or-config "WAYL_WEBHOOK_SECRET" [:secrets :wayl-webhook-secret]))

(defn- smtp-server
  "The SMTP connection every sender shares, or nil when host, user or password
   is unset. Post: {:host :port :user :pass}; :port defaults to 465."
  []
  (let [host (env-or-config "SMTP_HOST" [:secrets :smtp-host])
        user (env-or-config "SMTP_USER" [:secrets :smtp-user])
        pass (env-or-config "SMTP_PASS" [:secrets :smtp-pass])]
    (when (and host user pass)
      {:host host
       :port (or (let [p (env-or-config "SMTP_PORT" [:secrets :smtp-port])]
                   (if (string? p) (parse-long p) p))
                 465)
       :user user
       :pass pass})))

(def ^:private smtp-timeout-ms
  "Connect, read and write timeouts. JavaMail's default for each is infinite, so
   a server that accepts the connection and then says nothing would hang the
   sender for the life of the process."
  20000)

(defn smtp-connection
  "The postal connection map for an SMTP config from this namespace.
   Pre:  smtp has :host :port :user :pass.
   Post: implicit TLS on port 465, STARTTLS on any other port, and every socket
         operation bounded by `smtp-timeout-ms`. Postal copies each key to
         mail.smtp.<key> and mail.smtps.<key>."
  [{:keys [host port user pass]}]
  {:host host :port port :user user :pass pass
   :ssl (= 465 port)
   :tls (not= 465 port)
   :connectiontimeout smtp-timeout-ms
   :timeout smtp-timeout-ms
   :writetimeout smtp-timeout-ms})

(defn smtp-config
  "SMTP settings for the billing-failure alert email, or nil when not configured.
   Pre:  config.edn :secrets and/or SMTP_* / ALERT_* env vars (env wins per key).
   Post: nil (alerting disabled — the self-host default), or a complete map
         {:host :port :user :pass :from :to} with no nil values.
   Requires host, user, pass and alert-to; :port defaults to 465 (implicit TLS),
   :from defaults to :user."
  []
  (let [server (smtp-server)
        to     (env-or-config "ALERT_TO" [:secrets :alert-to])]
    (when (and server to)
      (assoc server
        :from (or (env-or-config "ALERT_FROM" [:secrets :alert-from]) (:user server))
        :to   to))))

(defn- receipts-enabled?
  "True only where RECEIPTS_ENABLED is \"true\". Nothing in config.edn turns it
   on: dev and a local prod run read the same config.edn, SMTP credentials
   included, and a database restored from production would have them mail real
   buyers. docker-compose.prod.yml sets it for the two app colors alone."
  []
  (= "true" (some-> (System/getenv "RECEIPTS_ENABLED") str/trim str/lower-case)))

(defn receipt-mail-config
  "SMTP settings for payment receipts, or nil when receipts are off.
   Pre:  RECEIPTS_ENABLED=true; the same SMTP_* keys as `smtp-config`; optional
         RECEIPT_FROM, RECEIPT_COPY_TO and RECEIPT_SITE (env wins per key).
   Post: nil (receipts off, the default everywhere but production), or
         {:host :port :user :pass :from :copy-to :site}. :from defaults to
         \"FreeMemo <user>\", which is a valid address only when the SMTP user
         is one; a deployment whose login is not an address sets RECEIPT_FROM.
         :copy-to and :site are nil when unset. ALERT_TO is not required: a
         deployment can mail receipts with alerting off."
  []
  (when-let [server (when (receipts-enabled?) (smtp-server))]
    (assoc server
      :from    (or (env-or-config "RECEIPT_FROM" [:secrets :receipt-from])
                   (str "FreeMemo <" (:user server) ">"))
      :copy-to (env-or-config "RECEIPT_COPY_TO" [:secrets :receipt-copy-to])
      :site    (env-or-config "RECEIPT_SITE" [:deployment :site]))))

;; ── Prod default model (set at boot by src-prod/prod.cljc) ──
;;
;; Credits-enabled deployments set a default card-generation model :id. The
;; constant lives in src-prod (only on the prod classpath); src-prod/prod.cljc
;; reset!s this atom at namespace-load time, before any traffic. settings/get-model
;; uses it as the default when the user has no allowed saved selection; nil in
;; dev/self-host, where get-model falls back to card-models/default-id.

(defonce ^{:doc "Prod default card model :id, set by src-prod/prod.cljc at boot. nil = self-host / dev."}
  !prod-model (atom nil))

;; ── Economic tunables (config.edn) ──

(defn- load-edn [source]
  (when source
    (try
      (edn/read-string (slurp source))
      (catch Exception e
        (tel/error! {:id ::config-read :data {:source (str source)}} e)
        nil))))

(defn- load-config
  "Read config.edn from the working directory, else the classpath, else {}."
  []
  (or (load-edn (let [f (io/file "config.edn")] (when (.exists f) f)))
      (load-edn (io/resource "config.edn"))
      {}))

(defonce ^{:doc "Parsed config.edn. Stable for the process lifetime (restart to reload)."}
  config (load-config))

;; ── Build metadata (electric-manifest.edn, written by src-build/build.clj) ──

(defonce ^{:private true
           :doc "Deployed short git SHA baked into electric-manifest.edn at build
   time (build.clj :git-commit). \"dev\" when no manifest is on the classpath
   (dev/REPL — build-client hasn't run)."}
  git-commit-sha
  (or (:git-commit (load-edn (io/resource "electric-manifest.edn"))) "dev"))

(defonce electric-version
  (or (:hyperfiddle/electric-user-version (load-edn (io/resource "electric-manifest.edn"))) "dev"))

(defn git-commit
  "Short git SHA of the running build, for the Settings → About readout.
   Returns \"dev\" outside a built artifact."
  []
  git-commit-sha)

(defonce ^{:private true
           :doc "The Release Version baked into electric-manifest.edn at build
   time (build.clj :release-version). \"dev\" with no manifest, or a manifest
   with no Release Version (dev/REPL)."}
  release-version-baked
  (or (:release-version (load-edn (io/resource "electric-manifest.edn"))) "dev"))

(defn release-version
  "The Release Version of the running build (docs/adr/0002), or \"dev\" outside
   a built artifact. `FREEMEMO_TEST_RELEASE_VERSION` replaces it, for the Seam 1
   tests only."
  []
  (or (some-> (launch-env/getenv "FREEMEMO_TEST_RELEASE_VERSION") str/trim not-empty)
      release-version-baked))

(defn- credits-config [] (:credits config))

(defn markup
  "Markup multiplier on OpenAI cost (debit side). nil when unconfigured."
  []
  (:markup (credits-config)))

(defn fx-iqd-per-usd
  "IQD per 1 USD. nil when unconfigured."
  []
  (:fx-iqd-per-usd (credits-config)))

(defn desktop-license-usd
  "The desktop license price in USD. nil when unconfigured, and then no
   license is for sale."
  []
  (:desktop-license-usd (credits-config)))

(defn ocr-model-allowlist
  "OCR-model :ids (from freememo.ocr-models/registry) a credits-mode user may
   pick — each carries its own OpenRouter cost (decision 4.2.1: allow-list, the
   user chooses the OCR cost). Empty vector when unconfigured.
   Post: a vector of id strings; empty ⇒ no picker for paying users (the pinned
   default stands). Ignored in self-host (credits disabled), where all registry
   models are offered."
  []
  (:ocr-model-allowlist (credits-config) []))

(defn card-model-allowlist
  "Card-generation model :ids (from freememo.card-models/registry) a credits-mode
   user may pick — each carries its own OpenRouter cost. Empty vector when
   unconfigured (⇒ all registry models offered). Ignored in self-host, where all
   registry models are offered."
  []
  (:card-model-allowlist (credits-config) []))

(defn presets
  "Top-up amounts in IQD shown as buttons. Empty vector when unconfigured."
  []
  (:presets (credits-config) []))

(defn presets-usd
  "Top-up amounts in whole USD, shown to every country but Iraq. Empty vector
   when unconfigured."
  []
  (:presets-usd (credits-config) []))

(defn signup-grant
  "One-time IQD grant for new users. 0 when unconfigured."
  []
  (:signup-grant (credits-config) 0))

(defn grandfather-grant
  "One-time IQD grant for pre-existing users at migration. 0 when unconfigured."
  []
  (:grandfather-grant (credits-config) 0))
