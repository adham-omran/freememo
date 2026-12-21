(ns prod ; jetty 10+ – the default
  #?(:cljs (:require-macros [prod :refer [comptime-resource]]))
  (:require
   freememo.main

   #?(:clj [ring.adapter.jetty :as ring])
   #?(:clj [ring.util.response :as ring-response])
   #?(:clj [ring.middleware.not-modified :refer [wrap-not-modified]])
   #?(:clj [ring.middleware.params :refer [wrap-params]])
   #?(:clj [ring.middleware.multipart-params :refer [wrap-multipart-params]])
   #?(:clj [ring.middleware.resource :refer [wrap-resource]])
   #?(:clj [ring.middleware.content-type :refer [wrap-content-type]])
   #?(:clj [ring.middleware.session :refer [wrap-session]])
   #?(:clj [ring.middleware.session.cookie :refer [cookie-store]])
   #?(:clj [hyperfiddle.electric-ring-adapter3 :as electric-ring])
   ;; Electric's compiler. `e/boot-server` evals a macro at each WebSocket
   ;; open, and that macro calls into lang3. From source, expanding the app's
   ;; e/defns loads lang3 first. The AOT-compiled desktop jar expands nothing at
   ;; runtime, so without this require every session fails with "Attempting
   ;; to call unbound fn: #'hyperfiddle.electric.impl.lang3/normalize-env".
   #?(:clj hyperfiddle.electric.impl.lang3)
   #?(:cljs [hyperfiddle.electric-client3 :as electric-client])
   #?(:cljs [freememo.client-boot :as client-boot])
   #?(:cljs [freememo.update-client :as update-client])

   #?(:clj clojure.edn)
   #?(:clj clojure.java.io)
   #?(:clj [clojure.string])
   #?(:clj [clojure.tools.logging :as log])
   #?(:clj [freememo.logging :as logging])
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.api :as api])
   #?(:clj [freememo.assistant :as assistant])
   #?(:clj [freememo.release-sessions :as releases])
   #?(:clj [freememo.sync-client :as sync-client])
   #?(:clj [freememo.auth :as auth])
   #?(:clj [freememo.google-oauth :as google-oauth])
   #?(:clj [freememo.shell :as shell])
   #?(:clj [freememo.browser-app :as browser-app])
   #?(:clj [freememo.config :as config])
   #?(:clj [freememo.quota :as quota])
   #?(:clj [freememo.activity-reporter :as activity-reporter])
   #?(:clj [freememo.memory-sampler :as memory-sampler])
   #?(:clj [freememo.receipt :as receipt])
   #?(:clj [freememo.credits :as credits])
   #?(:clj [freememo.curriculum-exam :as curriculum-exam])
   #?(:clj [freememo.desktop :as desktop])
   #?(:clj [freememo.launch-env :as launch-env])
   #?(:clj [freememo.jvm-locale :as jvm-locale])
   #?(:clj [freememo.peer :as peer])))

;; Prod default card model — a freememo.card-models registry :id, used as the
;; default when a user has no allowed saved selection (overridable per-user
;; within config.edn `:credits :card-model-allowlist`).
#?(:clj (reset! config/!prod-model "gpt-6.2-sol"))

(defmacro comptime-resource [filename] (some-> filename clojure.java.io/resource slurp clojure.edn/read-string))

(declare wrap-ensure-cache-bust-on-server-deployment wrap-vendor-cache-headers)

#?(:clj
   (defn require-env!
     "Hard-fail boot when a required secret is unset/blank (B2). Self-host must
      not run on the dev fallback values. Throws ::missing-required-env."
     [k]
     (when (clojure.string/blank? (launch-env/getenv k))
       (throw (ex-info (str "Missing required environment variable: " k
                         " — refusing to boot. Set it in your .env / compose file"
                         " (generate secrets with: openssl rand -hex 32).")
                {:type ::missing-required-env :var k})))))

#?(:clj
   (defn seed-admin-user!
     "Seed ADMIN_USER/ADMIN_PASSWORD if both set (E1, seed-if-absent). No-op
      when unset. Logs the disposition."
     []
     (let [u (System/getenv "ADMIN_USER")
           p (System/getenv "ADMIN_PASSWORD")]
       (when (and (not (clojure.string/blank? u))
                  (not (clojure.string/blank? p)))
         (log/info "Admin seed for" u "→" (name (auth/ensure-admin-user! u p)))))))

#?(:clj
   (defn check-auth-mode-coherence!
     "At boot, report an AUTH_MODE that offers a sign-in this deployment cannot
      perform (4.4).

      Pre : `logging/init!` has run, so the alert route exists.
      Post: `google-oauth/report-unusable-sign-in!` has emitted its :error signal
            when a credential is blank. Returns the missing names, empty when
            Google sign-in is unreachable by configuration rather than broken.

      This used to call `log/warn`, which reaches logs/app.log and nothing else.
      No operator reads that file at boot, so the one deployment that shipped a
      blank GOOGLE_CLIENT_ID ran for six days with sign-in dead."
     []
     (when (contains? #{:google :both} (config/auth-mode))
       (google-oauth/report-unusable-sign-in!))))

#?(:clj
   (defn install-exam-generation-shutdown-hook!
     "Install the production drain for accepted exam form work.

      Pre: the activity reporter and form-generation executor exist. Boot owns
      an early or duplicate call.
      Post: JVM shutdown waits for accepted form work, publishes its final
      activity outcome, and then stops the reporter.
      Invariant: deployment cannot stop accepted form work before its 20-minute
      timeout. This hook owns work lost during a normal container stop."
     []
     (.addShutdownHook
       (Runtime/getRuntime)
       (Thread.
         ^Runnable
         (fn []
           (try
             (curriculum-exam/await-form-generation-shutdown!)
             (finally
               (try
                 (activity-reporter/tick-once!)
                 (finally
                   (activity-reporter/stop!))))))
         "exam-form-generation-drain"))))

#?(:clj
   (defn wrap-api-routes [handler]
     (fn [request]
       (or (api/api-routes request)
           (handler request)))))

#?(:clj
   (defn- parse-content-length
     "Parse a Content-Length header. Returns Long for digit-only values, nil otherwise."
     [header]
     (when (and header (re-matches #"\d+" header))
       (Long/parseLong header))))

#?(:clj
   (defn wrap-route-body-size
     "Cap request body size, keyed on `api/body-class`. `:upload` routes use
      `quota/request-max-bytes` (nil when env=0 → unlimited); `:small` and any
      other /api/* POST get `quota/small-request-max-bytes`.
      Returns 411 for chunked uploads, 413 when Content-Length exceeds the cap."
     [handler]
     (fn [request]
       (let [uri (:uri request)
             method (:request-method request)
             max-bytes (when (= method :post)
                         (case (api/body-class uri method)
                           :upload (when-not (quota/unlimited? quota/request-max-bytes)
                                     quota/request-max-bytes)
                           :small quota/small-request-max-bytes
                           ;; Unclassified /api/* POST keeps the legacy guard.
                           (when (.startsWith ^String uri "/api/")
                             quota/small-request-max-bytes)))
             transfer-encoding (some-> (get-in request [:headers "transfer-encoding"])
                                 clojure.string/lower-case)
             content-length (parse-content-length (get-in request [:headers "content-length"]))]
         (cond
           (and max-bytes transfer-encoding (clojure.string/includes? transfer-encoding "chunked"))
           (do (api/log-upload-failure! :freememo.api/upload-chunked-rejected request
                 {:user-id (or (get-in request [:session :user-id]) :anonymous)
                  :uri uri :transfer-encoding transfer-encoding})
               {:status 411
                :headers {"Content-Type" "application/json"}
                :body "{\"success\":false,\"error\":\"Length Required (chunked uploads not accepted)\",\"code\":\"length-required\"}"})

           (and max-bytes content-length (> content-length max-bytes))
           (do (api/log-upload-failure! :freememo.api/upload-too-large request
                 {:user-id (or (get-in request [:session :user-id]) :anonymous)
                  :uri uri :content-length content-length :limit max-bytes})
               {:status 413
                :headers {"Content-Type" "application/json"}
                :body (str "{\"success\":false,\"error\":\"Request too large (limit "
                        max-bytes " bytes)\",\"code\":\"request-too-large\"}")})

           :else
           (handler request))))))

#?(:clj
   (defn start-server!
     "Boot the app server and serve it.
      `opts`: `:port` (else env PORT, else 8080) and `:wrap-gate`, the desktop
      gate (else `desktop/wrap-launch-gate`, Electron's). The Local Install
      launcher passes both (docs/adr/0001-jvm-launcher-replaces-electron.md).
      Post: the Jetty `Server`, already started, with `:join? false`."
     [{:keys [port wrap-gate]}]
     ;; B2: refuse to boot on dev-fallback secrets.
     (require-env! "ENC_KEY_SECRET")
     (require-env! "DB_PASSWORD")
     (let [config
           ;; Client and server versions must match in prod (dev is not concerned)
           ;; `src-build/build.clj` will compute the common version and store it in `resources/electric-manifest.edn`
           ;; On prod boot, `electric-manifest.edn`'s content is injected here.
           ;; Server is therefore aware of the program version.
           ;; The client's version is injected in the compiled .js file.
           (merge
             (comptime-resource "electric-manifest.edn")
             ;; A desktop serves only its own window (4.1, 4.8).
             {:host (if (peer/desktop?) "127.0.0.1" "0.0.0.0"), :port (or port (Integer/parseInt (or (System/getenv "PORT") "8080"))),
              :resources-path "public"
              ;; shadow-cljs build manifest path, to get the fingerprinted main.sha1.js file to ensure cache invalidation
              :manifest-path "public/freememo/js/manifest.edn"})]
       (log/info (pr-str config))
       (log/info "Release Version" (config/release-version))
       (log/info "browser app folder" (or (System/getenv "BROWSER_APP_DIR") "none, /app/ answers 404"))
       (assert (string? (:hyperfiddle/electric-user-version config)))

       ;; Memory evidence for a kernel kill. First, so that boot is on record.
       ;; See plans/jvm-cgroup-oom-kills.md.
       (memory-sampler/start!)

       ;; Initialize database
       (db/setup-schema)
       (releases/set-worker-check!
         #(or (assistant/running?)
              (and (peer/local-install?) (= :syncing (sync-client/sync-state)))))

       ;; Activity monitor: keeps in-flight server-owned rows fresh. Must follow
       ;; setup-schema — it queries `activities`. Requiring this namespace is also
       ;; what registers the activity sweeps into the hourly sweep.
       (activity-reporter/start!)
       ;; Payment receipts: a no-op sweep unless RECEIPTS_ENABLED=true and SMTP is set.
       (receipt/start!)
       ;; Wayl merchant token check, on a background thread. A no-op with no token.
       (credits/check-wayl-auth-at-boot!)
       (install-exam-generation-shutdown-hook!)

       ;; Self-host: seed admin from env (if absent) and sanity-check auth config.
       (if (peer/desktop?)
         (desktop/start!)
         (do (seed-admin-user!)
             (check-auth-mode-coherence!)))

       (ring/run-jetty
         (-> (fn [ring-request] (-> (ring-response/not-found "Page not found") (ring-response/content-type "text/plain")))
           (shell/wrap-prod-index-page config)
           (wrap-resource (:resources-path config))
           ;; /app/ is the browser app, from a folder on disk. It answers every path
           ;; under /app/, so the Electric page never answers for a missing file.
           (browser-app/wrap-browser-app (System/getenv "BROWSER_APP_DIR"))
           (wrap-vendor-cache-headers)
           (shell/wrap-hashed-bundle-cache-headers)
           (wrap-content-type {:mime-types shell/extra-mime-types})
           (wrap-not-modified)
           (wrap-ensure-cache-bust-on-server-deployment)
           (electric-ring/wrap-electric-websocket (fn [ring-request] (freememo.main/electric-boot ring-request)))
           (releases/wrap-tabs)
           (electric-ring/wrap-reject-stale-client config) ; ensures electric client and servers stays in sync.
           (wrap-api-routes)
           (wrap-multipart-params)
           (wrap-route-body-size) ; reject chunked + cap Content-Length
           (wrap-params)
           (cond-> (peer/desktop?) ((or wrap-gate desktop/wrap-launch-gate)))
           (wrap-session {:store (cookie-store {:key (let [secret (or (launch-env/getenv "ENC_KEY_SECRET") "dev-enc-key-secret-change-in-prod")
                                                                      hash (-> (java.security.MessageDigest/getInstance "SHA-256")
                                                                             (.digest (.getBytes secret "UTF-8")))]
                                                                  (java.util.Arrays/copyOf hash 16))})
                          :cookie-attrs {:max-age 2592000 :same-site :lax :secure (config/cookie-secure?) :http-only true}}))
         {:host (:host config), :port (:port config), :join? false
          :ws-idle-timeout (* 60 1000)          ; 60 seconds in milliseconds
          :ws-max-binary-size (if (quota/unlimited? quota/default-upload-max-bytes)
                                Long/MAX_VALUE quota/default-upload-max-bytes)
          :ws-max-text-size   (if (quota/unlimited? quota/default-upload-max-bytes)
                                Long/MAX_VALUE quota/default-upload-max-bytes)
          :configurator (fn [server]
                          ;; Gzip served assets
                          (let [gzip (new org.eclipse.jetty.server.handler.gzip.GzipHandler)]
                            (.setHandler server
                              (doto gzip
                                (.setMinGzipSize 1024)
                                ;; Video is already compressed, and gzipping a
                                ;; ranged response is worse than useless: Jetty
                                ;; would have to drop Content-Length and the
                                ;; byte offsets in Content-Range would no longer
                                ;; describe the body, breaking <video> seeking.
                                ;; (plans/incremental-video.md §4.5 5.3)
                                (.setExcludedPaths (into-array String ["/api/video/*"]))
                                ;; ADD to Jetty's excludes, never replace them.
                                ;; setExcludedMimeTypes REPLACES the 47 defaults, and
                                ;; those defaults are what keep already-compressed
                                ;; responses out of the compressor — every image type,
                                ;; application/zip, application/zstd, text/event-stream.
                                ;; Passing a bare five-element list dropped all 47, so
                                ;; prod gzipped every JPEG and PNG it served from
                                ;; /api/media/:id, and would gzip a user-data export.
                                ;; video/mp4, video/quicktime and audio/mpeg are already
                                ;; defaults; webm and ogg are the only real additions.
                                ;; (plans/user-data-export-import.md §5.3.6)
                                (.setExcludedMimeTypes
                                  (into-array String
                                    (into (vec (.getExcludedMimeTypes gzip))
                                      ["video/webm" "video/ogg"])))
                                (.setHandler (.getHandler server))))))}))))

#?(:clj ; server entrypoint
   (defn -main [& {:strs [] :as args}] ; clojure.main entrypoint, args are strings
     (jvm-locale/pin!)
     (logging/init!)
     ;; Desktop (plans/electron-local-db-sync.md 3.4): Electron writes the launch
     ;; configuration on stdin, before anything else can read it.
     (when (peer/desktop?) (desktop/read-launch-config!))
     (start-server! {})))

#?(:cljs ; client entrypoint
   (defn ^:export -main []
     ;; `boot!` supplies both continuations. Calling the wrapped task with no
     ;; arguments instead leaves them undefined, which discards every client
     ;; failure — see `freememo.client-boot`.
     (reset! client-boot/!before-disconnect update-client/disconnected!)
     (update-client/pin-api! electric-client/ELECTRIC_USER_VERSION)
     (client-boot/boot!
       (update-client/reload-when-safe
         (freememo.main/electric-boot nil)))))  ; boot client-side Electric process


#?(:clj
   (defn wrap-vendor-cache-headers
     "Serve /freememo/vendor/** as immutable for a year.

      Every vendored path carries its version (`quill@2.0.3/quill.js`), so the
      bytes behind a URL never change — a version bump is a new URL. Without this
      the vendor tree would inherit wrap-ensure-cache-bust-on-server-deployment's
      `max-age=0, must-revalidate` default and pay ~10 conditional requests on
      every page load, where the CDN it replaced cost zero.

      Must be threaded BEFORE that middleware so the header is already set when
      it applies its `or`-default."
     [next-handler]
     (fn [ring-req]
       (let [response (next-handler ring-req)]
         (if (clojure.string/starts-with? (str (:uri ring-req)) "/freememo/vendor/")
           (ring-response/header response "Cache-Control" "public, max-age=31536000, immutable")
           response)))))

#?(:clj
   (defn wrap-ensure-cache-bust-on-server-deployment [next-handler]
     (fn [ring-req]
       (-> (next-handler ring-req)
         (ring-response/update-header "Cache-Control" (fn [cache-control] (or cache-control "public, max-age=0, must-revalidate")))))))

;; wrap-prod-index-page lives in freememo.shell — prod-jetty9 mounts the same one.
