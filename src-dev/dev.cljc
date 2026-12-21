(ns dev ; jetty 10+ – the default
  (:require
   ;; CLJ: freememo.main and dev-metadata are the Electric-heavy namespaces —
   ;; they are NOT required here, so this ns compiles cheaply on whichever
   ;; thread loads it. `load-app-namespaces!` pulls them in on a big stack.
   #?(:cljs freememo.main)
   ;; CLJS-only, and a `.cljs` file, so the CLJ side never loads it either.
   #?(:cljs [freememo.client-boot :as client-boot])
   [freememo.logging :as logging]
   #?(:clj [freememo.jvm-locale :as jvm-locale])
   #?(:clj dev-stack)

   #?(:clj [shadow.cljs.devtools.api :as shadow-cljs-compiler])
   #?(:clj [shadow.cljs.devtools.server :as shadow-cljs-compiler-server])
   #?(:clj [clojure.string])
   #?(:clj [clojure.tools.logging :as log])
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.api :as api])
   #?(:clj [freememo.config :as config])
   #?(:clj [freememo.quota :as quota])
   ;; Electric-free by design (activity → db + commands, neither requires
   ;; electric), so this require does NOT put a reactive compile on the main
   ;; thread — see load-app-namespaces! below.
   #?(:clj [freememo.activity-reporter :as activity-reporter])
   #?(:clj [freememo.memory-sampler :as memory-sampler])
   ;; Electric-free too: db, config, typst and postal.
   #?(:clj [freememo.receipt :as receipt])
   #?(:clj [freememo.credits :as credits])
   ;; Electric-free: it requires only clojure.java.io and clojure.string.
   #?(:clj [freememo.browser-app :as browser-app])

   #?(:clj [nrepl.server :as nrepl])
   #?(:clj [ring.adapter.jetty :as ring])
   #?(:clj [ring.util.response :as ring-response])
   #?(:clj [ring.middleware.params :refer [wrap-params]])
   #?(:clj [ring.middleware.multipart-params :refer [wrap-multipart-params]])
   #?(:clj [ring.middleware.resource :refer [wrap-resource]])
   #?(:clj [ring.middleware.content-type :refer [wrap-content-type]])
   #?(:clj [ring.middleware.session :refer [wrap-session]])
   #?(:clj [ring.middleware.session.cookie :refer [cookie-store]])
   #?(:clj [hyperfiddle.electric-ring-adapter3 :as electric-ring])))

;; Mirror src-prod/prod.cljc so dev with `:credits-enabled? true` uses the same
;; default card model. Bump together with src-prod.
#?(:clj (reset! config/!prod-model "gpt-6.2-sol"))

(comment (-main)) ; repl entrypoint

#?(:clj
   (defn wrap-api-routes [handler]
     (fn [request]
       (or ;; Dev-only GET /login shim (Playwright). Not in api/api-routes, so
           ;; the prod build never exposes the query-string credential path.
           (when (and (= (:uri request) "/login")
                      (= (:request-method request) :get))
             (api/login-handler request))
           (api/api-routes request)
           (handler request)))))

#?(:clj
   (defn wrap-no-store
     "Dev only: mark static-asset responses uncacheable so CSS/JS/HTML edits
      show on a normal reload (no hard-refresh needed). Wrap ONLY the static
      stack — prod serves hashed assets and never uses this."
     [handler]
     (fn [request]
       (some-> (handler request)
         (update :headers assoc "Cache-Control" "no-store")))))

#?(:clj
   (defn- parse-content-length
     "Parse a Content-Length header. Returns Long for digit-only values, nil otherwise.
      Rejects negative, signed, and non-numeric strings without throwing."
     [header]
     (when (and header (re-matches #"\d+" header))
       (Long/parseLong header))))

#?(:clj
   (defn wrap-route-body-size
     "Cap request body size, keyed on `api/body-class`. `:upload` routes use
      `quota/request-max-bytes` (nil when env=0 → unlimited); `:small` and any
      other /api/* POST get `quota/small-request-max-bytes`.
      Returns 411 for chunked uploads (no body length to enforce upfront);
      413 when Content-Length exceeds the cap."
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
   (defn start-nrepl-on-free-port!
     "Bind an nREPL server on the first free port in [base-port, base-port + attempts).
      Concurrent worktree dev servers each claim the next free port."
     [base-port attempts]
     (loop [port base-port]
       (when (>= port (+ base-port attempts))
         (throw (ex-info "No free nREPL port" {:base-port base-port :attempts attempts})))
       (if-let [server (try (nrepl/start-server :port port)
                            (catch java.net.BindException _ nil))]
         (do (log/info (str "nREPL server started on port " port))
             server)
         (recur (inc port))))))

#?(:clj
   (defn load-app-namespaces!
     "Compile `freememo.main` and `dev-metadata` — the Electric-heavy half of the
      dev server — on a thread with a stack big enough for the macroexpander.

      Pre: RT initialization has finished, so this may NOT be called from
      `user.clj` (see `dev-stack/call-on-big-stack`).
      Post: both namespaces are loaded; `resolve` on their vars succeeds."
     []
     (dev-stack/call-on-big-stack #(require 'freememo.main 'dev-metadata))))

#?(:clj
   (defn assert-vendor-assets!
     "Refuse to boot when the vendored client assets are absent.

      They are NOT in git — `clj -X:build vendor/fetch!` downloads them into
      resources/public/freememo/vendor/ and hash-verifies them. This server serves
      that directory straight off the classpath, so a fresh clone without it looks
      healthy while Quill, PDF.js, KaTeX and the rest 404: the editor mounts
      inert, and nothing appears in the server log. Failing here is louder.

      Pre:  none.
      Post: returns nil when a sentinel asset exists; throws ex-info naming the
            fetch command otherwise. Deliberately an existence check, not a hash
            check — integrity is the build tool's job, and this must stay cheap.
      Inv:  never fetches anything. A server start that silently reached out to
            cdnjs would defeat the point of vendoring."
     []
     (let [sentinel (clojure.java.io/file "resources/public/freememo/vendor"
                      "quill@2.0.3" "quill.js")]
       (when-not (.exists sentinel)
         (throw (ex-info (str "Vendored client assets are missing.\n"
                           "  Run once:  clj -X:build vendor/fetch!\n"
                           "  Expected:  " (.getPath sentinel))
                  {:type ::missing-vendor-assets :expected (.getPath sentinel)}))))))

#?(:clj ; server entrypoint
   (defn -main [& args]
     (jvm-locale/pin!)
     (logging/init!)
     (assert-vendor-assets!) ; before the expensive Electric compile
     (log/info "Starting Electric compiler and server...")
     (load-app-namespaces!)
     (def electric-boot (requiring-resolve 'freememo.main/electric-boot))
     (def metadata-navigator-start! (requiring-resolve 'dev-metadata/start!))

     ;; Memory evidence for a kernel kill. See plans/jvm-cgroup-oom-kills.md.
     (memory-sampler/start!)

     ;; Initialize database
     (db/setup-schema)

     ;; Activity monitor: keeps in-flight server-owned rows fresh. Must follow
     ;; setup-schema — it queries `activities`. Requiring this namespace is also
     ;; what registers the activity sweeps into the hourly sweep.
     (activity-reporter/start!)
     ;; Payment receipts: a no-op sweep unless RECEIPTS_ENABLED=true and SMTP is set.
     (receipt/start!)
     ;; Wayl merchant token check, on a background thread. A no-op with no token.
     (credits/check-wayl-auth-at-boot!)

     (def nrepl-server (start-nrepl-on-free-port! 7888 20))

     (def http-port (Integer/parseInt (or (System/getenv "PORT") "8080")))

     (shadow-cljs-compiler-server/start!)
     (shadow-cljs-compiler/watch :dev)

     (def server (ring/run-jetty
                   (-> ; ring middlewares – applied bottom up:
                     (fn [ring-request] ; 6. index page fallback
                         (-> (ring-response/resource-response "index.dev.html" {:root "public/freememo"})
                           (ring-response/content-type "text/html")))
                     (wrap-resource "public") ; 5. serve assets from disk.
                     (wrap-content-type {:mime-types {"webmanifest" "application/manifest+json"}}) ; 4. boilerplate – to server assets with correct mime/type.
                     (wrap-no-store) ; 4b. dev: never cache static assets (so CSS/HTML edits show on reload)
                     (browser-app/wrap-browser-app (System/getenv "BROWSER_APP_DIR")) ; 4c. the browser app at /app/, with its own cache headers
                     (electric-ring/wrap-electric-websocket ; 3. install Electric server.
                       (fn [ring-request] (electric-boot ring-request))) ; boot server-side Electric process
                     (wrap-api-routes) ; 2. API routes
                     (wrap-multipart-params) ; 1c. parse multipart form data
                     (wrap-route-body-size) ; 1b. Reject chunked + cap Content-Length (100 MB uploads, 10 MB other /api/*)
                     (wrap-params) ; 1a. boilerplate – parse request URL parameters.
                     (wrap-session {:store (cookie-store {:key (let [secret (or (System/getenv "ENC_KEY_SECRET") "dev-enc-key-secret-change-in-prod")
                                                                              hash (-> (java.security.MessageDigest/getInstance "SHA-256")
                                                                                     (.digest (.getBytes secret "UTF-8")))]
                                                                          (java.util.Arrays/copyOf hash 16))})
                                    :cookie-attrs {:max-age 2592000 :same-site :lax :http-only true}})) ; 0. session middleware (outermost – runs first)
                   {:host "0.0.0.0", :port http-port, :join? false
                    :ws-idle-timeout (* 60 1000) ; 60 seconds in milliseconds
                    :ws-max-binary-size (if (quota/unlimited? quota/default-upload-max-bytes)
                                          Long/MAX_VALUE quota/default-upload-max-bytes)
                    :ws-max-text-size   (if (quota/unlimited? quota/default-upload-max-bytes)
                                          Long/MAX_VALUE quota/default-upload-max-bytes)}))
     (log/info (str "👉 http://0.0.0.0:" http-port))

     ;; Metadata navigator sits one port above the app (PORT+1).
     (metadata-navigator-start! (inc http-port))))

#?(:clj
   (defn reload!
     "Recompile `ns-sym` and its transitive requires on a big-stack thread.

      nREPL session threads get the JVM's default 1 MB stack and expose no way
      to change it (`nrepl.SessionThread` calls `Thread.<init>()`), so a bare
      `(require 'freememo.main :reload-all)` from the editor can blow the stack
      inside Electric's macroexpander. This routes the reload through
      `dev-stack/call-on-big-stack` instead.

      Pre: `ns-sym` names a loadable namespace.
      Post: `ns-sym` and everything it requires have been recompiled."
     ([] (reload! 'freememo.main))
     ([ns-sym] (dev-stack/call-on-big-stack #(require ns-sym :reload-all)))))

(declare browser-process)
#?(:cljs ; client entrypoint
   (defn ^:dev/after-load ^:export -main []
     (logging/init-client!) ; dev: lower client log level to :debug
     ;; Same continuations as prod, so a client failure reads the same in both.
     ;; No `reload-when-stale` here: dev's handler chain has no
     ;; `wrap-reject-stale-client`, so nothing ever closes with 1008.
     (set! browser-process
       (client-boot/boot! (freememo.main/electric-boot nil)))))  ; boot client-side Electric process

#?(:cljs
   (defn ^:dev/before-load stop! [] ; for hot code reload at dev time
     ;; `boot!`'s thunk records the stop as deliberate, so this teardown raises no
     ;; banner. Stopping the process any other way would.
     (when browser-process (browser-process)) ; tear down electric browser process
     (set! browser-process nil)))

(comment
  (shadow-cljs-compiler-server/stop!)
  (.stop server) ; stop jetty server
  (.close nrepl-server) ; stop nrepl server
  (dev-metadata/stop!) ; stop metadata jetty server
  )
