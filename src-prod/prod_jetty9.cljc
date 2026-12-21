(ns prod-jetty9 ; run with `clj -M:prod:jetty9 -m prod-jetty9`
  #?(:cljs (:require-macros [prod-jetty9 :refer [comptime-resource]]))
  (:require
   freememo.main

   #?(:clj [ring.adapter.jetty :as ring])
   #?(:clj [ring.util.response :as ring-response])
   #?(:clj [ring.middleware.not-modified :refer [wrap-not-modified]])
   #?(:clj [ring.middleware.resource :refer [wrap-resource]])
   #?(:clj [ring.middleware.content-type :refer [wrap-content-type]])
   #?(:clj [ring.middleware.params :refer [wrap-params]])
   #?(:clj [hyperfiddle.electric-jetty9-ring-adapter3 :as electric-jetty9]) ; jetty 9
   #?(:cljs [hyperfiddle.electric-client3 :as electric-client])
   #?(:cljs [freememo.client-boot :as client-boot])

   #?(:clj clojure.edn)
   #?(:clj clojure.java.io)
   #?(:clj [clojure.tools.logging :as log])
   #?(:clj [freememo.jvm-locale :as jvm-locale])
   #?(:clj [freememo.shell :as shell])
   #?(:clj [freememo.browser-app :as browser-app])))

(defmacro comptime-resource [filename] (some-> filename clojure.java.io/resource slurp clojure.edn/read-string))

(declare wrap-ensure-cache-bust-on-server-deployment)

#?(:clj ; server entrypoint
   (defn -main [& {:strs [http-port] :as args}] ; clojure.main entrypoint, args are strings
     (jvm-locale/pin!)
     (let [config
           ;; Client and server versions must match in prod (dev is not concerned)
           ;; `src-build/build.clj` will compute the common version and store it in `resources/electric-manifest.edn`
           ;; On prod boot, `electric-manifest.edn`'s content is injected here.
           ;; Server is therefore aware of the program version.
           ;; The client's version is injected in the compiled .js file.
           (merge
             (comptime-resource "electric-manifest.edn")
             {:host "0.0.0.0", :port (or (some-> http-port parse-long) 8080),
              :resources-path "public"
              ;; shadow-cljs build manifest path, to get the fingerprinted main.sha1.js file to ensure cache invalidation
              :manifest-path "public/freememo/js/manifest.edn"})]
       (log/info (pr-str config))
       (assert (string? (:hyperfiddle/electric-user-version config)))
       (ring/run-jetty
         (-> (fn [ring-request] (-> (ring-response/not-found "Page not found") (ring-response/content-type "text/plain")))
           (shell/wrap-prod-index-page config)
           (wrap-resource (:resources-path config))
           (browser-app/wrap-browser-app (System/getenv "BROWSER_APP_DIR")) ; the browser app at /app/, see prod.cljc
           (shell/wrap-hashed-bundle-cache-headers)
           (wrap-content-type {:mime-types shell/extra-mime-types})
           (wrap-not-modified)
           (wrap-ensure-cache-bust-on-server-deployment))
         {:host (:host config), :port (:port config), :join? false
          :configurator (fn [server]
                          (electric-jetty9/electric-jetty9-ws-install server "/"
                            (fn [ring-request] (freememo.main/electric-boot ring-request))
                            (fn [next-handler]
                              (-> next-handler
                                (electric-jetty9/wrap-reject-stale-client config)
                                (wrap-params))))
                          ;; Gzip served assets
                          (.setHandler server (doto (new org.eclipse.jetty.server.handler.gzip.GzipHandler)
                                                (.setMinGzipSize 1024)
                                                (.setHandler (.getHandler server)))))}))))

#?(:cljs ; client entrypoint
   (defn ^:export -main []
     ;; Same shape as `prod.cljc` — see `freememo.client-boot` for why the
     ;; continuations are passed explicitly.
     (client-boot/boot!
       (electric-client/reload-when-stale ; hard-reload the page to fetch new assets when a new server version is deployed
         (freememo.main/electric-boot nil)))))  ; boot client-side Electric process


#?(:clj
   (defn wrap-ensure-cache-bust-on-server-deployment [next-handler]
     (fn [ring-req]
       (-> (next-handler ring-req)
         (ring-response/update-header "Cache-Control" (fn [cache-control] (or cache-control "public, max-age=0, must-revalidate")))))))

;; wrap-prod-index-page lives in freememo.shell — prod mounts the same one. This
;; entrypoint installs no wrap-session and no auth routes, so the shell's Google
;; tag never sees an armed session here and never carries the conversion event.
