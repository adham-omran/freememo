(ns dev-jetty9 ; require :jetty9 deps alias
  (:require
   freememo.main
   #?(:cljs [freememo.client-boot :as client-boot])

   #?(:clj [shadow.cljs.devtools.api :as shadow-cljs-compiler])
   #?(:clj [shadow.cljs.devtools.server :as shadow-cljs-compiler-server])
   #?(:clj [clojure.tools.logging :as log])
   #?(:clj [freememo.jvm-locale :as jvm-locale])

   #?(:clj [ring.adapter.jetty :as ring])
   #?(:clj [ring.util.response :as ring-response])
   #?(:clj [ring.middleware.resource :refer [wrap-resource]])
   #?(:clj [ring.middleware.content-type :refer [wrap-content-type]])
   #?(:clj [hyperfiddle.electric-jetty9-ring-adapter3 :refer [electric-jetty9-ws-install]])))

(comment (-main)) ; repl entrypoint

#?(:clj ; server entrypoint
   (defn -main [& args]
     (jvm-locale/pin!)
     (log/info "Starting Electric compiler and server...")

     (shadow-cljs-compiler-server/start!)
     (shadow-cljs-compiler/watch :dev-jetty9)

     (def server (ring/run-jetty
                   (-> ; ring middlewares – applied bottom up:
                     (fn [ring-request] ; 3. index page fallback
                         (-> (ring-response/resource-response "index.dev.html" {:root "public/freememo"})
                           (ring-response/content-type "text/html")))
                     (wrap-resource "public") ; 2. serve assets from disk.
                     (wrap-content-type)) ; 1. boilerplate – to server assets with correct mime/type.
                   {:host "0.0.0.0", :port 8080, :join? false
                    :configurator (fn [server] ; tune jetty
                                    (electric-jetty9-ws-install server "/" (fn [ring-request] (freememo.main/electric-boot ring-request))))}))
     (log/info "👉 http://0.0.0.0:8080")))

(declare browser-process)
#?(:cljs ; client entrypoint
   (defn ^:dev/after-load ^:export -main []
     ;; Same shape as dev.cljc — see freememo.client-boot for why the
     ;; continuations are passed explicitly.
     (set! browser-process
       (client-boot/boot! (freememo.main/electric-boot nil)))))  ; boot client-side Electric process

#?(:cljs
   (defn ^:dev/before-load stop! [] ; for hot code reload at dev time
     ;; `boot!`'s thunk records the stop as deliberate, so no banner.
     (when browser-process (browser-process)) ; tear down electric browser process
     (set! browser-process nil)))

(comment
  (shadow-cljs-compiler-server/stop!)
  (.stop server) ; stop jetty server
  )
