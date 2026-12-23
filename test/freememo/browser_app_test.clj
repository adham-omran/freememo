(ns freememo.browser-app-test
  "The browser app at /app/: which file each path serves, and with which headers.

   A hash-named file never changes, so it is `immutable` for one year.
   `index.html`, `version.json` and `sw.js` change under a fixed name, so they
   are `no-cache`. See ticket 01 of the browser app."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [freememo.browser-app :as browser-app]
            [ring.middleware.content-type :refer [wrap-content-type]]
            [ring.middleware.not-modified :refer [wrap-not-modified]]))

(def ^:private immutable "public, max-age=31536000, immutable")

(def ^:private folders (atom []))

(use-fixtures :each
  (fn [t]
    (try (t)
      (finally
        (doseq [dir @folders, f (reverse (file-seq dir))] (io/delete-file f true))
        (reset! folders [])))))

(defn- folder
  "A new folder that holds `files`, a map of file name to text. The fixture
   deletes it after the test."
  [files]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory "browser-app-test"
                       (make-array java.nio.file.attribute.FileAttribute 0)))]
    (swap! folders conj dir)
    (doseq [[name text] files] (spit (io/file dir name) text))
    (.getPath dir)))

(defn- passed [_] {:status 299 :headers {} :body "next"})

(defn- get-uri [handler uri]
  (handler {:uri uri :request-method :get :headers {}}))

(defn- body-text [response]
  (let [body (:body response)]
    (cond (bytes? body) (String. ^bytes body "UTF-8")
          (instance? java.io.File body) (slurp body)
          :else body)))

(deftest the-app-path-serves-index-html-as-no-cache
  (let [h (browser-app/wrap-browser-app passed (folder {"index.html" "<!doctype html><title>app</title>"}))
        r (get-uri h "/app/")]
    (is (= 200 (:status r)))
    (is (= "<!doctype html><title>app</title>" (body-text r)))
    (is (= "text/html; charset=utf-8" (get-in r [:headers "Content-Type"])))
    (is (= "no-cache" (get-in r [:headers "Cache-Control"])))
    (testing "the ETag is the content's hash, and no date is sent, so a restored older file is never a 304"
      (is (re-matches #"\"[0-9a-f]{64}\"" (get-in r [:headers "ETag"])))
      (is (nil? (get-in r [:headers "Last-Modified"]))))))

(deftest version-json-and-the-service-worker-are-no-cache
  (let [h (browser-app/wrap-browser-app passed (folder {"index.html" "page"
                                                   "version.json" "{\"archive\":\"a\"}"
                                                   "sw.js" "self.addEventListener"}))]
    (doseq [[uri text type] [["/app/index.html" "page" "text/html; charset=utf-8"]
                             ["/app/version.json" "{\"archive\":\"a\"}" "application/json; charset=utf-8"]
                             ["/app/sw.js" "self.addEventListener" "text/javascript; charset=utf-8"]]]
      (testing uri
        (let [r (get-uri h uri)]
          (is (= 200 (:status r)))
          (is (= text (body-text r)))
          (is (= type (get-in r [:headers "Content-Type"])))
          (is (= "no-cache" (get-in r [:headers "Cache-Control"]))))))))

(def ^:private hash64 "3711ae2a2dca7c4ce58589c006fc72f4bd5a163c66b04837110a11fe83798b08")

(deftest a-hash-named-file-is-immutable-for-one-year
  (let [names {(str hash64 ".bin") "application/octet-stream"
               (str hash64 ".idx") "application/octet-stream"
               (str "ir." hash64 ".wasm") "application/wasm"
               (str "boot." hash64 ".mjs") "text/javascript; charset=utf-8"
               (str "index." hash64 ".css") "text/css; charset=utf-8"
               (str "app.run.manifest." hash64 ".json") "application/json; charset=utf-8"
               (str "build." hash64 ".json") "application/json; charset=utf-8"
               (str "favicon." hash64 ".svg") "image/svg+xml"
               (str "inter-latin-opsz-normal." hash64 ".woff2") "font/woff2"}
        h (browser-app/wrap-browser-app passed (folder (zipmap (keys names) (keys names))))]
    (doseq [[name type] names]
      (testing name
        (let [r (get-uri h (str "/app/" name))]
          (is (= 200 (:status r)))
          (is (= name (body-text r)))
          (is (= type (get-in r [:headers "Content-Type"])))
          (is (= immutable (get-in r [:headers "Cache-Control"]))))))))

(defn- not-found? [r]
  (and (= 404 (:status r))
       (= "no-store" (get-in r [:headers "Cache-Control"]))
       (= "text/plain; charset=utf-8" (get-in r [:headers "Content-Type"]))))

(deftest a-miss-under-app-is-a-404-that-no-cache-keeps
  (let [h (browser-app/wrap-browser-app passed (folder {"index.html" "page"
                                                   "publish.log" "private"
                                                   "builds.json" "[]"
                                                   (str hash64 ".exe") "x"
                                                   (str hash64 ".bin") "module"}))]
    (doseq [uri [(str "/app/" (subs hash64 1) "0.bin")       ; a hash-named file that is not there
                 "/app/publish.log"                           ; the folder's own files
                 "/app/builds.json"
                 (str "/app/" hash64 ".exe")                  ; an extension that is not served
                 (str "/app/" (.toUpperCase hash64) ".bin")
                 (str "/app/sub/" hash64 ".bin")              ; no sub-folder
                 "/app/../config.edn"
                 "/app/x/../index.html"
                 "/app/%2e%2e/config.edn"
                 "/app/.index.html"
                 "/app/sign-in"]]
      (testing uri
        (is (not-found? (get-uri h uri)))))))

(deftest every-other-path-goes-to-the-next-handler
  (let [h (browser-app/wrap-browser-app passed (folder {"index.html" "page"}))]
    (doseq [uri ["/" "/application" "/apps/index.html" "/freememo/index.css" "/api/release"]]
      (testing uri
        (is (= 299 (:status (get-uri h uri))))))))

(deftest app-with-no-slash-redirects-to-the-folder
  (let [r (get-uri (browser-app/wrap-browser-app passed (folder {"index.html" "page"})) "/app")]
    (is (= 302 (:status r)))
    (is (= "/app/" (get-in r [:headers "Location"])))
    (testing "the body is empty text, so wrap-content-type adds no octet-stream type"
      (is (= "text/plain; charset=utf-8" (get-in r [:headers "Content-Type"]))))))

(deftest a-server-with-no-folder-answers-404-under-app
  (let [h (browser-app/wrap-browser-app passed nil)]
    (is (not-found? (get-uri h "/app/")))
    (is (not-found? (get-uri h "/app/version.json")))
    (is (= 299 (:status (get-uri h "/"))))))

(deftest a-server-has-the-app-only-when-the-folder-has-a-page
  (is (true? (browser-app/served? (folder {"index.html" "page"}))))
  (is (false? (browser-app/served? (folder {}))) "production has an empty folder before the first publish")
  (is (false? (browser-app/served? "/no/such/folder")))
  (is (false? (browser-app/served? "")))
  (is (false? (browser-app/served? nil)) "a Local Install names no folder"))

(deftest a-browser-revalidates-version-json-by-its-bytes
  ;; The middleware of `prod/start-server!` that reads or changes these headers.
  (let [dir (folder {"index.html" "page" "version.json" "{\"archive\":\"B\"}"})
        h (-> passed (browser-app/wrap-browser-app dir) wrap-content-type wrap-not-modified)
        held (get-in (get-uri h "/app/version.json") [:headers "ETag"])
        ;; The response has no Last-Modified, so a browser sends If-None-Match alone.
        ask (fn [] (h {:uri "/app/version.json" :request-method :get
                       :headers {"if-none-match" held}}))]
    (testing "no change: 304 with no body"
      (let [r (ask)]
        (is (= 304 (:status r)))
        (is (nil? (:body r)))))
    (testing "a rollback writes the older file with an older date: the browser gets it"
      (spit (io/file dir "version.json") "{\"archive\":\"A\"}")
      (.setLastModified (io/file dir "version.json") 0)
      (let [r (ask)]
        (is (= 200 (:status r)))
        (is (= "{\"archive\":\"A\"}" (body-text r)))))))

(deftest the-media-type-survives-the-content-type-middleware
  (let [h (-> passed (browser-app/wrap-browser-app (folder {(str hash64 ".bin") "m"})) wrap-content-type)]
    (is (= "application/octet-stream"
           (get-in (get-uri h (str "/app/" hash64 ".bin")) [:headers "Content-Type"])))))

(deftest only-get-and-head-read-the-folder
  (let [h (browser-app/wrap-browser-app passed (folder {"index.html" "page"}))]
    (is (= 200 (:status (h {:uri "/app/" :request-method :head :headers {}}))))
    (let [r (h {:uri "/app/" :request-method :post :headers {}})]
      (is (= 405 (:status r)))
      (is (= "GET, HEAD" (get-in r [:headers "Allow"]))))))
