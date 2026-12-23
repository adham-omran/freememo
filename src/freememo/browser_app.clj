(ns freememo.browser-app
  "Serves the browser app at `/app/` from a folder on disk, on the origin of the
   Electric app, with no CORS code.

   `publish.mjs` fills the folder. It holds the files of the last 4
   builds, `index.html`, `sw.js` and `version.json`. `version.json` names the
   current build. A rollback publishes an older build again, and that writes an
   older `version.json`. Production mounts the folder read-only and names it in
   `BROWSER_APP_DIR`. See
   ticket 01 of the browser app."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.security MessageDigest)))

(def ^:private no-cache-files
  "The files whose bytes change under a fixed name. sw.js reads `index.html` and
   `version.json` from the network first for the same reason."
  #{"index.html" "version.json" "sw.js"})

(def ^:private media-types
  "The media type of each extension that the folder serves. A file with another
   extension is not served."
  {"html"  "text/html; charset=utf-8"
   "json"  "application/json; charset=utf-8"
   "js"    "text/javascript; charset=utf-8"
   "mjs"   "text/javascript; charset=utf-8"
   "css"   "text/css; charset=utf-8"
   "wasm"  "application/wasm"
   "bin"   "application/octet-stream"
   "idx"   "application/octet-stream"
   "svg"   "image/svg+xml"
   "woff2" "font/woff2"})

(def ^:private hash-named
  "A name that holds the SHA-256 of the file's bytes: dot-separated words, the
   64 hex digits, and an extension. `<hash>.bin`, `ir.<hash>.wasm` and
   `build.<hash>.json` match. No `/` and no `..` can match.
   Keep it the same as `hashNamed` in sw.js and publish.mjs."
  #"(?:[A-Za-z0-9_@-]+\.)*[0-9a-f]{64}\.([a-z0-9]+)")

(defn- extension [name] (subs name (inc (.lastIndexOf ^String name "."))))

(defn- sha-256-hex [^bytes bytes]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256") bytes)]
    (apply str (map #(format "%02x" (bit-and % 0xff)) digest))))

(def ^:private plain-no-store
  "The headers of an answer that is not a file of the folder."
  {"Content-Type" "text/plain; charset=utf-8" "Cache-Control" "no-store"})

(defn- no-cache-response
  "A small file whose bytes change under its name. The ETag is the hash of the
   bytes, and no Last-Modified goes out. A rollback writes an older file. With
   dates, Ring would answer 304 to a browser that holds the newer file."
  [file name]
  (let [bytes (java.nio.file.Files/readAllBytes (.toPath ^java.io.File file))]
    {:status 200
     :headers {"Content-Type" (media-types (extension name))
               "Cache-Control" "no-cache"
               "ETag" (str "\"" (sha-256-hex bytes) "\"")}
     :body bytes}))

(defn- immutable-response
  "A hash-named file. Its bytes never change, so a browser keeps it for one
   year and never asks again."
  [^java.io.File file name]
  {:status 200
   :headers {"Content-Type" (media-types (extension name))
             "Content-Length" (str (.length file))
             "Cache-Control" "public, max-age=31536000, immutable"}
   :body file})

(def ^:private not-found
  "A miss. `no-store`, so that a file which a publish adds a moment later is
   not a 404 in a cache."
  {:status 404 :headers plain-no-store :body "Not found"})

(defn- serve
  "The response for the file `name` of the folder `dir`. Only the three
   no-cache files and hash-named files of a known media type are served."
  [dir name]
  (let [file (when dir (io/file dir name))
        servable? (and file
                       (or (contains? no-cache-files name)
                           (some-> (re-matches hash-named name) second media-types))
                       (.isFile ^java.io.File file))]
    (cond
      (not servable?) not-found
      (contains? no-cache-files name) (no-cache-response file name)
      :else (immutable-response file name))))

(defn configured-dir
  "The folder that this server serves at `/app/`, or nil."
  []
  (System/getenv "BROWSER_APP_DIR"))

(defn served?
  "Whether `/app/` shows a page, so that a link to it works. A server can name a folder
   that is still empty."
  [dir]
  (and (not (str/blank? dir)) (.isFile (io/file dir "index.html"))))

(defn wrap-browser-app
  "Answer each path under `/app/` from the folder `dir`, and pass every other
   path to `handler`. With a nil `dir`, the server has no browser app. Then each
   path under `/app/` answers 404, and the Electric page never answers there."
  [handler dir]
  (fn [request]
    (let [^String uri (:uri request)]
      (cond
        (= uri "/app")
        {:status 302 :headers (assoc plain-no-store "Location" "/app/") :body ""}

        (not (.startsWith uri "/app/"))
        (handler request)

        (not (#{:get :head} (:request-method request)))
        {:status 405 :headers (assoc plain-no-store "Allow" "GET, HEAD") :body "Method not allowed"}

        :else
        (serve (when-not (str/blank? dir) dir)
               (if (= uri "/app/") "index.html" (subs uri 5)))))))
