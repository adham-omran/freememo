(ns freememo.addon-downloads-test
  "Each add-on download URL in Settings names a file that the repository ships.
   Reads the manifests and `dist/` under `extensions/`. No network, no database.
   See `plans/put-the-correct-link-to-the-zotero-extension.md`."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.addon-downloads :as ad]))

(def addons
  "Each add-on: its directory under `extensions/`, its URL and its file name."
  [{:name "FreeMemo Web Capture" :dir "chrome"
    :url ad/web-capture-url :file-name ad/web-capture-file-name}
   {:name "FreeMemo for Zotero" :dir "zotero"
    :url ad/zotero-url :file-name ad/zotero-file-name}])

(defn manifest-version [dir]
  (-> (io/file "extensions" dir "manifest.json") slurp (json/parse-string true) :version))

(defn last-segment [url] (peek (str/split url #"/")))

(deftest each-url-is-a-raw-url-on-unstable-of-the-public-repository
  (doseq [{:keys [name dir url]} addons]
    (testing name
      (is (str/starts-with?
           url (str "https://github.com/adham-omran/freememo/raw/refs/heads/unstable/extensions/"
                    dir "/dist/"))))))

(deftest each-url-names-the-file-name-the-namespace-states
  (doseq [{:keys [name url file-name]} addons]
    (testing name
      (is (= file-name (last-segment url))))))

(deftest each-file-name-embeds-the-manifest-version
  (doseq [{:keys [name dir file-name]} addons]
    (testing name
      (let [v (manifest-version dir)]
        (is (string? v))
        (is (str/includes? file-name (str "-" v ".")))))))

(deftest each-file-exists-in-the-addon-dist
  (doseq [{:keys [name dir file-name]} addons]
    (testing name
      (is (.isFile (io/file "extensions" dir "dist" file-name))))))
