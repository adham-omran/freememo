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

;; The Update Feed of FreeMemo for Zotero (D8, D17, ADR-0009). An installed plugin
;; reads the manifest's `update_url`, and installs the highest `version` in the feed.

(def zotero-manifest
  (-> (io/file "extensions/zotero/manifest.json") slurp (json/parse-string true)))

(def zotero-feed-updates
  (-> (io/file "extensions/zotero/updates.json") slurp (json/parse-string false)
      (get-in ["addons" "freememo@freememo.net" "updates"])))

(defn version-parts [v] (mapv parse-long (str/split v #"\.")))

(def unstable-raw-base
  "https://raw.githubusercontent.com/adham-omran/freememo/unstable/extensions/zotero/")

(deftest the-manifest-update-url-is-the-feed-on-unstable
  (is (= (str unstable-raw-base "updates.json")
         (get-in zotero-manifest [:applications :zotero :update_url])
         ad/zotero-update-feed-url)))

(deftest the-feed-highest-version-is-the-manifest-version
  (let [highest (last (sort-by (comp version-parts #(get % "version")) zotero-feed-updates))]
    (is (= (:version zotero-manifest) (get highest "version")))
    (testing "its update_link names the file the Settings button downloads, on unstable"
      (is (= ad/zotero-update-link (get highest "update_link")))
      (is (= (str unstable-raw-base "dist/" ad/zotero-file-name) ad/zotero-update-link))
      (is (= (last-segment ad/zotero-url) (last-segment (get highest "update_link")))))))

(deftest every-feed-update-link-is-on-unstable-and-names-a-file-in-dist
  (is (seq zotero-feed-updates))
  (doseq [{:strs [version update_link]} zotero-feed-updates]
    (testing version
      (is (str/starts-with? update_link (str unstable-raw-base "dist/")))
      (is (= (str "freememo-zotero-plugin-" version ".xpi") (last-segment update_link)))
      (is (.isFile (io/file "extensions/zotero/dist" (last-segment update_link)))))))
