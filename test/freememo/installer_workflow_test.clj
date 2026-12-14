(ns freememo.installer-workflow-test
  "Ticket 17: the installers workflow runs in the public repository, so every
   file it names must survive tools/publish-clean/EXCLUDED, and the asset names
   must follow the one documented pattern."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(def ^:private workflow (io/file (str "." "github") "workflows" "installers.yml"))

(defn- excluded-paths []
  (->> (str/split-lines (slurp "tools/publish-clean/EXCLUDED"))
    (map str/trim)
    (remove #(or (str/blank? %) (str/starts-with? % "#")))))

(defn- excluded? [path]
  (some #(or (= path %) (str/starts-with? path (str % "/"))) (excluded-paths)))

(defn- repo-paths-in [text]
  (->> (re-seq #"(?:tools|src|resources|src-build|src-prod)/[A-Za-z0-9_./-]+|deps\.edn" text)
    (map #(str/replace % #"[.]+$" ""))
    distinct))

(deftest workflow-uses-only-public-paths
  (let [paths (repo-paths-in (slurp workflow))]
    (is (seq paths))
    (doseq [p paths]
      (testing p
        (is (not (excluded? p)) (str p " is excluded from the public history"))))
    (doseq [p ["tools/installer/build.mjs" "tools/installer/asset-names.mjs" "tools/installer/smoke.sh"
               "tools/release/prune.sh" "resources/public/freememo/icon-512.png"
               "resources/public/favicon.ico"]]
      (testing p
        (is (.exists (io/file p)))
        (is (not (excluded? p)))))))

(deftest workflow-publishes-only-after-every-asset-is-attached
  (let [text (slurp workflow)
        at (fn [s] (str/index-of text s))]
    (is (at "Check the draft lists every asset"))
    (is (< (at "Check the draft lists every asset") (at "--draft=false") (str/last-index-of text "prune.sh")))
    (is (str/includes? text "needs: [version, linux, macos, windows]")
        "the release job waits for every installer job")))

(deftest asset-names-follow-the-pattern
  (let [names (-> (.. (ProcessBuilder. ^java.util.List ["node" "tools/installer/asset-names.mjs" "26.11.13832"])
                    (redirectErrorStream true) start)
                (.getInputStream) slurp str/split-lines)]
    (is (= ["freememo-26.11.13832-macos-arm64.dmg" "freememo-26.11.13832-windows-x64.msi"
            "freememo-26.11.13832-linux-x64.deb" "freememo-26.11.13832-app.jar"
            "freememo-26.11.13832-release.json"]
           names))
    (is (every? #(re-matches #"freememo-[0-9]+[.][0-9]+[.][0-9]+-(macos-arm64[.]dmg|windows-x64[.]msi|linux-x64[.]deb|app[.]jar|release[.]json)" %) names))))

(defn- run-node [& args]
  (-> (.. (ProcessBuilder. ^java.util.List (into ["node" "tools/installer/asset-names.mjs"] args))
        (redirectErrorStream true) start)
    (.getInputStream) slurp str/trim))

(deftest the-signature-asset-is-optional-and-named-by-the-jar
  (is (= "freememo-26.11.13832-app.jar.sig" (run-node "26.11.13832" "sig")))
  (is (not (str/includes? (run-node "26.11.13832") ".sig"))
      "the feed does not require it: App Update is off until the key exists"))

(deftest the-workflow-signs-before-it-attaches-and-refuses-without-the-secret
  (let [text (slurp workflow)
        at (fn [s] (str/index-of text s))]
    (is (str/includes? text "APP_UPDATE_SIGNING_KEY"))
    (is (< (at "Sign the app jar") (at "Attach the assets to the draft") (at "--draft=false")))
    (is (str/includes? text "openssl pkeyutl -sign -rawin"))
    (is (str/includes? text "Refusing to publish an unsigned app jar"))
    (is (str/includes? text "app-update-public-key.b64"))))

(deftest the-installer-build-bakes-in-the-bootstrap-and-the-public-key
  (let [build (slurp "tools/installer/build.mjs")]
    (is (str/includes? build "'--main-jar', 'freememo-boot.jar', '--main-class', 'FreememoBoot'"))
    (is (str/includes? build "-Dfreememo.update-public-key="))
    (is (str/includes? build "App Update is off")
        "no public key file: one log line, and no key in the launcher"))
  (is (.exists (io/file "tools/installer/bootstrap/FreememoBoot.java")))
  (is (not (excluded? "tools/installer/bootstrap/FreememoBoot.java"))))

(def ^:private caches-workflow (io/file (str "." "github") "workflows" "caches.yml"))

(defn- cache-keys [text]
  (set (map second (re-seq #"key: ([^\n]+)" text))))

(deftest the-default-branch-fills-the-caches-that-tag-runs-restore
  (testing "a tag run cannot restore a cache that another tag saved, so a tag run only restores"
    (let [text (slurp workflow)]
      (is (not (re-find #"actions/cache@" text)))
      (is (not (str/includes? text "actions/cache/save@")))
      (is (= 4 (count (re-seq #"actions/cache/restore@" text))))))
  (testing "caches.yml runs on main and saves every key that installers.yml restores"
    (let [text (slurp caches-workflow)]
      (is (str/includes? text "branches: [main]"))
      (is (str/includes? text "actions/cache/save@"))
      (is (= (cache-keys (slurp workflow)) (cache-keys text)))
      (is (str/includes? text "build.mjs --fetch-only"))
      (is (str/includes? text "ref: ${{ env.CACHE_REF }}")
          "the keys follow the commit that the next release builds, not main's files")))
  (testing "each tag run asks main to fill the caches for the commit it built"
    (let [text (slurp workflow)]
      (is (str/includes? text "gh workflow run caches.yml --ref main -f ref=\"$GITHUB_SHA\""))
      (is (str/includes? text "actions: write"))
      (is (= 4 (count (re-seq #"restore-keys:" text)))
          "an older cache still restores after deps.edn or build.mjs changes")))
  (testing "both workflows download the Clojure dependencies with the mirror fallback"
    (is (str/includes? (slurp workflow) "tools/release/fetch-clojure-deps.sh"))
    (is (str/includes? (slurp caches-workflow) "tools/release/fetch-clojure-deps.sh"))
    (is (str/includes? (slurp "tools/release/fetch-clojure-deps.sh")
                       "maven-central.storage-download.googleapis.com")))
  (testing "every file caches.yml uses reaches the public repository"
    (doseq [p (repo-paths-in (slurp caches-workflow))]
      (testing p
        (is (.exists (io/file p)))
        (is (not (excluded? p)))))))

(deftest a-maven-download-falls-back-to-the-mirror
  (let [build (slurp "tools/installer/build.mjs")]
    (is (str/includes? build "https://repo1.maven.org/maven2"))
    (is (str/includes? build "https://maven-central.storage-download.googleapis.com/maven2"))
    (is (< (str/index-of build "repo1.maven.org") (str/index-of build "maven-central.storage-download"))
        "Maven Central first, the mirror second")))
