(ns build
  (:require [clojure.java.io :as io]
            [freememo.release-notes :as notes]
            [freememo.release-version :as release-version]
            [clojure.java.shell :as shell]
            [clojure.tools.build.api :as b]
            [clojure.tools.logging :as log]
            [shadow.cljs.devtools.api :as shadow-api]
            [shadow.cljs.devtools.server :as shadow-server]))

(def electric-user-version (b/git-process {:git-args "describe --tags --long --always --dirty"}))

;; Deployed short commit SHA, baked into electric-manifest.edn for the About
;; readout. nil under a Docker build (context has no .git) — the deploy's
;; :git-commit arg supplies it there, same as :version.
(def default-git-commit (b/git-process {:git-args "rev-parse --short HEAD"}))

;; The Release Version of HEAD (ADR 0002), baked beside the Electric cache key.
;; nil under a Docker build (no .git): the deploy's :release-version arg supplies it.
(def default-release-version
  (try (release-version/of-commit) (catch Exception _ nil)))

(defn print-release-version
  "Print the Release Version of a commit, and nothing else. This is the one
   entry point for a shell: `clojure -X:build build/print-release-version`
   (tools/release/release-version.sh wraps it). Optional arg `:commit \"<rev>\"`."
  [{:keys [commit]}]
  (println (release-version/of-commit (or (some-> commit str) "HEAD"))))

(defn build-client "
invoke like: clj -X:build:prod build-client`
Add `:source-map true` for a bundle that ships a `.js.map` file, to attribute
profile time to namespaces (plans/low-end-tablet-performance). The deploy never
passes it, so the default bundle stays the same.
Note: do not use `clj -T`, because Electric shadow compilation requires
application classpath to be available"
  [{:keys [optimize debug verbose version shadow-build git-commit source-map release-version]
    :or {optimize true, debug false, verbose false, source-map false, version electric-user-version, shadow-build :prod, git-commit default-git-commit, release-version default-release-version}
    :as config}]
  (log/info 'build-client (pr-str config #_argmap))
  (b/delete {:path "resources/public/freememo/js"})
  (b/delete {:path "resources/electric-manifest.edn"})

  ; bake electric-user-version into artifact, cljs and clj
  (b/write-file {:path "resources/electric-manifest.edn" :content (-> config (dissoc :version :shadow-build :source-map) (assoc :hyperfiddle/electric-user-version version :git-commit git-commit :release-version release-version))})

  ; "java.lang.NoClassDefFoundError: com/google/common/collect/Streams" is fixed by
  ; adding com.google.guava/guava {:mvn/version "31.1-jre"} to deps,
  ; see https://hf-inc.slack.com/archives/C04TBSDFAM6/p1692636958361199
  (shadow-server/start!)
  (as->
      (shadow-api/release shadow-build
        {:debug   debug,
         :verbose verbose,
         :config-merge
         [{:compiler-options (cond-> {:optimizations (if optimize :advanced :simple)}
                               source-map (assoc :source-map true))
           :closure-defines  {'hyperfiddle.electric-client3/ELECTRIC_USER_VERSION version}}]})
      shadow-status (assert (= shadow-status :done) "shadow-api/release error")) ; fail build on error
  (shadow-server/stop!)
  (log/info "client built"))

(def class-dir "target/classes")

(defn- case-sensitive?
  "Whether the filesystem holding `dir` tells `a` from `A`."
  [dir]
  (let [probe (io/file dir "case-probe")]
    (io/make-parents probe)
    (spit probe "")
    (try (not (.exists (io/file dir "CASE-PROBE")))
         (finally (.delete probe)))))

(defn- sh! [& args]
  (let [{:keys [exit err]} (apply shell/sh args)]
    (when-not (zero? exit)
      (throw (ex-info (str (first args) " failed: " err) {:args args})))))

(defn- in-case-sensitive-image
  "Run `(f mount)` with a Case-sensitive APFS image attached at `mount`.
   Post: the image is detached, even when `f` throws."
  [f]
  (let [image (.getAbsolutePath (io/file "target/classes.sparseimage"))
        mount (.getAbsolutePath (io/file "target/classes-cs"))]
    (sh! "hdiutil" "create" "-size" "8g" "-type" "SPARSE" "-fs" "Case-sensitive APFS"
      "-volname" "freememo-classes" image)
    (.mkdirs (io/file mount))
    (sh! "hdiutil" "attach" "-nobrowse" "-mountpoint" mount image)
    (try (f mount)
         (finally (sh! "hdiutil" "detach" "-force" mount)))))

(defn uberjar
  "Build the client, then the uberjar.

   `:build/aot true` compiles the server ahead of time, for the desktop jar.
   AOT compiling Electric writes classes whose names differ only in case,
   such as `electric3$Apply` and `electric3$apply`. On a case-insensitive
   disk, the default on macOS, they collide, and the jar fails at launch with
   NoClassDefFoundError (wrong name). They collide in the class directory and
   also in the temporary folders where compile-clj and uber stage their
   files, which the JVM fixes at startup. So on such a disk the build runs
   this function again, in a child JVM whose class directory and temporary
   folder are on a Case-sensitive APFS image. A jar entry keeps its case, so
   the jar itself is correct anywhere.
   `:build/class-dir` and `:build/staged` are that child's arguments."
  [{:keys [optimize debug verbose ::jar-name, ::skip-client, ::aot, ::staged, version, aliases, shadow-build]
    :or {optimize true, debug false, verbose false, skip-client false, aot false, version electric-user-version, aliases [:prod], shadow-build :prod}
    :as args}]
  ; careful, shell quote escaping combines poorly with clj -X arg parsing, strings read as symbols
  (log/info 'uberjar (pr-str args))
  (let [jar-name (or (some-> jar-name str) ; override for Dockerfile builds to avoid needing to reconstruct the name
                   (format "freememo-%s.jar" version))
        class-dir (or (some-> (::class-dir args) str) class-dir)]
    (when-not staged
      (b/delete {:path "target"})
      (when-not skip-client
        (build-client (select-keys args [:optimize :debug :verbose :version :shadow-build :git-commit :release-version]))))
    (if (and aot (not staged) (not (case-sensitive? "target")))
      (in-case-sensitive-image
        (fn [mount]
          (.mkdirs (io/file mount "tmp"))
          (sh! "clojure" "-J-Xss4m" (str "-J-Djava.io.tmpdir=" mount "/tmp")
            "-X:build:prod" "uberjar"
            ":build/jar-name" (pr-str jar-name) ":build/aot" "true" ":build/staged" "true"
            ":build/class-dir" (pr-str (str mount "/classes")) ":version" (pr-str version))))
      (let [basis (b/create-basis {:project "deps.edn" :aliases aliases})]
        (b/copy-dir {:target-dir class-dir :src-dirs ["src" "src-prod" "resources"]})
        (b/write-file {:path (str class-dir "/" notes/resource-name)
                       :content (notes/public-entries (slurp "CHANGELOG.md" :encoding "UTF-8"))})
        ;; The desktop jar starts on the user's computer at every launch, so it
        ;; is AOT compiled: from source, `prod` and its dependencies compile for
        ;; about 70 s before the port opens. The server deploy keeps source
        ;; loading. Compile after copy-dir, so each class is newer than its
        ;; source and Clojure loads the class.
        (when aot
          (log/info "aot: compiling prod")
          (b/compile-clj {:basis basis
                          :src-dirs ["src" "src-prod"]
                          :class-dir class-dir
                          :ns-compile '[prod freememo.local-install]
                          :java-opts ["-Xss4m"]}))
        (b/uber {:class-dir class-dir
                 :uber-file (str "target/" jar-name)
                 :basis     basis})
        (log/info jar-name)))))
