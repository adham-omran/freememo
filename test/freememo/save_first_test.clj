(ns freememo.save-first-test
  "`freememo.save-first` must not lead back to the Learn Session, the Topic
   View, the Topic Page or the content toolbar, so the extract toolbar's Done
   and the subset review's Next can require it with no cycle
   (plans/fix-open-risks/issues/01-save-first-namespace.md).

   The walk reads the `ns` form of each source file on both peers (`:clj` and
   `:cljs` reader features), so a require inside a reader conditional counts
   on the peer that sees it. It needs no database and no build."
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(defn- source-file
  "The `src/` file of `ns-sym`, or nil for a namespace outside this app."
  [ns-sym]
  (let [base (-> (name ns-sym) (str/replace "-" "_") (str/replace "." "/"))]
    (some (fn [ext]
            (let [f (io/file "src" (str base ext))]
              (when (.exists f) f)))
          [".cljc" ".clj" ".cljs"])))

(defn- ns-form
  "The `ns` form of `file`, read with the reader feature `platform`."
  [file platform]
  (with-open [r (java.io.PushbackReader. (io/reader file))]
    (binding [*read-eval* false]
      (read {:read-cond :allow :features #{platform}} r))))

(defn- required
  "The namespace symbols that the `ns` form `form` requires."
  [form]
  (for [clause (drop 2 form)
        :when (and (seq? clause) (#{:require :require-macros :use} (first clause)))
        spec (rest clause)
        :let [sym (cond (symbol? spec) spec
                        (sequential? spec) (first spec))]
        :when (symbol? sym)]
    sym))

(defn- reachable
  "Every app namespace that `root` requires, directly or not, on `platform`."
  [root platform]
  (loop [todo [root] seen #{}]
    (if-let [n (first todo)]
      (if (seen n)
        (recur (rest todo) seen)
        (let [f (source-file n)
              deps (if f (required (ns-form f platform)) [])]
          (recur (concat (rest todo) deps) (conj seen n))))
      seen)))

(defn- forbidden?
  [ns-sym]
  (or (#{'freememo.learn-session 'freememo.topic-page 'freememo.document-view} ns-sym)
      (str/starts-with? (name ns-sym) "freememo.content-toolbar")))

(deftest save-first-requires-no-path-back-to-its-callers
  (doseq [platform [:clj :cljs]]
    (testing (str platform)
      (let [deps (reachable 'freememo.save-first platform)]
        (is (contains? deps 'freememo.editor-pane)
            "the walk reaches the editor pane, so it reads real files")
        (is (empty? (filter forbidden? deps)))))))

(deftest the-learn-session-uses-the-shared-steps
  (testing "the Learn Session requires save-first and no longer defines its steps"
    (is (contains? (set (required (ns-form (source-file 'freememo.learn-session) :clj)))
                   'freememo.save-first))
    (let [text (slurp (source-file 'freememo.learn-session))]
      (doseq [step ["pending-edit" "mark-edit-saved!" "hold-editor!" "release-editor!"
                    "finish-topic!*" "save-then-act!*" "editor-body-kind?"
                    "next-gate-closed?" "tap-allowed?" "mark-gate" "tap-next!" "advanced!"]]
        (is (not (str/includes? text (str "(defn " step " ")))
            step)
        (is (not (str/includes? text (str "(defn " step "\n")))
            step)))))
