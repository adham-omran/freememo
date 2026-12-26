(ns freememo.called-local-test
  "A local must not hide a function of its own file and then be called.

   The shape this catches: `(let [!x (atom nil) x (e/watch !x)] … (x res))`, where
   the file also has `(defn x …)`. The call then goes to the watched value, which is
   nil, and the whole page stops. Both builds compile it with 0 warnings. From
   2026-11-02 to 2026-12-26 the Quiz stopped in this way after each AI grade.

   A static check, read from source with no Electric compile. It knows a value by
   the form it comes from: `e/watch` and `atom` give no function. A local from any
   other form can be a function, so the check says nothing about it."
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def ^:private resolver
  "Reads `::alias/kw` and syntax-quote without loading any namespace."
  (reify clojure.lang.LispReader$Resolver
    (currentNS [_] 'user)
    (resolveClass [_ s] s)
    (resolveAlias [_ s] s)
    (resolveVar [_ s] s)))

(defn- read-forms
  "Every top-level form of `text`, CLJS branches of reader conditionals."
  [text]
  (binding [*reader-resolver* resolver
            *read-eval* false
            *default-data-reader-fn* (fn [_tag v] v)]
    (let [rdr (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. text))
          opts {:read-cond :allow :features #{:cljs} :eof ::eof}]
      (loop [acc []]
        (let [form (read opts rdr)]
          (if (= ::eof form) acc (recur (conj acc form))))))))

(defn- head-name [form]
  (when (and (seq? form) (symbol? (first form))) (name (first form))))

(defn- functions
  "The names that the `defn` and `defn-` forms of `forms` define."
  [forms]
  (into #{} (comp (filter #(#{"defn" "defn-"} (head-name %))) (map second)) forms))

(defn- value-locals
  "The symbols that the binding vector `v` binds to a value that is not a function."
  [v]
  (into #{} (keep (fn [[sym form]] (when (and (symbol? sym) (#{"watch" "atom"} (head-name form))) sym)))
    (partition 2 v)))

(defn- called?
  "Whether `form` calls the symbol `sym`. A quoted list is not a call."
  [sym form]
  (cond
    (= "quote" (head-name form)) false
    (and (seq? form) (= sym (first form))) true
    (coll? form) (boolean (some #(called? sym %) form))
    :else false))

(defn called-locals
  "Post: the functions of the source `text` that a local value hides at a call."
  [text]
  (let [forms (read-forms text)
        functions (functions forms)]
    (set (for [form (tree-seq coll? seq forms)
               :when (and (seq? form) (vector? (second form)))
               sym (value-locals (second form))
               :when (and (functions sym) (called? sym (drop 2 form)))]
           sym))))

(deftest finds-a-call-of-a-hidden-function
  (testing "the shape that stopped the Quiz"
    (is (= '#{grade-error}
          (called-locals "(defn grade-error [res] res)
                          (e/defn F [] (let [!e (atom nil) grade-error (e/watch !e)] (case 1 (reset! !e (grade-error 2)))))"))))
  (testing "a local with a name of its own"
    (is (= #{} (called-locals "(defn grade-error [res] res)
                               (e/defn F [] (let [!e (atom nil) failure (e/watch !e)] (reset! !e (grade-error 2)) (Show failure)))"))))
  (testing "a hidden function that nothing calls there"
    (is (= #{} (called-locals "(defn grade-error [res] res)
                               (e/defn F [] (let [grade-error (e/watch !e)] (Show grade-error)))")))))

(deftest no-page-calls-a-hidden-function
  (let [files (->> (file-seq (io/file "src"))
                (filter #(re-find #"\.clj[cs]$" (.getName ^java.io.File %))))]
    (is (< 100 (count files)) "the test reads the sources")
    (doseq [file files]
      (is (= #{} (called-locals (slurp file)))
        (str (str/replace (.getPath ^java.io.File file) "\\" "/")
          " calls a local value as a function. Give the local another name.")))))
