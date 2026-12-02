(ns freememo.hierarchy-row-cells-test
  "The Hierarchy Panel's rows take their style from CSS classes.

   Electric applies each inline style property as its own reactive prop, so a
   row with about 12 inline properties per cell cost that many prop nodes on
   each mount, and a scroll mounts rows all the time
   (.claude/rules/virtual-scroll.md, \"Put cell styling in CSS\"). Inline styles
   stay only for the two values that depend on data and cannot be a class:
   the row's `--order` and the cell's `--depth`.

   No database."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.hierarchy-side-panel :as hsp]))

(def ^:private src-path "src/freememo/hierarchy_side_panel.cljc")
(def ^:private css-path "resources/public/freememo/index.css")

(defn- read-source-forms [path]
  (with-open [reader (java.io.PushbackReader. (io/reader path))]
    (binding [*read-eval* false]
      (loop [forms []]
        (let [form (read {:eof ::eof :read-cond :allow :features #{:clj}} reader)]
          (if (= ::eof form)
            forms
            (recur (conj forms form))))))))

(defn- css-classes
  "Every class name that a selector in index.css names."
  []
  (set (map second (re-seq #"\.([A-Za-z_][\w-]*)" (slurp css-path)))))

(defn- defn-form [forms sym]
  (first (filter #(and (seq? %) (= 'e/defn (first %)) (= sym (second %))) forms)))

(defn- style-maps
  "Every value of a `:style` key in a map anywhere inside `form`."
  [form]
  (->> (tree-seq coll? seq form)
       (filter map?)
       (keep :style)))

(def ^:private allowed-inline #{:--order :--depth})

(deftest hierarchy-row-styles-only-its-data-values-inline
  (let [row (defn-form (read-source-forms src-path) 'HierarchyRow)
        styles (style-maps row)]
    (is (some? row) "HierarchyRow is an e/defn in the panel source")
    (testing "each inline :style is a literal map, so this test can read it"
      (is (every? map? styles) (pr-str (remove map? styles))))
    (testing "an inline :style holds only --order or --depth"
      (is (= #{}
             (reduce into #{} (map #(remove allowed-inline (keys %))
                                   (filter map? styles))))))
    (testing "the row still positions itself and indents by depth"
      (is (= #{:--order :--depth} (reduce into #{} (map keys styles)))))))

(def ^:private kinds
  ["pdf" "epub" "web" "wikipedia" "markdown" "audio" "video" "video-playlist"
   "youtube" "supermemo" "poem" "repo" "commit" "dir" "code" "gdoc"
   "gdoc-snapshot" "basic"])

(deftest each-kind-badge-is-a-class
  (testing "each kind maps to a text and a modifier class, not a colour"
    (doseq [kind kinds]
      (let [[text class] (hsp/side-panel-badge kind)]
        (is (and (string? text) (seq text)) kind)
        (is (and (string? class) (str/starts-with? class "type-badge-"))
            (str kind " -> " (pr-str class))))))
  (testing "a page row has no badge, because it shows p.<n>"
    (is (nil? (hsp/side-panel-badge "page"))))
  (testing "an unknown kind has no badge"
    (is (nil? (hsp/side-panel-badge "no-such-kind"))))
  (testing "each badge class has a rule in index.css"
    (let [css (css-classes)]
      (doseq [class (distinct (map (comp second hsp/side-panel-badge) kinds))]
        (is (contains? css class) class)))))

(deftest each-row-class-has-a-rule-in-index-css
  ;; A class with no rule renders the row unstyled, with no error.
  (let [css (css-classes)
        classes (->> (re-seq #"hierarchy-row-[a-z-]*[a-z]" (slurp src-path))
                     distinct)]
    (is (seq classes) "the row uses hierarchy-row classes")
    (doseq [class classes]
      (is (contains? css class) class))))
