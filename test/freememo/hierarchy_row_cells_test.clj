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
  "Every class name that index.css names outside a comment."
  []
  (let [css (str/replace (slurp css-path) #"(?s)/\*.*?\*/" "")]
    (set (map second (re-seq #"\.([A-Za-z_][\w-]*)" css)))))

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

(def ^:private kind-tones
  "Each kind's badge text and colour token, as the inline background gave them
   before the colour became a class. A swapped tone fails here."
  {"pdf" ["PDF" "pdf"] "epub" ["EPUB" "epub"] "web" ["Web" "web"]
   "wikipedia" ["Web" "web"] "markdown" ["MD" "web"] "audio" ["Audio" "web"]
   "video" ["Video" "video"] "video-playlist" ["Playlist" "video"]
   "youtube" ["YouTube" "video"] "supermemo" ["SuperMemo" "supermemo"]
   "poem" ["Poem" "epub"] "repo" ["Repo" "occlusion"]
   "commit" ["Commit" "occlusion"] "dir" ["Folder" "occlusion"]
   "code" ["Code" "web"] "gdoc" ["Google Doc" "occlusion"]
   "gdoc-snapshot" ["Snapshot" "web"] "basic" ["E" "epub"]})

(deftest each-kind-badge-is-a-class
  (testing "each kind maps to its text and its tone's modifier class, not a colour"
    (doseq [[kind [text tone]] kind-tones]
      (is (= [text (str "type-badge-tone-" tone)] (hsp/side-panel-badge kind)) kind)))
  (testing "a page row has no badge, because it shows p.<n>"
    (is (nil? (hsp/side-panel-badge "page"))))
  (testing "an unknown kind has no badge"
    (is (nil? (hsp/side-panel-badge "no-such-kind"))))
  (testing "each tone class sets the same colour token as the old inline background"
    (let [css (slurp css-path)]
      (doseq [tone (distinct (map (comp second val) kind-tones))]
        (is (re-find (re-pattern (str "\\.type-badge-tone-" tone
                                      "\\s*\\{\\s*background:\\s*var\\(--color-badge-" tone "\\)"))
                     css)
            tone)))))

(deftest the-cell-class-carries-the-open-and-done-states
  (is (= "hierarchy-row-cell" (hsp/hierarchy-cell-class false false)))
  (is (= "hierarchy-row-cell hierarchy-row-cell--current" (hsp/hierarchy-cell-class true false)))
  (is (= "hierarchy-row-cell hierarchy-row-cell--done" (hsp/hierarchy-cell-class false true)))
  (is (= "hierarchy-row-cell hierarchy-row-cell--current hierarchy-row-cell--done"
         (hsp/hierarchy-cell-class true true))))

(deftest each-row-class-has-a-rule-in-index-css
  ;; A class with no rule renders the row unstyled, with no error.
  ;; The class tokens of the source's string literals, so a comment that
  ;; names a class neither adds nor hides one.
  (let [css (css-classes)
        classes (->> (read-source-forms src-path)
                     (tree-seq coll? seq)
                     (filter string?)
                     (mapcat #(str/split % #"\s+"))
                     (filter #(re-matches #"hierarchy-row-[a-z-]*[a-z]" %))
                     distinct)]
    (is (seq classes) "the row uses hierarchy-row classes")
    (doseq [class classes]
      (is (contains? css class) class))))

(deftest the-card-row-styles-only-its-data-values-inline
  ;; Cards in Hierarchy (plans/supermemo-like-view-of-cards.md D21).
  (let [row (defn-form (read-source-forms src-path) 'HierarchyCardRow)
        styles (style-maps row)]
    (is (some? row) "HierarchyCardRow is an e/defn in the panel source")
    (is (every? map? styles))
    (is (= #{:--order :--depth} (reduce into #{} (map keys styles))))
    (testing "a card row is not draggable and not a drop target"
      (is (not-any? #{'tree-dnd/DragDropRow!} (tree-seq coll? seq row))))))

(deftest each-card-badge-is-a-type-badge-class-with-a-rule
  (let [css (css-classes)]
    (doseq [[kind text] {"basic" "Basic" "cloze" "Cloze" "overlapping" "Overlap"
                         "occlusion" "Occlusion" "score" "Score"}]
      (is (= [text (str "type-badge-" kind)] (hsp/card-badge kind)) kind)
      (is (contains? css (str "type-badge-" kind)) kind))
    (is (= ["Basic" "type-badge-basic"] (hsp/card-badge "no-such-kind")))))
