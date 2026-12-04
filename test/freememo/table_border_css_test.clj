(ns freememo.table-border-css-test
  "Table gridlines must stay visible in both themes.

   Quill 2.0.3 ships `.ql-editor td{border:1px solid #000}`, which is 1.43:1
   on the dark editor background, so the grid all but vanished in dark mode.
   index.css overrides the colour with `--color-border-strong` under the
   bubble-theme prefix, because Quill's stylesheets load after index.css and
   a bare `.ql-editor td` would lose at equal specificity. The code pane's
   rendered Markdown cells (`.code-pane-rendered :is(th, td)`) use the same
   token, not `--color-border` (1.42:1 dark, 1.32:1 light). This test reads
   index.css as text and keeps both rules in place. See
   plans/tables-are-boken-in-dark-mode-in-viewer.md."
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def ^:private css-path "resources/public/freememo/index.css")

(defn- rules
  "Each innermost `selector { body }` in `css`, as [selectors body], where
   `selectors` is the set of the rule's comma-separated selectors with their
   whitespace collapsed. Comments are removed first."
  [css]
  (let [css (str/replace css #"(?s)/\*.*?\*/" "")]
    (for [[_ selector body] (re-seq #"([^{}]+)\{([^{}]*)\}" css)]
      [(set (for [s (str/split selector #",(?![^(]*\))")]
              (str/replace (str/trim s) #"\s+" " ")))
       body])))

(defn- declarations
  "The declarations of a rule body, as a map of property to trimmed value."
  [body]
  (into {}
        (for [decl (str/split body #";")
              :let [[_ p v] (re-find #"(?s)^\s*([a-z-]+)\s*:\s*(.*?)\s*$" decl)]
              :when p]
          [p v])))

(defn- rules-for [css selector]
  (for [[selectors body] (rules css)
        :when (contains? selectors selector)]
    (declarations body)))

(defn- border-colour
  "The value that sets a declaration map's border colour: its `border-color`,
   else its whole `border` shorthand (for example `1px solid var(--x)`), which
   `uses-token?` searches. Nil when it sets neither."
  [decls]
  (or (get decls "border-color")
      (get decls "border")))

(defn- uses-token? [value token]
  (boolean (and value (re-find (re-pattern (str "var\\(\\s*" token "\\s*[,)]")) value))))

(def ^:private quill-cell ".ql-bubble .ql-editor td")

(defn- cell-colours
  "The border colour values of every rule for `selector` in `css`."
  [css selector]
  (keep border-colour (rules-for css selector)))

(defn- quill-cell-colours [css] (cell-colours css quill-cell))

(defn- black-quill-cell-borders
  "Each rule that sets a `.ql-editor td` border (any prefix) to black."
  [css]
  (for [[selectors body] (rules css)
        :when (some #(re-find #"\.ql-editor td(?![\w-])" %) selectors)
        :let [decls (declarations body)
              colour (some #(get decls %) ["border" "border-color" "border-top-color"
                                           "border-right-color" "border-bottom-color"
                                           "border-left-color"])]
        :when (and colour (re-find #"(?i)#000(?:000)?\b|\bblack\b" colour))]
    {:selectors selectors :colour colour}))

(deftest quill-cells-use-the-strong-border-token
  (let [css (slurp (io/file css-path))
        colours (quill-cell-colours css)]
    (testing "a rule for the theme-prefixed Quill cell exists and sets a border colour"
      (is (seq colours)))
    (testing "every such colour comes from --color-border-strong"
      (is (every? #(uses-token? % "--color-border-strong") colours) (pr-str colours)))
    (testing "the override sets only the border colour, so Quill keeps width, style and padding"
      (is (every? #(= #{"border-color"} (set (keys %))) (rules-for css quill-cell))))))

(def ^:private code-pane-cell ".code-pane-rendered :is(th, td)")

(defn- code-pane-cell-colours [css] (cell-colours css code-pane-cell))

(deftest code-pane-cells-use-the-strong-border-token
  (let [colours (code-pane-cell-colours (slurp (io/file css-path)))]
    (testing "the code pane's rendered cell rule exists and sets a border"
      (is (seq colours)))
    (testing "its border colour is --color-border-strong, not the 1.42:1 --color-border"
      (is (every? #(uses-token? % "--color-border-strong") colours) (pr-str colours))
      (is (not-any? #(uses-token? % "--color-border") colours) (pr-str colours)))))

(deftest the-strong-border-token-switches-with-the-theme
  (let [css (slurp (io/file css-path))
        definition (some (fn [[_ body]] (get (declarations body) "--color-border-strong"))
                         (rules css))]
    (is (some? definition))
    (is (str/starts-with? (str definition) "light-dark("))))

(deftest no-quill-cell-border-is-black
  (is (= [] (vec (black-quill-cell-borders (slurp (io/file css-path)))))))

(deftest the-checks-catch-a-regression
  (let [css (slurp (io/file css-path))]
    (testing "the weak token fails the token check"
      (let [weak (str/replace css
                              #"(\.ql-bubble \.ql-editor td\s*\{[^}]*)--color-border-strong"
                              "$1--color-border")]
        (is (not= css weak) "the replacement found the rule")
        (is (not-every? #(uses-token? % "--color-border-strong") (quill-cell-colours weak)))))
    (testing "the weak token fails the code pane check"
      (let [weak (str/replace css
                              #"(\.code-pane-rendered :is\(th, td\)\s*\{[^}]*)--color-border-strong"
                              "$1--color-border")]
        (is (not= css weak) "the replacement found the rule")
        (is (some #(uses-token? % "--color-border") (code-pane-cell-colours weak)))
        (is (not-every? #(uses-token? % "--color-border-strong") (code-pane-cell-colours weak)))))
    (testing "reformatted whitespace still parses"
      (is (= ["var(--color-border-strong)"]
             (vec (quill-cell-colours ".ql-bubble   .ql-editor\n td{\n  border-color :  var(--color-border-strong) ;\n}")))))
    (testing "the guard sees Quill's own rule and a black shorthand"
      (is (= 1 (count (black-quill-cell-borders ".ql-editor td{border:1px solid #000;padding:2px 5px}"))))
      (is (= 1 (count (black-quill-cell-borders ".x, .ql-snow .ql-editor td { border-color: black }"))))
      (is (= [] (vec (black-quill-cell-borders ".ql-editor tdx{border:1px solid #000}")))))))
