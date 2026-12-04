(ns freememo.table-cell-colour-css-test
  "Imported table cells keep their stored colours, and dark mode dims them.

   The cleaner keeps a cell's literal `background-color` and `color`, and
   Quill moves them onto a span around the cell's text. Wikipedia's pastels
   (`#BBF3BB` win, `#FFBBBB` loss, 120 times in one World Cup article) then
   glare on the dark page. In dark mode only, index.css paints such a span
   through `filter: brightness(…)`. The stored HTML is never rewritten, the
   hue (the meaning) stays, and the text, which `.ql-editor
   [style*=\"background-color\"]` forces to #111, stays readable.

   This test reads index.css as text. It checks that the rule exists in both
   dark-mode shapes (the system setting and the explicit setting), that no
   light-mode rule paints such a span, and it computes the WCAG contrast of
   the text on each dimmed Wikipedia colour. See
   plans/tables-are-boken-in-dark-mode-in-viewer/issues/04-pale-imported-cell-colours-in-dark-mode.md."
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def ^:private css-path "resources/public/freememo/index.css")

(defn- strip-comments [css] (str/replace css #"(?s)/\*.*?\*/" ""))

(defn- rules
  "Each innermost `selector { body }` in `css`, as [selectors body], where
   `selectors` is the set of the rule's comma-separated selectors with their
   whitespace collapsed."
  [css]
  (for [[_ selector body] (re-seq #"([^{}]+)\{([^{}]*)\}" (strip-comments css))]
    [(set (for [s (str/split selector #",(?![^(]*\))")]
            (str/replace (str/trim s) #"\s+" " ")))
     body]))

(defn- declarations [body]
  (into {}
        (for [decl (str/split body #";")
              :let [[_ p v] (re-find #"(?s)^\s*([a-z-]+)\s*:\s*(.*?)\s*$" decl)]
              :when p]
          [p v])))

(defn- dark-media-blocks
  "The contents of each `@media (prefers-color-scheme: dark) { … }` block."
  [css]
  (map second
       (re-seq #"(?s)@media\s*\(\s*prefers-color-scheme\s*:\s*dark\s*\)\s*\{((?:[^{}]*\{[^{}]*\})*)\s*\}"
               (strip-comments css))))

(defn- top-level
  "`css` with every `@media … { … }` block removed."
  [css]
  (str/replace (strip-comments css) #"(?s)@media[^{]*\{(?:[^{}]*\{[^{}]*\})*\s*\}" ""))

(def ^:private cell-span ".ql-editor td [style*=\"background-color\"]")
(def ^:private system-dark (str "body:not([data-theme=\"light\"]) " cell-span))
(def ^:private explicit-dark (str "body[data-theme=\"dark\"] " cell-span))

(defn- filters-for [css-rules selector]
  (for [[selectors body] css-rules
        :when (contains? selectors selector)
        :let [f (get (declarations body) "filter")]
        :when f]
    f))

(defn- brightness
  "The factor of a `brightness(x)` filter value, or nil."
  [value]
  (some->> value (re-matches #"brightness\(\s*([0-9.]+)\s*\)") second parse-double))

(defn- cell-filters
  "The dark-mode filter values: [system-setting explicit-setting]."
  [css]
  [(mapcat #(filters-for (rules %) system-dark) (dark-media-blocks css))
   (filters-for (rules (top-level css)) explicit-dark)])

(def ^:private coloured-link
  "A link inside a coloured cell span, and a link that carries the colour
   itself, as Quill writes it when the link is the cell's only content."
  {:inside " a" :on-link ".ql-editor td a[style*=\"background-color\"]"})

(defn- link-colours
  "The dark-mode colour of each link shape in a coloured cell, as
   {shape [system-setting explicit-setting]}."
  [css]
  (let [colour (fn [css-rules selector]
                 (for [[selectors body] css-rules
                       :when (contains? selectors selector)
                       :let [c (get (declarations body) "color")]
                       :when c]
                   c))
        selector (fn [gate shape]
                   (if (= shape :inside)
                     (str gate " " cell-span " a")
                     (str gate " " (:on-link coloured-link))))]
    (into {}
          (for [shape (keys coloured-link)]
            [shape [(mapcat #(colour (rules %) (selector "body:not([data-theme=\"light\"])" shape))
                            (dark-media-blocks css))
                    (colour (rules (top-level css)) (selector "body[data-theme=\"dark\"]" shape))]]))))

(defn- light-mode-cell-filters
  "Each top-level selector that reaches a coloured cell span without the
   explicit dark-theme gate, so it would paint in light mode."
  [css]
  (for [[selectors _] (rules (top-level css))
        s selectors
        :when (and (re-find #"td (?:a)?\[style\*=\"background-color\"\]" s)
                   (not (str/starts-with? s "body[data-theme=\"dark\"]")))]
    s))

(deftest dark-mode-dims-imported-cell-colours
  (let [css (slurp (io/file css-path))
        [system explicit] (cell-filters css)]
    (testing "the system dark setting (Auto) has the rule"
      (is (= 1 (count system)) (pr-str system)))
    (testing "the explicit dark setting has the rule"
      (is (= 1 (count explicit)) (pr-str explicit)))
    (testing "both shapes set the same brightness filter"
      (is (= system explicit))
      (is (every? brightness (concat system explicit))))))

(deftest dark-mode-links-in-coloured-cells-take-the-cell-text-colour
  ;; The dark-theme link blue #60a5fa is 2.02:1 on #BBF3BB and 1.82:1 once
  ;; dimmed, so a team-name link in a World Cup cell could not be read.
  (is (= {:inside [["#111"] ["#111"]] :on-link [["#111"] ["#111"]]}
         (link-colours (slurp (io/file css-path))))))

(deftest light-mode-cells-are-unchanged
  (let [css (slurp (io/file css-path))]
    (is (= [] (vec (light-mode-cell-filters css))))
    (testing "the forced dark text on any inline highlight stays"
      (is (some #(= "#111" (get (declarations (second %)) "color"))
                (filter #(contains? (first %) ".ql-editor [style*=\"background-color\"]")
                        (rules (top-level css))))))))

;; --- Contrast -----------------------------------------------------------------

(defn- rgb [hex]
  (let [h (subs hex 1)
        h (if (= 3 (count h)) (apply str (mapcat #(vector % %) h)) h)]
    (mapv #(Integer/parseInt (subs h % (+ % 2)) 16) [0 2 4])))

(defn- dim
  "`[r g b]` through `brightness(factor)`: each sRGB channel scaled, as Chrome
   paints it."
  [factor channels]
  (mapv #(min 255 (Math/round (double (* factor %)))) channels))

(defn- luminance [[r g b]]
  (let [ch (fn [c] (let [c (/ c 255.0)]
                     (if (<= c 0.04045) (/ c 12.92) (Math/pow (/ (+ c 0.055) 1.055) 2.4))))]
    (+ (* 0.2126 (ch r)) (* 0.7152 (ch g)) (* 0.0722 (ch b)))))

(defn- contrast [a b]
  (let [[hi lo] (sort > [(luminance a) (luminance b)])]
    (/ (+ hi 0.05) (+ lo 0.05))))

(def ^:private wikipedia-cell-colours
  "World Cup group tables (#BBF3BB advance, #BBF3FF, #FFBBBB, #FFFFBB) and the
   {{Yes}}, {{No}} templates (#9EFF9E, #FFC7C7)."
  ["#BBF3BB" "#BBF3FF" "#FFBBBB" "#FFFFBB" "#9EFF9E" "#FFC7C7"])

(def ^:private cell-text-colours
  "The forced #111, and the `color:black` that Wikipedia stores with the
   background, which wins over #111 as an inline style."
  ["#111" "#000"])

(deftest dimmed-cells-keep-readable-text-and-lose-their-glare
  (let [factor (brightness (first (second (cell-filters (slurp (io/file css-path))))))]
    (is (some? factor))
    (when factor
      (doseq [bg wikipedia-cell-colours
              text cell-text-colours
              :let [dimmed-bg (dim factor (rgb bg))
                    ratio (contrast (dim factor (rgb text)) dimmed-bg)]]
        (testing (str text " on " bg " dimmed by " factor)
          (is (>= ratio 4.5) (format "%.2f:1" ratio))))
      (testing "the dark-theme link blue fails on a dimmed cell, which is why links take #111"
        (is (< (contrast (dim factor (rgb "#60a5fa")) (dim factor (rgb "#BBF3BB"))) 3)))
      (doseq [bg wikipedia-cell-colours]
        (testing (str bg " gives off at most half its light")
          (is (<= (luminance (dim factor (rgb bg))) (* 0.5 (luminance (rgb bg))))))))))

(deftest the-checks-catch-a-regression
  (testing "an ungated filter on the cell span is a light-mode change"
    (is (= [cell-span] (vec (light-mode-cell-filters (str cell-span "{filter:brightness(.65)}"))))))
  (testing "an ungated link rule on the cell span is a light-mode change"
    (is (= [(str cell-span " a")] (vec (light-mode-cell-filters (str cell-span " a{color:#111}"))))))
  (testing "an ungated rule on a link that carries the colour is a light-mode change"
    (is (= [(:on-link coloured-link)]
           (vec (light-mode-cell-filters (str (:on-link coloured-link) "{color:#111}"))))))
  (testing "the explicit gate is not a light-mode change"
    (is (= [] (vec (light-mode-cell-filters (str explicit-dark "{filter:brightness(.65)}"))))))
  (testing "a rule inside the dark media block is found, and a missing one is not"
    (is (= [["brightness(0.65)"] ["brightness(0.65)"]]
           (cell-filters (str "@media (prefers-color-scheme: dark) {\n  " system-dark
                              " { filter: brightness(0.65); }\n}\n"
                              explicit-dark " { filter: brightness(0.65); }"))))
    (is (= [[] []] (cell-filters ".x{color:red}"))))
  (testing "too little dimming fails the glare check, too much fails the text check"
    (is (> (luminance (dim 0.95 (rgb "#FFFFBB"))) (* 0.5 (luminance (rgb "#FFFFBB")))))
    (is (< (contrast (dim 0.4 (rgb "#111")) (dim 0.4 (rgb "#FFBBBB"))) 4.5))))
