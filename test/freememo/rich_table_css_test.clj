(ns freememo.rich-table-css-test
  "Table cell borders outside an editor exist twice: under `.fm-rich` in
   index.css (the read-only card views: quiz turn, card history, card compare)
   and unscoped in freememo-anki.css (pushed to Anki as note-model styling).
   Nothing but this test keeps the two copies equal, as rich_list_css_test does
   for list geometry.

   The border colour is `var(--color-border-strong, #808080)`. In the app the
   token resolves (3.32:1 light, 3.52:1 dark on --color-bg-card). Anki has no
   such token, so it paints the fallback, which must reach 3:1 on the light
   card and on night mode. See
   plans/tables-are-boken-in-dark-mode-in-viewer/issues/03-table-borders-in-read-only-card-views.md."
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def ^:private app-path "resources/public/freememo/index.css")
(def ^:private anki-path "resources/public/freememo/freememo-anki.css")
(def ^:private start-marker "/* fm-rich-tables:start */")
(def ^:private end-marker "/* fm-rich-tables:end */")

(defn- marked-block
  "The text from the start marker to the end marker, both included, or nil
   when the file does not hold exactly one of each."
  [css]
  (let [start (str/index-of css start-marker)
        end (str/index-of css end-marker)]
    (when (and start end (< start end)
               (= start (str/last-index-of css start-marker))
               (= end (str/last-index-of css end-marker)))
      (subs css start (+ end (count end-marker))))))

(defn- read-block [path]
  (marked-block (slurp (io/file path))))

(defn- unscope [app-block]
  (str/replace app-block ".fm-rich " ""))

(deftest anki-block-is-the-app-block-without-its-scope
  (let [app (read-block app-path)
        anki (read-block anki-path)]
    (testing "each file holds exactly one marked block"
      (is (some? app))
      (is (some? anki)))
    (testing "removing the `.fm-rich ` prefix from the app block gives the Anki block"
      (is (= anki (unscope app))))
    (testing "the Anki block carries no app scope"
      (is (not (str/includes? anki ".fm-rich"))))
    (testing "every app selector is scoped, so no app table outside a card view changes"
      (is (not (re-find #"(?m)^\s*(table|td|th)\b" (str/replace app #"(?s)/\*.*?\*/" "")))))))

(deftest a-one-character-drift-fails
  (let [app (read-block app-path)
        drifted (str/replace-first app "0.6em" "0.7em")]
    (is (not= app drifted))
    (is (not= (read-block anki-path) (unscope drifted)))))

;; --- Contrast -----------------------------------------------------------------

(defn- luminance
  "WCAG 2 relative luminance of a `#rrggbb` or `#rgb` colour."
  [hex]
  (let [h (subs hex 1)
        h (if (= 3 (count h)) (apply str (mapcat #(vector % %) h)) h)
        channel (fn [i]
                  (let [c (/ (Integer/parseInt (subs h i (+ i 2)) 16) 255.0)]
                    (if (<= c 0.03928) (/ c 12.92) (Math/pow (/ (+ c 0.055) 1.055) 2.4))))]
    (+ (* 0.2126 (channel 0)) (* 0.7152 (channel 2)) (* 0.0722 (channel 4)))))

(defn- contrast [a b]
  (let [[hi lo] (sort > [(luminance a) (luminance b)])]
    (/ (+ hi 0.05) (+ lo 0.05))))

(defn- cell-border
  "The `border` value of the block's `td, th` rule, or nil."
  [block]
  (some->> (str/replace block #"(?s)/\*.*?\*/" "")
           (re-find #"(?s)(?:^|\})\s*(?:\.fm-rich )?td,\s*(?:\.fm-rich )?th\s*\{([^}]*)\}")
           second
           (re-find #"(?m)^\s*border\s*:\s*([^;]+);")
           second
           str/trim))

(defn- token-and-fallback
  "[token fallback-hex] from `1px solid var(--token, #hex)`, or nil."
  [border]
  (when border
    (when-let [[_ token fallback] (re-find #"var\(\s*(--[\w-]+)\s*,\s*(#[0-9a-fA-F]{3,6})\s*\)" border)]
      [token fallback])))

(defn- light-dark-pair
  "The [light dark] hexes of a `--name: light-dark(#a, #b)` definition in css."
  [css token]
  (when-let [[_ l d] (re-find (re-pattern (str "(?m)^\\s*" token
                                               "\\s*:\\s*light-dark\\(\\s*(#[0-9a-fA-F]{3,6})\\s*,\\s*(#[0-9a-fA-F]{3,6})\\s*\\)"))
                              css)]
    [l d]))

;; Anki's backgrounds, from outside this repo: the FreeMemo `.card` sets
;; whitesmoke (#f5f5f5), Anki Desktop's night-mode canvas is #2c2c2c, and
;; AnkiDroid's black theme is #000. #2f2f2f leaves headroom above #2c2c2c.
(def ^:private anki-backgrounds ["#ffffff" "#f5f5f5" "#2f2f2f" "#000000"])

(deftest cells-reach-three-to-one-in-the-app-and-in-anki
  (let [css (slurp (io/file app-path))
        [token fallback] (token-and-fallback (cell-border (read-block app-path)))]
    (testing "the cell border reads the app's strong-border token, with a literal fallback"
      (is (= "--color-border-strong" token))
      (is (some? fallback)))
    (testing "in the app, the token is at least 3:1 on the card background in both themes"
      (let [[tl td] (light-dark-pair css "--color-border-strong")
            [bl bd] (light-dark-pair css "--color-bg-card")]
        (is (every? some? [tl td bl bd]))
        (is (>= (contrast tl bl) 3.0) (str tl " on " bl))
        (is (>= (contrast td bd) 3.0) (str td " on " bd))))
    (testing "in Anki, where the token is undefined, the fallback is at least 3:1 on every background"
      (doseq [bg anki-backgrounds]
        (is (>= (contrast fallback bg) 3.0) (str fallback " on " bg))))
    (testing "the cells keep Anki's padding"
      (is (re-find #"padding:\s*0\.25em 0\.6em;" (read-block app-path))))))

(deftest the-contrast-check-catches-a-weak-colour
  (testing "the formula matches known WCAG figures"
    (is (< 20.99 (contrast "#000" "#fff") 21.01))
    (is (< 3.31 (contrast "#868e96" "#fff") 3.33)))
  (testing "the old translucent grey's paint on white (#b3b3b3) fails"
    (is (< (contrast "#b3b3b3" "#ffffff") 3.0)))
  (testing "a fallback lighter than mid grey fails on the light card"
    (is (< (contrast "#a0a0a0" "#f5f5f5") 3.0)))
  (testing "the parser reads the border of a reformatted block"
    (is (= ["--color-border-strong" "#808080"]
           (token-and-fallback
            (cell-border "/* fm-rich-tables:start */\ntable{}\ntd,\nth {\n  border : 1px solid var( --color-border-strong , #808080 );\n}"))))))
