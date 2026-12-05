(ns freememo.wcag-contrast
  "WCAG 2 relative luminance and contrast ratio, for the CSS tests that pin a
   colour pair (rich_table_css_test, table_cell_colour_css_test). A colour is
   a `#rrggbb` or `#rgb` string, or an `[r g b]` vector of 0-255 channels."
  (:require [clojure.string :as str]))

(defn rgb
  "`colour` as `[r g b]`."
  [colour]
  (if (string? colour)
    (let [h (subs colour 1)
          h (if (= 3 (count h)) (str/join (mapcat #(vector % %) h)) h)]
      (mapv #(Integer/parseInt (subs h % (+ % 2)) 16) [0 2 4]))
    colour))

(defn luminance
  "WCAG 2 relative luminance of `colour`."
  [colour]
  (let [ch (fn [c] (let [c (/ c 255.0)]
                     (if (<= c 0.04045) (/ c 12.92) (Math/pow (/ (+ c 0.055) 1.055) 2.4))))
        [r g b] (rgb colour)]
    (+ (* 0.2126 (ch r)) (* 0.7152 (ch g)) (* 0.0722 (ch b)))))

(defn contrast
  "The WCAG contrast ratio of two colours, 1 to 21."
  [a b]
  (let [[hi lo] (sort > [(luminance a) (luminance b)])]
    (/ (+ hi 0.05) (+ lo 0.05))))
