(ns freememo.cloze-context
  "The Cloze Context: the text that Add cloze card… puts in the Cloze text
   around the Selected Passage, with the passage as deletion `c1`
   (plans/cmd-shift-a-with-selection-should-place-it-in-the.md, D17 to D23,
   docs/adr/0005-cloze-from-selection-takes-cmd-shift-x.md).

   Pure and on both peers, so a JVM test reaches it. The surfaces read the
   block and the offsets (`freememo.selected-passage/cloze-source`). Offsets
   count UTF-16 units on both peers, as `subs` does."
  (:require [clojure.string :as str]))

(def ^:private sentence-end?
  "The characters that end a sentence when white space follows them."
  #{\. \! \? \؟ \…})

(defn- boundary?
  "True when a sentence ends just before index `i` of `text`: the character
   before `i` ends one, and white space follows it."
  [text i]
  (and (pos? i) (< i (count text))
    (contains? sentence-end? (.charAt ^String text (dec i)))
    (str/blank? (subs text i (inc i)))))

(defn- trim-bounds
  "Post: [s e] moved inward past the white space at either end of
   `text`'s [s e), with s <= e."
  [text s e]
  (let [ws? #(str/blank? (subs text % (inc %)))
        s (loop [s s] (if (and (< s e) (ws? s)) (recur (inc s)) s))
        e (loop [e e] (if (and (> e s) (ws? (dec e))) (recur (dec e)) e))]
    [s e]))

(defn cloze-context
  "The sentence or sentences of a block that hold a passage.

   Pre : `text` is the block's text. 0 <= start <= end <= (count text).
   Post: [s e], s <= start and end <= e unless white space at the passage's
         ends lies outside them. A sentence ends after `.`, `!`, `?`, `؟` or
         `…` followed by white space, or at the end of the block. So
         \"e.g. \" ends one, which is accepted (D17). [s e) holds no white
         space at either end."
  [text start end]
  (let [n (count text)
        s (or (some #(when (boundary? text %) %) (range start 0 -1)) 0)
        e (or (some #(when (boundary? text %) %) (range (max end 1) n)) n)]
    (trim-bounds text s e)))

(defn line-context
  "The lines of a block that hold a passage, for the code pane's source view
   (D23), where a sentence means nothing.

   Pre : as `cloze-context`.
   Post: [s e] from the start of the passage's first line to the end of its
         last, with no white space at either end."
  [text start end]
  (let [s (or (when (pos? start)
                (some-> (str/last-index-of text "\n" (dec start)) inc))
              0)
        e (or (str/index-of text "\n" end) (count text))]
    (trim-bounds text s e)))

(defn- escape-html [s]
  (str/escape s {\& "&amp;" \< "&lt;" \> "&gt;"}))

(defn- build-cloze-html
  "Post: nil when the passage holds only white space. Otherwise one `<p>` of
   escaped plain text: the context `bounds-fn` gives, with the passage as
   `{{c1::…}}`. `line-fn` turns the text of each part into its final form."
  [bounds-fn line-fn text start end]
  (let [[start end] (trim-bounds text start end)]
    (when (< start end)
      (let [[s e] (bounds-fn text start end)
            part #(-> (subs text %1 %2) escape-html line-fn)]
        (str "<p>" (part s start) "{{c1::" (part start end) "}}" (part end e) "</p>")))))

(defn cloze-html
  "The Cloze text that Add cloze card… makes from a rendered view (D17).

   Pre : `text` is the text of the block around the selection. 0 <= start <=
         end <= (count text) name the passage in it.
   Post: nil when the passage is blank. Otherwise the Cloze Context
         (`cloze-context`) as escaped plain text in one `<p>`, with the passage,
         trimmed, as the one deletion `{{c1::…}}`. Each run of white space
         becomes one space, because a rendered block's text keeps the line
         breaks of its source."
  [text start end]
  (build-cloze-html cloze-context #(str/replace % #"\s+" " ") text start end))

(defn cloze-lines-html
  "The Cloze text that Add cloze card… makes from the code pane's source view
   (D23).

   Pre : as `cloze-html`, where `text` is the file's source.
   Post: nil when the passage is blank. Otherwise the lines that hold the
         passage (`line-context`) as escaped plain text in one `<p>`, with a
         `<br>` at each line break and the passage as `{{c1::…}}`. Indentation
         inside the lines is kept."
  [text start end]
  (build-cloze-html line-context #(str/replace % #"\r?\n" "<br>") text start end))
