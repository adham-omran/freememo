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

(defn- ws?
  "True when index `i` of `text` holds white space. A no-break space counts on
   both peers: the JVM's `str/blank?` misses it and the browser's does not,
   and Quill writes one wherever two spaces meet."
  [^String text i]
  (and (< -1 i (count text))
    (boolean (re-matches #"[\s\u00A0]" (subs text i (inc i))))))

(defn- boundary?
  "True when a sentence ends just before index `i` of `text`: the character
   before `i` ends one, and white space follows it."
  [text i]
  (and (pos? i) (< i (count text))
    (contains? sentence-end? (.charAt ^String text (dec i)))
    (ws? text i)))

(defn- trim-bounds
  "Post: [s e] moved inward past the white space at either end of
   `text`'s [s e), with s <= e."
  [text s e]
  (let [s (loop [s s] (if (and (< s e) (ws? text s)) (recur (inc s)) s))
        e (loop [e e] (if (and (> e s) (ws? text (dec e))) (recur (dec e)) e))]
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

(defn text-layer-text
  "The text of a PDF page's text layer, the block Add cloze card… cuts a PDF
   passage's Cloze Context from (D2, D23).

   PDF.js 3 lays a page's text out as absolutely placed spans, each often a
   part of a line, with a `<br>` after the last span of each line. No element
   groups a line, and a line's spans hold no space where the line ends. So
   the whole layer is the block: a sentence cut over spans or over lines
   stays whole, and `cloze-html` makes each line break one space.

   Pre : `parts` is the layer in document order: the text of each text node,
         and :br for each `<br>`.
   Post: the strings joined, with a newline for each :br. Its offsets are the
         ones `freememo.selected-passage` reads from the live range."
  [parts]
  (apply str (map #(if (= :br %) \newline %) parts)))

;; — The document editor (D23): the Cloze text keeps the editor's
;;   stored form. The editor reads the HTML of three ranges, so the cuts are
;;   made in document indices, and the join below makes one paragraph.

(def embed-char
  "The character an embed (a formula, an image) stands as in a line's text,
   so that an offset in the text is an offset in the document."
  (char 0xFFFC))

(defn embed-text
  "Post: the text of a Quill delta's inserts, `inserts` in order, where each
   string stays as it is and any other insert (an embed) is one `embed-char`.
   Its length is the inserts' length in the document."
  [inserts]
  (apply str (map #(if (string? %) % embed-char) inserts)))

(defn editor-cloze-ranges
  "The three ranges of the document editor that Add cloze card… reads the
   stored form of: before the passage, the passage, after it (D17, D23).

   Pre : `passage` is the text of the selection [index, index + (count
         passage)), embeds as `embed-char` (`embed-text`). `line-at` takes a
         document index and gives {:start :text} of the line that holds it:
         its first index and its text, without the newline, embeds as
         `embed-char`.
   Post: nil when `passage` holds only white space. Otherwise
         [[s ps] [ps pe] [pe e]], each a [from to) in document indices.
         [ps pe) is the selection without the white space at its ends. s is
         the start of the first sentence that holds ps, in ps's line, and e
         the end of the last sentence that holds pe, in the line of pe - 1
         (`cloze-context`). A passage across lines keeps its line breaks."
  [passage index line-at]
  (let [n (count passage)
        lead (count (take-while #(ws? passage %) (range n)))
        trail (count (take-while #(ws? passage %) (range (dec n) (dec lead) -1)))]
    (when (< lead (- n trail))
      (let [ps (+ index lead)
            pe (- (+ index n) trail)
            {fs :start ft :text} (line-at ps)
            {ls :start lt :text} (line-at (dec pe))
            [s _] (cloze-context ft (- ps fs) (count ft))
            [_ e] (cloze-context lt 0 (min (count lt) (- pe ls)))]
        [[(+ fs s) ps] [ps pe] [pe (max pe (+ ls e))]]))))

(def ^:private block-tag
  "The block elements a range's stored form wraps its lines in."
  "(?:p|h[1-6]|blockquote|li|ol|ul|div)(?=[\\s>/])")

(def ^:private empty-block
  "A block that holds only a `<br>`: how Quill writes an empty line."
  (re-pattern (str "(<" block-tag "[^>]*>)<br\\s*/?>(</" block-tag "[^>]*>)")))

(def ^:private block-boundary
  (re-pattern (str "</" block-tag "[^>]*>(?:\\s*</" block-tag "[^>]*>)*"
                   "(?:\\s*<" block-tag "[^>]*>)+")))

(def ^:private block-open-or-close
  (re-pattern (str "</?" block-tag "[^>]*>")))

(defn- inline-html
  "Post: `html`, the stored form of a range, with its block wrappers taken
   off. A break between two blocks becomes one `<br>`, so the lines of the
   range stay apart inside one paragraph. An empty line stays one empty line,
   and a code block's lines (`div`s) become lines too."
  [html]
  (-> (or html "")
    (str/replace empty-block "$1$2")
    (str/replace block-boundary "<br>")
    (str/replace block-open-or-close "")))

(defn join-cloze-html
  "The Cloze text that Add cloze card… makes from the document editor.

   Pre : `before`, `passage` and `after` are the stored form of the three
         ranges `editor-cloze-ranges` gives. A part may arrive wrapped in
         `<p>` or another block, or bare.
   Post: one `<p>`: before, then `{{c1::` passage `}}`, then after. Inline
         formatting (bold, links, formulas) is kept as it came, so a passage
         inside a bold run keeps its bold inside the deletion. A line break
         inside a part becomes `<br>`."
  [before passage after]
  (str "<p>" (inline-html before) "{{c1::" (inline-html passage) "}}" (inline-html after) "</p>"))
