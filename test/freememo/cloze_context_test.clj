(ns freememo.cloze-context-test
  "Add cloze card… cuts the Cloze Context out of the passage's block
   (plans/cmd-shift-a-with-selection-should-place-it-in-the.md, D17)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.cloze-context :as cc]))

(defn- context
  "The Cloze Context `cc/cloze-context` cuts from `text` around `passage`,
   which occurs in it once."
  [text passage]
  (let [start (str/index-of text passage)
        [s e] (cc/cloze-context text start (+ start (count passage)))]
    (subs text s e)))

(def freetown "The capital of Sierra Leone is Freetown. It lies on the coast.")

(deftest cloze-context-takes-the-sentences-that-hold-the-passage
  (testing "a passage inside one sentence"
    (is (= "The capital of Sierra Leone is Freetown." (context freetown "Freetown")))
    (is (= "It lies on the coast." (context freetown "coast"))))
  (testing "a passage across two sentences"
    (is (= freetown (context freetown "Freetown. It"))))
  (testing "a passage at the start and at the end of the block"
    (is (= "The capital of Sierra Leone is Freetown." (context freetown "The")))
    (is (= "It lies on the coast." (context freetown "coast."))))
  (testing "a block with no end mark is one sentence"
    (is (= "a heading with no mark" (context "a heading with no mark" "no"))))
  (testing "! ? and … end a sentence"
    (is (= "Why?" (context "Stop! Why? Wait… then go" "Why")))
    (is (= "then go" (context "Stop! Why? Wait… then go" "go"))))
  (testing "\"e.g.\" splits the sentence, which is acceptable"
    (is (= "a fox." (context "Use an animal, e.g. a fox. Then stop." "fox"))))
  (testing "an Arabic sentence that ends in ؟"
    (is (= "ما عاصمة سيراليون؟" (context "ما عاصمة سيراليون؟ إنها فريتاون." "عاصمة")))
    (is (= "إنها فريتاون." (context "ما عاصمة سيراليون؟ إنها فريتاون." "فريتاون")))))

(defn- cloze
  "The Cloze text `build` makes from `text` with `passage`, which occurs in it
   once, as the passage."
  [build text passage]
  (let [start (str/index-of text passage)]
    (build text start (+ start (count passage)))))

(deftest cloze-html-is-escaped-plain-text-with-one-c1
  (testing "the passage becomes c1 inside its sentence, in one paragraph"
    (is (= "<p>The capital of Sierra Leone is {{c1::Freetown}}.</p>"
           (cloze cc/cloze-html freetown "Freetown"))))
  (testing "< and & are text, escaped, and there is one c1"
    (let [html (cloze cc/cloze-html "First. If a < b & b < c then a < c. Last." "b < c")]
      (is (= "<p>If a &lt; b &amp; {{c1::b &lt; c}} then a &lt; c.</p>" html))
      (is (= 1 (count (re-seq #"\{\{c\d+::" html))))))
  (testing "white space at the passage's ends stays outside the deletion"
    (is (= "<p>The capital of Sierra Leone is {{c1::Freetown}}.</p>"
           (cloze cc/cloze-html freetown " Freetown"))))
  (testing "a line break inside the block becomes one space"
    (is (= "<p>The capital of {{c1::Sierra Leone}} is Freetown.</p>"
           (cloze cc/cloze-html "The capital of\n  Sierra Leone is Freetown." "Sierra Leone"))))
  (testing "a blank passage gives nil"
    (is (nil? (cc/cloze-html freetown 3 3)))
    (is (nil? (cc/cloze-html freetown 3 4)))))

(deftest cloze-lines-html-takes-the-lines-that-hold-the-selection
  (let [source "(defn f [x]\n  (+ x 1))\n\n(def y 2)"]
    (testing "the lines, not sentences, with each line break kept"
      (is (= "<p>(defn f [{{c1::x]<br>  (+ x 1}}))</p>"
             (cloze cc/cloze-lines-html source "x]\n  (+ x 1"))))
    (testing "one line, escaped"
      (is (= "<p>(def y {{c1::2}})</p>" (cloze cc/cloze-lines-html source "2")))
      (is (= "<p>a {{c1::&lt;}} b</p>" (cloze cc/cloze-lines-html "x\na < b" "<"))))))

;; Ticket 05: the document editor keeps its formatting in the Cloze text.

(defn- doc-lines
  "A `line-at` for the document `text`, as the editor gives it: the line that
   holds an index, its start and its text without the newline."
  [text]
  (fn [i]
    (let [s (if (pos? i) (or (some-> (str/last-index-of text "\n" (dec i)) inc) 0) 0)
          e (or (str/index-of text "\n" s) (count text))]
      {:start s :text (subs text s e)})))

(defn- ranges
  "The three ranges `cc/editor-cloze-ranges` cuts from the document `text`
   around the selection [index, index + length), as the texts they cover."
  [text index length]
  (when-let [rs (cc/editor-cloze-ranges (subs text index (+ index length))
                  index (doc-lines text))]
    (mapv (fn [[a b]] (subs text a b)) rs)))

(deftest editor-cloze-ranges-cut-the-context-in-document-indices
  (let [doc (str "Title\n" freetown "\nNext line.")
        at (fn [p] (str/index-of doc p))]
    (testing "a word in a sentence"
      (is (= ["The capital of Sierra Leone is " "Freetown" "."]
            (ranges doc (at "Freetown") 8))))
    (testing "white space at the selection's ends stays outside the passage"
      (is (= ["The capital of Sierra Leone is " "Freetown" "."]
            (ranges doc (dec (at "Freetown")) 9)))
      (is (= ["The capital of " "Sierra" " Leone is Freetown."]
            (ranges doc (at "Sierra") 7))))
    (testing "the second sentence of the line"
      (is (= ["It lies on the " "coast" "."] (ranges doc (at "coast") 5))))
    (testing "a passage across two lines takes the first line's sentence start and the last's end"
      (is (= ["It lies on the " (str "coast.\nNext") " line."]
            (ranges doc (at "coast") (count "coast.\nNext")))))
    (testing "a selection that ends on a newline ends at its line"
      (is (= ["It lies on the " "coast." ""]
            (ranges doc (at "coast") (inc (count "coast."))))))
    (testing "an embed is one placeholder character, so indices stay the document's"
      (let [d (str "Area is " cc/embed-char " here. Done.")]
        (is (= ["Area is " (str cc/embed-char) " here."]
              (ranges d (str/index-of d (str cc/embed-char)) 1)))))
    (testing "a no-break space at the selection's ends stays outside the passage, on both peers"
      (let [d (str "The capital is\u00A0Freetown\u00A0now.")]
        (is (= ["The capital is\u00A0" "Freetown" "\u00A0now."]
              (ranges d (dec (str/index-of d "Freetown")) 10)))))
    (testing "a blank selection gives nil"
      (is (nil? (ranges doc (at " It") 1))))))

(deftest embed-text-counts-an-embed-as-one-character
  (is (= (str "a " cc/embed-char " b")
        (cc/embed-text ["a " {"formula" "x^2"} " b"]))))

(deftest join-cloze-html-makes-one-paragraph-with-one-c1
  (testing "plain text"
    (is (= "<p>The capital is {{c1::Freetown}}.</p>"
          (cc/join-cloze-html "The capital is " "Freetown" "."))))
  (testing "parts that arrive wrapped in <p> are unwrapped"
    (is (= "<p>The capital is {{c1::Freetown}}.</p>"
          (cc/join-cloze-html "<p>The capital is </p>" "<p>Freetown</p>" "<p>.</p>"))))
  (testing "a passage inside a bold run keeps its bold inside the deletion"
    (is (= "<p><strong>The capital is </strong>{{c1::<strong>Freetown</strong>}}<strong>.</strong></p>"
          (cc/join-cloze-html "<p><strong>The capital is </strong></p>"
            "<p><strong>Freetown</strong></p>" "<p><strong>.</strong></p>"))))
  (testing "a context that holds a link keeps it"
    (is (= "<p>See <a href=\"https://x.test/a?b=1&amp;c=2\" target=\"_blank\">the map</a> of {{c1::Freetown}}.</p>"
          (cc/join-cloze-html
            "<p>See <a href=\"https://x.test/a?b=1&amp;c=2\" target=\"_blank\">the map</a> of </p>"
            "<p>Freetown</p>" "<p>.</p>"))))
  (testing "a formula keeps its class and value"
    (is (= "<p>Area {{c1::<span class=\"ql-formula\" data-value=\"\\pi r^2\">\\(\\pi r^2\\)</span>}}.</p>"
          (cc/join-cloze-html "<p>Area </p>"
            "<p><span class=\"ql-formula\" data-value=\"\\pi r^2\">\\(\\pi r^2\\)</span></p>"
            "<p>.</p>"))))
  (testing "a passage across lines becomes one paragraph with a line break"
    (let [html (cc/join-cloze-html "<p>It lies on the </p>"
                 "<p>coast.</p><h2>Next</h2>" "<p> line.</p>")]
      (is (= "<p>It lies on the {{c1::coast.<br>Next}} line.</p>" html))
      (is (= 1 (count (re-seq #"<p>" html))))
      (is (= 1 (count (re-seq #"\{\{c1::" html))))))
  (testing "list items lose their list wrapper"
    (is (= "<p>{{c1::one<br>two}}</p>"
          (cc/join-cloze-html ""
            "<ol><li data-list=\"bullet\">one</li><li data-list=\"bullet\">two</li></ol>" ""))))
  (testing "an empty line between two lines is one empty line"
    (is (= "<p>{{c1::a<br><br>b}}</p>"
          (cc/join-cloze-html "" "<p>a</p><p><br></p><p>b</p>" ""))))
  (testing "a code block's lines lose their divs"
    (is (= "<p>{{c1::x = 1<br>y = 2}}</p>"
          (cc/join-cloze-html ""
            (str "<div class=\"ql-code-block-container\" spellcheck=\"false\">"
                 "<div class=\"ql-code-block\" data-language=\"plain\">x = 1</div>"
                 "<div class=\"ql-code-block\" data-language=\"plain\">y = 2</div></div>")
            ""))))
  (testing "a <pre> is not taken for a <p>"
    (is (= "<p>{{c1::<pre>x</pre>}}</p>" (cc/join-cloze-html "" "<pre>x</pre>" "")))))

(defn- pdf-cloze
  "The Cloze text Add cloze card… makes from a PDF page whose text layer
   holds `parts` (strings, and :br where PDF.js ends a line), with
   `passage`, which occurs once in the layer's text, as the passage."
  [parts passage]
  (cloze cc/cloze-html (cc/text-layer-text parts) passage))

(deftest a-pdf-text-layer-gives-whole-sentences
  (testing "a sentence that PDF.js splits over several spans of one line"
    (is (= "<p>The capital of Sierra Leone is {{c1::Freetown}}.</p>"
           (pdf-cloze ["The capital of " "Sierra Leone" " is Freetown. It " :br "lies on the coast."]
                      "Freetown"))))
  (testing "a sentence across two lines of the page: the line end is one space"
    (is (= "<p>The capital of Sierra Leone is {{c1::Freetown}}.</p>"
           (pdf-cloze ["Last line of the previous. The capital of" :br "Sierra Leone is" :br
                       "Freetown. It lies on the coast."]
                      "Freetown")))
    (is (= "<p>The capital of {{c1::Sierra Leone}} is Freetown.</p>"
           (pdf-cloze ["The capital of " :br "Sierra Leone is Freetown."] "Sierra Leone"))))
  (testing "a passage across a line end"
    (is (= "<p>The capital of {{c1::Sierra Leone}} is Freetown.</p>"
           (pdf-cloze ["The capital of Sierra" :br "Leone is Freetown."] "Sierra\nLeone"))))
  (testing "the text layer's text is the spans in order, a newline at each :br"
    (is (= "a b\nc" (cc/text-layer-text ["a " "b" :br "c"])))
    (is (= "" (cc/text-layer-text [])))))
