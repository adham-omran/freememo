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
