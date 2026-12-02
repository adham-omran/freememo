(ns freememo.selected-passage-test
  "A PDF text-layer selection reaches Add new card as plain text
   (plans/cmd-shift-a-with-selection-should-place-it-in-the.md, D2)."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.selected-passage :as sp]))

(deftest pdf-passage-html-escapes-the-text-in-one-paragraph
  (testing "markup characters are text, not tags"
    (is (= "<p>a &lt; b &amp;&amp; c &gt; d</p>"
           (sp/pdf-passage-html "a < b && c > d"))))
  (testing "a line break of the page joins the sentence with a space"
    (is (= "<p>The capital of Sierra Leone is Freetown.</p>"
           (sp/pdf-passage-html "The capital of Sierra\nLeone is Freetown.")))
    (is (= "<p>one two</p>" (sp/pdf-passage-html "  one \r\n\n two \n")))))
