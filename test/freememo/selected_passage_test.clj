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

;; A shown card hides the topic body, and nothing of it is a Selected Passage
;; (plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md D3, ticket 03).

(defn- reader
  "A read of each surface that holds a selection in `held`, logging every
   surface tried to `!tried`."
  [!tried held]
  (fn [surface]
    (swap! !tried conj surface)
    (when (contains? held surface) {:surface surface :html "<p>x</p>" :text "x"})))

(deftest with-a-card-shown-no-surface-is-read
  (doseq [opts [nil {:pdf? true}]]
    (let [!tried (atom [])]
      (is (nil? (sp/passage true opts
                  (reader !tried #{:rendered :code-source :pdf :editor}))))
      (is (= [] @!tried) "not one surface of the hidden body is read"))))

(deftest with-no-card-shown-the-surfaces-are-tried-in-order
  (testing "with nothing selected every surface is tried, the PDF text layer only with :pdf?"
    (let [!tried (atom [])]
      (is (nil? (sp/passage false nil (reader !tried #{}))))
      (is (= [:rendered :code-source :editor] @!tried)))
    (let [!tried (atom [])]
      (is (nil? (sp/passage false {:pdf? true} (reader !tried #{}))))
      (is (= [:rendered :code-source :pdf :editor] @!tried))))
  (testing "the first surface that holds a selection gives the passage"
    (is (= :rendered (:surface (sp/passage false {:pdf? true}
                                 (reader (atom []) #{:rendered :editor})))))
    (is (= :code-source (:surface (sp/passage false nil
                                    (reader (atom []) #{:code-source :editor})))))
    (is (= :pdf (:surface (sp/passage false {:pdf? true}
                            (reader (atom []) #{:pdf :editor})))))
    (is (= :editor (:surface (sp/passage false nil
                               (reader (atom []) #{:pdf :editor})))))))
