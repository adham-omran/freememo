(ns freememo.card-modal-draft-test
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.card-modals :as modal]))

(deftest copy-identity-includes-card-type
  (let [fields {:question "{{c1::Question}}" :cloze "{{c1::Question}}"
                :answer "Answer"}]
    (is (not= (modal/composed-card "basic" fields)
              (modal/composed-card "cloze" fields)))))

(deftest freeze-retains-selected-fields
  (doseq [kind ["basic" "cloze" "overlapping"]
          side [:none :front :back :both]]
    (testing (str kind " " side)
      (let [primary (atom "Front") answer (atom "Back")
            question (atom "Front") items (atom "Back")
            before (atom "3") reveal (atom false)]
        (modal/clear-add-card-draft!
          side kind primary answer question items before reveal)
        (let [[front back] (if (= kind "overlapping")
                             [@question @items] [@primary @answer])]
          (is (= (if (#{:front :both} side) "Front" "") front))
          (is (= (if (#{:back :both} side) "Back" "") back)))
        (when (= side :both)
          (is (= "3" @before))
          (is (false? @reveal)))))))

(deftest type-conversion-retains-draft-content
  (let [kind (atom "basic") primary (atom "Question") answer (atom "Answer")
        question (atom "") items (atom "")]
    (doseq [next-kind ["overlapping" "cloze" "basic" "overlapping" "basic"]]
      (modal/switch-add-card-kind!
        kind primary answer question items next-kind)
      (is (= next-kind @kind))
      (if (= next-kind "overlapping")
        (is (= ["Question" "Answer"] [@question @items]))
        (is (= ["Question" "Answer"] [@primary @answer]))))))

(deftest seat-passage-places-the-passage-by-kind
  (let [passage "<p>Freetown is the capital.</p>"]
    (testing "Basic: the passage is the answer, and the question stays empty"
      (is (= {:answer passage} (modal/seat-passage "basic" {:passage passage}))))
    (testing "Cloze: the passage is the Cloze text, with no deletion made"
      (is (= {:primary passage} (modal/seat-passage "cloze" {:passage passage}))))
    (testing "Overlapping: the passage becomes the items, with no question and default settings"
      (is (= {:ol {:items ["Freetown is the capital."]}}
             (modal/seat-passage "overlapping" {:passage passage}))))))

(deftest seat-passage-passes-other-prefills-through
  (testing "no passage"
    (doseq [kind ["basic" "cloze" "overlapping"]]
      (is (= {} (modal/seat-passage kind {})))
      (is (nil? (modal/seat-passage kind nil)))))
  (testing "a Create copy… prefill is unchanged"
    (let [basic (modal/copy-prefill "basic" {:question "Q" :answer "A"})
          ol {:ol {:question "Q" :items ["a" "b"] :before 2 :reveal? false}}]
      (is (= basic (modal/seat-passage "basic" basic)))
      (is (= ol (modal/seat-passage "overlapping" ol))))))

(deftest seat-passage-splits-overlapping-items-by-block-line
  (testing "one item for each paragraph, blank lines dropped"
    (is (= ["One <strong>bold</strong>" "Two"
            "<span class=\"ql-ui\" contenteditable=\"false\"></span>Three"]
           (-> (modal/seat-passage "overlapping"
                 {:passage (str "<p>One <strong>bold</strong></p><p><br></p>"
                                "<p class=\"ql-align-center\">  Two </p>"
                                "<ol><li data-list=\"bullet\"><span class=\"ql-ui\" contenteditable=\"false\"></span>Three</li></ol>")})
               :ol :items)))
    (is (= ["a" "b"] (modal/passage-items "<p>a</p>\n<p> </p>\n<p>b</p>"))))
  (testing "<br> lines are items of their own"
    (is (= ["a" "b" "c"] (modal/passage-items "<p>a<br>b<br/></p><p>c</p>")))
    (is (= ["x" "y"] (modal/passage-items "x<br>y"))))
  (testing "an image-only line is kept"
    (is (= ["<img src=\"p.png\">"] (modal/passage-items "<p><img src=\"p.png\"></p>"))))
  (testing "a passage with no block line is one item"
    (is (= ["<pre><code>a &lt; b</code></pre>"]
           (modal/passage-items "<pre><code>a &lt; b</code></pre>"))))
  (testing "an empty passage gives no items"
    (is (= [] (modal/passage-items "")))
    (is (= [] (modal/passage-items "<p><br></p>")))
    (is (= {:ol {:items []}} (modal/seat-passage "overlapping" {:passage ""}))))
  (testing "an empty passage on the text kinds"
    (is (= {:answer ""} (modal/seat-passage "basic" {:passage ""})))))
