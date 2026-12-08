(ns freememo.card-row-label-test
  "The one-line label of a card row in the Hierarchy Panel
   (plans/supermemo-like-view-of-cards.md D21). Pure, so no database."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.card-row-label :as label]))

(defn- card [kind src & {:as more}]
  (merge {:flashcards/id 1 :flashcards/kind kind :label_src src} more))

(deftest basic-label-is-the-plain-text-of-the-question
  (testing "tags go, entities read as text, whitespace folds to one line"
    (is (= "What is a cell & why?"
           (label/label (card "basic" "<p>What is a <b>cell</b>\n &amp; why?</p>")))))
  (testing "a block break reads as a space, not as a glued word"
    (is (= "One Two" (label/label (card "basic" "<p>One</p><p>Two</p>")))))
  (testing "a long front is cut to one line with an ellipsis"
    (let [out (label/label (card "basic" (apply str (repeat 300 "a"))))]
      (is (= label/max-chars (dec (count out))))
      (is (str/ends-with? out "…"))))
  (testing "an empty front still gives a label"
    (is (= "(empty)" (label/label (card "basic" "<p><br></p>"))))
    (is (= "(empty)" (label/label (card "basic" nil))))))

(deftest cloze-label-reveals-every-deletion
  (is (= "The capital of France is Paris."
         (label/label (card "cloze" "<p>The capital of {{c1::France}} is {{c2::Paris::city}}.</p>"))))
  (testing "a nested deletion is revealed too"
    (is (= "a b c" (label/label (card "cloze" "{{c2::a {{c1::b}} c}}"))))))

(deftest overlapping-label-is-its-question
  (is (= "Planets in order" (label/label (card "overlapping" "<p>Planets in order</p>")))))

(deftest occlusion-label-is-its-header-or-the-mask-count
  (testing "the Header when it has text"
    (is (= "Heart chambers"
           (label/label (card "occlusion" "<p>Heart chambers</p>" :occlusion_mask_count 4)))))
  (testing "Image occlusion with its mask count when the Header is blank"
    (is (= "Image occlusion (4 masks)"
           (label/label (card "occlusion" "<p> </p>" :occlusion_mask_count 4))))
    (is (= "Image occlusion (1 mask)"
           (label/label (card "occlusion" nil :occlusion_mask_count 1))))))

(deftest score-label-is-its-direction
  (is (= "Audio to sheet"
         (label/label (card "score" nil :flashcards/score_direction "audio-front"))))
  (is (= "Sheet to audio"
         (label/label (card "score" nil :flashcards/score_direction "sheet-front"))))
  (testing "a group of both directions names both"
    (is (= "Audio to sheet and sheet to audio"
           (label/label {:flashcards/kind "score"
                         :members [{:flashcards/score_direction "audio-front"}
                                   {:flashcards/score_direction "sheet-front"}]})))))

(deftest a-whole-card-row-gets-the-same-label
  ;; The Card Page's tab title reads the whole card, not the panel's
  ;; :label_src (plans/supermemo-like-view-of-cards.md D3).
  (is (= "What is <b>?" (label/card-label {:flashcards/kind "basic"
                                           :flashcards/question "<p>What is &lt;b&gt;?</p>"})))
  (is (= "A x B" (label/card-label {:flashcards/kind "cloze"
                                     :flashcards/cloze "<p>A {{c1::x}} B</p>"}))
      "the cloze text with its deletions revealed, as in the panel")
  (is (= "Header" (label/card-label {:flashcards/kind "occlusion"
                                      :flashcards/io_fields {:header "<p>Header</p>"}
                                      :occlusion_mask_count 2})))
  (is (= "Image occlusion (2 masks)" (label/card-label {:flashcards/kind "occlusion"
                                                         :occlusion_mask_count 2})))
  (is (= "Q" (label/card-label {:flashcards/kind "overlapping"
                                 :flashcards/overlapping {:question "<p>Q</p>" :items ["a"]}})))
  (is (= "a" (label/card-label {:flashcards/kind "overlapping"
                                 :flashcards/overlapping {:question "" :items ["<p>a</p>"]}})))
  (is (= "Audio to sheet" (label/card-label {:flashcards/kind "score"
                                              :flashcards/score_direction "audio-front"}))))
