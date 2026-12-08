(ns freememo.card-page-fields-test
  "What the Card Page reads about a card and which fields it shows
   (plans/supermemo-like-view-of-cards.md D11, D12). No database."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.card-page-fields :as fields]))

(def ^:private basic-row
  {:flashcards/id 5 :flashcards/topic_id 12 :flashcards/root_topic_id 3
   :flashcards/kind "basic" :flashcards/question "<p>Q</p>" :flashcards/answer nil
   :flashcards/cloze nil :flashcards/anki_note_id nil
   :flashcards/io_fields {:header "big"} :flashcards/local_current_digest "a"})

(deftest the-view-is-plain-data-of-the-card
  (is (nil? (fields/card-view nil)))
  (is (= {:id 5 :topic-id 12 :root-id 3 :kind "basic" :kind-label "Basic"
          :sync-state :unsynced :question "<p>Q</p>" :answer "" :cloze ""}
         (fields/card-view basic-row))
      "no other column crosses the wire, and an empty field reads as \"\"")
  (testing "the sync state is the one unsynced predicate"
    (is (= :synced (:sync-state (fields/card-view
                                  (assoc basic-row :flashcards/anki_note_id 9
                                         :flashcards/local_baseline_digest "a")))))
    (is (= :modified (:sync-state (fields/card-view
                                    (assoc basic-row :flashcards/anki_note_id 9
                                           :flashcards/local_baseline_digest "b")))))))

(deftest basic-and-cloze-show-two-fields-in-the-modals-order
  (is (= [[:question "Question"] [:answer "Answer"]]
         (mapv (juxt :field :label) (fields/field-specs "basic"))))
  (is (= [[:cloze "Cloze text"] [:answer "Back Extra"]]
         (mapv (juxt :field :label) (fields/field-specs "cloze"))))
  (is (= [true false] (mapv :cloze? (fields/field-specs "cloze")))
      "the cloze text gets the cloze buttons, as in the Edit Card modal")
  (testing "the other kinds show their fields in a later ticket"
    (doseq [k ["overlapping" "occlusion" "score"]]
      (is (nil? (fields/field-specs k)) k))))

(deftest a-route-id-that-is-not-an-integer-reads-no-card
  (is (nil? (fields/card-view* 0 1 nil)))
  (is (nil? (fields/card-view* 0 1 'abc))))
