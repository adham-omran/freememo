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
  (is (= {:id 5 :member-ids [5] :topic-id 12 :under-topic-id 12 :root-id 3
          :kind "basic" :kind-label "Basic"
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
  (testing "a Score card has no text field (card_page_occlusion_test covers Occlusion)"
    (is (nil? (fields/field-specs "score")))))

(deftest an-overlapping-card-shows-its-question-items-and-settings
  (is (= [[:ol-question "Question"]] (mapv (juxt :field :label) (fields/field-specs "overlapping")))
      "the question is a text field; the list and settings are OverlappingList")
  (is (= {:ol-question "<p>Steps</p>" :ol-items ["one" "two"] :ol-before 2 :ol-reveal false}
         (select-keys (fields/card-view
                        (assoc basic-row :flashcards/kind "overlapping"
                               :flashcards/overlapping {:question "<p>Steps</p>" :items ["one" "two"]
                                                        :settings {:before 2 :after 0 :reveal-all? false}}))
                      [:ol-question :ol-items :ol-before :ol-reveal]))))

(deftest a-route-id-that-is-not-an-integer-reads-no-card
  (is (nil? (fields/card-view* 0 1 nil)))
  (is (nil? (fields/card-view* 0 1 'abc))))

(deftest the-card-view-names-the-topic-its-row-sits-under
  ;; plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md D2: the
  ;; Viewer mounts this topic under the card. get-card-for-user gives the
  ;; topic's kind and parent and the root's kind.
  (let [row (assoc basic-row :flashcards/topic_id 2 :flashcards/root_topic_id 1)]
    (testing "a card on a hidden page topic sits under its Source Document"
      (is (= 1 (:under-topic-id (fields/card-view
                                  (assoc row :topic_kind "page" :topic_parent_id 1
                                         :root_kind "pdf"))))))
    (testing "a card on an extract sits under the extract"
      (is (= 2 (:under-topic-id (fields/card-view
                                  (assoc row :topic_kind "basic" :topic_parent_id 1
                                         :root_kind "pdf"))))))))
