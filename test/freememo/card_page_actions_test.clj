(ns freememo.card-page-actions-test
  "History, Copy and Delete on the Card Page and the card row
   (plans/supermemo-like-view-of-cards.md D9, D12, D24, D30;
   plans/supermemo-like-view-of-cards/issues/08-history-copy-and-delete-on-the-card-page-and-the-card-row.md).
   No database."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.card-copy :as card-copy]
            [freememo.card-modals :as card-modals]
            [freememo.card-page-fields :as fields]
            [freememo.card-page-save :as save]))

(def ^:private basic-row
  {:flashcards/id 5 :flashcards/topic_id 12 :flashcards/root_topic_id 3
   :flashcards/kind "basic" :flashcards/question "<p>Q</p>" :flashcards/answer "<p>A</p>"
   :flashcards/anki_note_id nil})

(def ^:private occ-row
  {:flashcards/id 21 :flashcards/topic_id 12 :flashcards/root_topic_id 3
   :flashcards/kind "occlusion" :flashcards/occlusion_group_id 5
   :flashcards/io_fields {} :flashcards/anki_note_id nil})

(def ^:private occ-group
  {:occlusion_groups/id 5 :occlusion_groups/image_media_id 77
   :occlusion_groups/mode "hide-all" :occlusion_groups/geometry {:rects []}})

(def ^:private score-row
  {:flashcards/id 31 :flashcards/topic_id 40 :flashcards/root_topic_id 40
   :flashcards/kind "score" :flashcards/score_group_id 6
   :flashcards/score_direction "audio-front" :flashcards/anki_note_id nil})

(def ^:private ol-row
  {:flashcards/id 8 :flashcards/topic_id 12 :flashcards/root_topic_id 3
   :flashcards/kind "overlapping" :flashcards/anki_note_id nil
   :flashcards/overlapping {:question "<p>Steps</p>" :items ["one" "two"]
                            :settings {:before 2 :after 0 :reveal-all? false}}})

;; --- the bar's subject: the card row's facts ---------------------------------

(deftest the-bar-names-the-whole-group-and-its-history
  (testing "a Basic card deletes itself and has its own history"
    (is (= {:member-ids [5] :topic-id 12 :history-scope [:card 5] :card-id 5 :copyable? true}
           (fields/bar-subject (fields/card-view basic-row)))))
  (testing "an Occlusion group deletes every card of the group, and opens the group's history"
    (let [subject (fields/bar-subject (fields/card-view occ-row occ-group nil [21 22 23]))]
      (is (= [21 22 23] (:member-ids subject)))
      (is (= [:occlusion-group 5] (:history-scope subject)))
      (is (false? (:copyable? subject)))))
  (testing "a Score group deletes both directions and has no history"
    (let [subject (fields/bar-subject (fields/card-view score-row nil ["audio-front"] [31 32]))]
      (is (= [31 32] (:member-ids subject)))
      (is (nil? (:history-scope subject))))))

;; --- Copy -------------------------------------------------------------------

(deftest copy-opens-the-copy-modal-on-the-cards-own-topic
  (let [request (card-copy/copy-request (card-copy/copy-view basic-row))]
    (is (= {:mode :copy :kind "basic" :topic-id 12 :root-topic-id 3
            :prefill {:primary "<p>Q</p>" :answer "<p>A</p>"}
            :source {:kind "basic" :primary "<p>Q</p>" :answer "<p>A</p>"}}
           request)
        "the shape Create copy… writes, so CopyCardModal reads it")))

(deftest an-overlapping-copy-carries-its-items-and-settings
  (let [request (card-copy/copy-request (card-copy/copy-view ol-row))
        ol {:question "<p>Steps</p>" :items ["one" "two"] :before 2 :reveal? false}]
    (is (= {:ol ol} (:prefill request)))
    (is (= (assoc ol :kind "overlapping") (:source request)))
    (is (= (card-modals/composed-card "overlapping"
             {:ol-question "<p>Steps</p>" :ol-items-html "" :ol-before "2" :ol-reveal false})
           (assoc (:source request) :items []))
        "the source is composed-card's shape, which the modal compares with")))

(deftest a-group-has-no-copy-here
  (is (nil? (card-copy/copy-request (card-copy/copy-view occ-row))))
  (is (nil? (card-copy/copy-request (card-copy/copy-view score-row))))
  (is (nil? (card-copy/copy-view nil))))

(deftest the-page-copies-the-text-its-fields-show
  (let [view (fields/card-view basic-row)
        entry (save/note-edit (save/open-card nil view)
                {:card-id 5 :kind "basic" :field :answer :html "<p>typed</p>"
                 :client-id "c" :edit-seq 1 :edit-id "e1"})]
    (is (= {:primary "<p>Q</p>" :answer "<p>typed</p>"}
           (:prefill (card-copy/copy-request (fields/shown-view view entry))))
        "a Pending Edit is copied, not the stored text"))
  (testing "with no entry, the stored text"
    (let [view (fields/card-view basic-row)]
      (is (= view (fields/shown-view view nil))))))

;; --- Delete -----------------------------------------------------------------

(deftest delete-writes-no-pending-edit
  (let [view (fields/card-view basic-row)
        typed (save/note-edit (save/open-card nil view)
                {:card-id 5 :kind "basic" :field :answer :html "<p>typed</p>"
                 :client-id "c" :edit-seq 1 :edit-id "e1"})
        cards (save/discard {5 typed 6 {:edit {:card-id 6}}} 5)]
    (is (= [{:card-id 6}] (save/pending-edits cards))
        "the deleted card's save is gone, another card's stays")
    (is (not (contains? cards 5))
        "so the page's unmount (leave!) finds nothing to write")))
