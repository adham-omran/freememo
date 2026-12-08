(ns freememo.card-page-occlusion-test
  "What the Card Page of an Occlusion group sends, and what the Card Pages of
   an Occlusion group and a Score card show
   (plans/supermemo-like-view-of-cards.md D11, D20;
   plans/supermemo-like-view-of-cards/issues/07-occlusion-and-score-card-pages.md).

   Database-free: the group writer is redefined to record what it was asked
   to write."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [freememo.card-page-fields :as fields]
            [freememo.card-page-groups :as groups]
            [freememo.card-page-save :as save]
            [freememo.card-row-label :as card-label]
            [freememo.card-visit :as card-visit]
            [freememo.db :as db]
            [freememo.occlusion :as occlusion]
            [freememo.save-order :as save-order]))

(use-fixtures :each
  (fn [f]
    (save-order/reset-entries!)
    (card-visit/reset-visits!)
    (f)))

(def ^:private io
  {:header "<p>H</p>" :footer "<p>F</p>" :remarks "" :sources "<p>S</p>"
   :extra1 "<p>E1</p>" :extra2 ""})

(def ^:private geometry
  {:width 400 :height 300 :rects [{:x 1 :y 2 :w 30 :h 40 :ordinal 1}
                                  {:x 50 :y 60 :w 30 :h 40 :ordinal 2}]})

(def ^:private occ-row
  {:flashcards/id 21 :flashcards/topic_id 12 :flashcards/root_topic_id 3
   :flashcards/kind "occlusion" :flashcards/occlusion_group_id 5
   :flashcards/io_fields (dissoc io :extra2)
   :occlusion_image_media_id 77 :occlusion_mode "hide-one" :occlusion_mask_count 2
   :flashcards/anki_note_id nil})

(def ^:private occ-group
  {:occlusion_groups/id 5 :occlusion_groups/image_media_id 77
   :occlusion_groups/mode "hide-one" :occlusion_groups/geometry geometry})

(deftest an-occlusion-group-edits-its-six-text-fields
  (is (= occlusion/io-field-keys save/occlusion-fields (save/fields-of "occlusion"))
      "the same six keys, in the order of the Anki model and the modal")
  (is (= io (save/card-stored-fields occ-row))
      "a missing field reads as \"\"")
  (is (= [[:header "Header"] [:footer "Footer"] [:remarks "Remarks"] [:sources "Sources"]
          [:extra1 "Extra 1"] [:extra2 "Extra 2"]]
         (mapv (juxt :field :label) (fields/field-specs "occlusion")))
      "the modal's labels, in its order")
  (doseq [k occlusion/io-field-keys]
    (is (= {} (:errors (save/save-decision "occlusion" io {k "<p><br></p>"})))
        (str "an emptied " k " is sent"))))

(deftest an-edited-field-is-sent-with-the-other-five-unchanged
  (let [view (fields/card-view occ-row occ-group)
        typed (save/note-edit (save/open-card nil view)
                {:card-id 21 :kind "occlusion" :field :remarks :html "<p>new</p>"
                 :client-id "c" :edit-seq 1 :edit-id "e1"})
        sent (get-in typed [:edit :fields])]
    (is (= (assoc io :remarks "<p>new</p>") sent))
    (is (= {:io-fields (assoc io :remarks "<p>new</p>")}
           (save/write-fields "occlusion" sent))
        "what the save writes holds the six fields and no geometry")
    (testing "on the server, the group writer gets the six fields and no geometry"
      (let [seen (atom nil)]
        (with-redefs [db/get-card-for-user (fn [_ _] occ-row)
                      db/occlusion-group-owner (fn [_] 1)
                      db/reconcile-occlusion-group! (fn [attrs]
                                                      (reset! seen attrs)
                                                      {:group-id 5 :added-ids [] :removed []})]
          (let [result (save/save-card-page-edit!* 1 (:edit typed))]
            (is (:success result))
            (is (:bump? result)))
          (is (= 5 (:group-id @seen)))
          (is (= (assoc io :remarks "<p>new</p>") (:io-fields @seen)))
          (is (not (contains? @seen :geometry)) "geometry is never part of a text save")
          (is (not (contains? @seen :mode)))
          (is (true? (:keep-geometry? @seen)) "the writer keeps the stored masks")
          (is (true? (:write-version? @seen)) "the first save of a visit writes the version"))))))

(deftest later-saves-of-one-visit-write-no-group-version
  (let [seen (atom [])
        edit {:card-id 21 :kind "occlusion" :client-id "c" :edit-id "e" :fields io}]
    (with-redefs [db/get-card-for-user (fn [_ _] occ-row)
                  db/occlusion-group-owner (fn [_] 1)
                  db/reconcile-occlusion-group! (fn [attrs]
                                                  (swap! seen conj (:write-version? attrs))
                                                  {:group-id 5 :added-ids [] :removed []})]
      (save/save-card-page-edit!* 1 (assoc edit :edit-seq 1))
      (save/save-card-page-edit!* 1 (assoc edit :edit-seq 2 :end-visit? true))
      (save/save-card-page-edit!* 1 (assoc edit :edit-seq 3))
      (is (= [true false true] @seen)))))

(deftest another-accounts-group-is-refused
  (let [wrote? (atom false)]
    (with-redefs [db/occlusion-group-owner (fn [_] 2)
                  db/reconcile-occlusion-group! (fn [_] (reset! wrote? true) {})]
      (is (false? (:success (occlusion/update-group-fields! 1 {:group-id 5 :io-fields io}))))
      (is (false? @wrote?)))))

(deftest the-occlusion-view-carries-the-image-and-its-masks
  (let [view (fields/card-view occ-row occ-group)]
    (is (= {:group-id 5 :image-media-id 77 :mode "hide-one" :geometry geometry}
           (:occlusion view)))
    (is (= io (select-keys view occlusion/io-field-keys)))))

(def ^:private score-row
  {:flashcards/id 31 :flashcards/topic_id 40 :flashcards/root_topic_id 40
   :flashcards/kind "score" :flashcards/score_group_id 6
   :flashcards/score_direction "audio-front" :score_start_ms 1000 :score_end_ms 5000
   :flashcards/anki_note_id nil})

(def ^:private score-geometry
  {:pages [{:page 2 :width 600 :height 800
            :rects [{:x 1 :y 1 :w 10 :h 10 :media-id 91}
                    {:x 20 :y 20 :w 10 :h 10 :media-id 92}]}]})

(def ^:private score-group
  {:score_groups/id 6 :score_groups/start_ms 1000 :score_groups/end_ms 5000
   :score_groups/clip_media_id 88 :score_groups/geometry score-geometry})

(deftest the-masks-line-names-the-mode-and-the-count
  (is (= "Hide One (2 masks)" (groups/mask-text {:mode "hide-one" :geometry geometry})))
  (is (= "Hide All (1 mask)" (groups/mask-text {:mode "hide-all" :geometry {:rects [{}]}}))))

(deftest a-score-card-shows-its-media-and-direction-and-saves-nothing
  (let [view (fields/card-view score-row score-group ["audio-front" "sheet-front"])]
    (is (= {:group-id 6 :clip-media-id 88 :start-ms 1000 :end-ms 5000
            :crop-media-ids [91 92] :directions ["audio-front" "sheet-front"]}
           (:score view)))
    (is (nil? (fields/field-specs "score")) "a score card has no text field")
    (is (= [] (save/fields-of "score")))
    (is (nil? (save/leave (save/open-card nil view) "c"))
        "leaving a score card sends no save and keeps no entry")
    (is (= "Audio to sheet and sheet to audio" (card-label/score-directions-text (:directions (:score view)))))
    (is (= "0:01 to 0:05" (groups/score-segment-text 1000 5000)))))
