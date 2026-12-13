(ns freememo.schedule-range-test
  "Forecast a range with fixed database inputs and no live Anki connection."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.db :as db]
            [freememo.fsrs :as fsrs]
            [freememo.schedule :as schedule]))

(def config {:anki_deck_configs/config {:fsrsParams6 fsrs/default-parameters}})
(def pages [{:page-id 11 :page-number 1 :done? true}
            {:page-id 12 :page-number 2 :done? true}
            {:page-id 13 :page-number 3 :done? false}])
(def row {:study_schedules/root_topic_id 10
          :study_schedules/last_page 3
          :study_schedules/excluded_pages [2]
          :study_schedules/daily_capacity 1
          :study_schedules/start_covered 2
          :study_schedules/target_date (str (.plusDays (java.time.LocalDate/now) 5))})

(defn- read-range [deck backlog read!]
  (with-redefs [db/get-study-schedule (constantly row)
                db/get-schedule-pages (constantly pages)
                db/get-anki-deck-config (constantly deck)
                db/anki-state-cached-at (constantly nil)
                db/get-schedule-cards
                (constantly (cond-> [{:page-id 12 :anki-note-id 102}
                                     {:page-id 14 :anki-note-id 104}]
                              (contains? backlog 1) (conj {:page-id 11 :anki-note-id 101})))
                db/get-anki-card-states
                (fn [_ notes _]
                  (into {} (for [[id note] backlog :when ((set notes) note)]
                             [id {:anki_card_states/anki_card_id id
                                  :anki_card_states/anki_note_id note}])))]
    (read!)))

(deftest sibling-backlog-cannot-change-a-range
  (let [forecast #(schedule/forecast 0 1 2)
        before (read-range config {1 101 2 102} forecast)
        after (read-range config {1 101 2 102 3 104 4 104} forecast)]
    (is (= :ok (:status before)))
    (is (= {:covered 2 :known 1} (select-keys (:progress before) [:covered :known])))
    (is (pos? (get-in before [:daily-load 0])))
    (is (= 1 (get-in before [:today :pages-today])))
    (is (some? (:feasibility before)))
    (is (= before after))))

(deftest unsaved-range-credits-the-same-pages-as-a-saved-plan
  (doseq [[deck backlog status known] [[config {1 101 2 102 3 104} :ok 1]
                                      [config {2 102 3 104} :no-cards 2]
                                      [nil {1 101 3 104} :no-config 2]]]
    (testing (name status)
      (read-range deck backlog
        (fn []
          (let [saved (schedule/forecast 0 1 2)
                progress (schedule/range-progress 1 {:root-topic-id 10 :last-page 3
                                                     :excluded-pages [2] :daily-capacity 1})]
            (is (= status (:status saved)))
            (is (= {:total 3 :covered 2 :known known}
                  (select-keys progress [:total :covered :known])))
            (is (= progress (:progress saved)))
            (is (= 1 (:cumulative (last (:plan saved)))))
            (when (not= :ok status)
              (is (nil? (:daily-load saved))))))))))

(deftest proposed-reviews-use-only-current-state-for-the-selected-pages
  (let [today (java.time.LocalDate/now)
        plan {:id 0 :start 1 :end 1 :daily-capacity 1 :deadline (str today)}
        estimate (fn [deck stamp changes]
                   (with-redefs [db/get-schedule-pages (constantly pages)
                                 db/get-anki-deck-config (constantly deck)
                                 db/get-schedule-cards (constantly [{:page-id 11 :anki-note-id 101}
                                                                    {:page-id 12 :anki-note-id 102}])
                                 db/get-anki-card-states
                                 (fn [_ notes _]
                                   (into {} (for [[id note] {1 101 2 101 3 102}
                                                  :when ((set notes) note)]
                                              [id #:anki_card_states{:anki_card_id id :anki_note_id note
                                                                     :updated_at stamp}])))]
                     (get (schedule/chapter-reviews 1 10 [(merge plan changes)]) 0)))
        now (java.util.Date.)]
    (is (= {0 1.0} (:daily-load (estimate config now {}))))
    (is (= {0 2.0} (:daily-load (estimate config now {:daily-capacity 2}))))
    (is (= {0 3.0} (:daily-load (estimate config now {:daily-capacity 3 :end 2}))))
    (is (pos? (get-in (estimate config now {:deadline (str (.plusDays today 1))}) [:daily-load 1])))
    (is (= :unavailable (:status (estimate config now {:end 4}))))
    (is (= :no-config (:status (estimate nil now {}))))
    (is (= :no-cards (:status (estimate config now {:start 3 :end 3}))))
    (is (= :stale (:status (estimate config (java.util.Date. 0) {}))))))
