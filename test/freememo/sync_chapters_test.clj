(ns freememo.sync-chapters-test
  (:require [clojure.test :refer [deftest is]]
            [cheshire.core :as json]
            [next.jdbc :as jdbc]
            [freememo.db :as db]
            [freememo.learn-queue :as queue]
            [freememo.account-import :as account]
            [freememo.account-transfer-format :as fmt]
            [freememo.sync-apply :as sync]
            [freememo.sync-client :as client]
            [freememo.sync-schema :as schema]))

(deftest chapter-lifetime-follows-the-owned-schedule
  (is (= :study_schedules (sync/synced-table "study_schedules")))
  (is (< (.indexOf fmt/synced-tables :topics) (.indexOf fmt/synced-tables :study_schedules)))
  (is (= ["user_id"] (schema/owner-paths :study_schedules)))
  (is (= {:root_topic_id :topics} (account/fk-columns :study_schedules)))
  (doseq [table [:chapter_confirmations :undo_log :learn_session_queues]]
    (is (nil? (sync/synced-table (name table)))))
  (is (= #{:queue-mutations :schedule-mutations} (sync/channels-for #{:study_schedules}))))

(def chapter
  {"id" 1099511627888 "root_topic_id" 1099511627888 "user_id" 7
   "chapter_name" "Tides" "first_page" 7 "last_page" 24
   "chapter_priority" 13 "chapter_interval_days" 1 "chapter_a_factor" 2
   "chapter_next_review_at" "2026-06-01" "chapter_last_review_at" nil
   "chapter_history" nil "archived_at" nil})

(deftest archive-and-restore-do-not-rewind-a-review-on-the-other-peer
  (let [reviewed (assoc chapter "chapter_interval_days" 4
                   "chapter_next_review_at" "2026-06-05" "chapter_last_review_at" "2026-06-01"
                   "chapter_history" "[{\"event_type\":\"advance\",\"event_at\":\"2026-06-01T10:00:00\"}]")
        archived (assoc chapter "archived_at" "2026-06-02")
        paused (assoc reviewed "archived_at" "2026-06-02")]
    (is (= paused (sync/merge-schedule reviewed archived true)))
    (is (= paused (sync/merge-schedule archived reviewed false)))
    (is (= reviewed (sync/merge-schedule paused chapter true)))
    (is (= reviewed (sync/merge-schedule reviewed reviewed true)))))

(deftest concurrent-actions-survive-replay-with-the-latest-due-date
  (let [event (fn [kind day] {"event_type" kind "event_at" (str "2026-06-0" day "T12:00:00")})
        common (event "advance" 1)
        next-event (event "advance" 3)
        defer (event "postpone" 4)
        a (assoc chapter "chapter_history" (json/generate-string [common next-event])
            "chapter_interval_days" 5 "chapter_next_review_at" "2026-06-08")
        b (assoc chapter "chapter_history" (json/generate-string [common defer])
            "chapter_next_review_at" "2026-06-11")
        merged (sync/merge-schedule a b false)]
    (is (= "2026-06-11" (get merged "chapter_next_review_at")))
    (is (= 1 (get merged "chapter_interval_days")))
    (is (= [common next-event defer] (json/parse-string (get merged "chapter_history"))))
    (is (= merged (sync/merge-schedule b a true)))
    (is (= merged (sync/merge-schedule merged b true)))))

(deftest desktop-queue-lookup-preserves-both-id-spaces
  (let [id (get chapter "id")
        items [[:chapter id] [:topic id]]
        ;; A JDBC fixture with the same BIGINT in both tables.
        read-window (fn [_ [sql user ids] & _]
                      (when (and (= 7 user) (= [id] (vec ids)))
                        (if (.contains sql "study_schedules")
                          [{:id id :root_topic_id id :chapter_name "Tides" :first_page 7 :last_page 24}]
                          [{:topics/id id :topics/kind "pdf"}])))]
    (with-redefs [jdbc/execute! read-window]
      (is (= items (mapv queue/item-key (:rows (db/get-queue-display-rows 7 items)))))
      (is (= ["Tides"] (mapv :chapter (:rows (db/get-queue-display-rows 7 [[:chapter id]])))))
      (is (empty? (:rows (db/get-queue-display-rows 8 items)))))))

(deftest only-owned-complete-chapters-carry-history
  (let [legacy (select-keys chapter ["id" "user_id" "root_topic_id" "first_page" "last_page"])]
    (is (nil? (sync/schedule-refusal 7 nil chapter)))
    (is (nil? (sync/schedule-refusal 7 nil legacy)))
    (is (= legacy (sync/merge-schedule legacy legacy true)))
    (is (= "not-yours" (sync/schedule-refusal 8 nil chapter)))
    (is (= "not-yours" (sync/schedule-refusal 7 (assoc chapter "user_id" 8) chapter)))
    (doseq [bad [(assoc chapter "chapter_history" "broken")
                 (assoc chapter "chapter_history" "[{\"event_type\":\"advance\",\"topic_id\":7}]")
                 (assoc chapter "chapter_name" nil)
                 (dissoc chapter "chapter_interval_days")]]
      (is (some? (sync/schedule-refusal 7 chapter bad))))))

(deftest upload-settlement-refreshes-the-queue-after-a-correction-or-deletion
  (let [wire {"t" "study_schedules" "k" {"id" 1099511627888} "r" chapter}
        deleted (assoc wire "reason" "deleted-elsewhere")
        channels #{:schedule-mutations :queue-mutations}]
    (is (= channels (client/settlement-channels [wire] [])))
    (is (= channels (client/settlement-channels [] [deleted])))
    (is (empty? (client/settlement-channels [] [(assoc wire "reason" "invalid:chapter-state")])))))
