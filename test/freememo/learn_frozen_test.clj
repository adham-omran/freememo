(ns freememo.learn-frozen-test
  (:require [clojure.test :refer [deftest is]]
            [freememo.learn-queue :as queue]
            [freememo.learn-resume :as resume]))

(deftest equal-topic-and-schedule-ids-survive-storage
  (let [items [[:topic 7] [:chapter 7] [:chapter 42]]]
    (is (= items (queue/thaw (queue/freeze items))))
    (is (= [[:topic 7] [:topic 42]] (queue/thaw (long-array [7 42]))))))

(deftest resume-keeps-original-slots-even-when-the-live-queue-changes
  (let [items [[:topic 1] [:topic 7] [:chapter 7] [:topic 9] [:chapter 8]]
        available [{:item [:chapter 8] :topics/id 50}
                   {:topics/id 9}
                   {:topics/id 12}
                   {:topics/id 1}
                   {:item [:chapter 7] :topics/id 50}]
        resumed (queue/resolve-items (queue/thaw (queue/freeze items)) 1 available)]
    (is (= [{:index 2 :item [:chapter 7] :topics/id 50}
            {:index 3 :item [:topic 9] :topics/id 9}
            {:index 4 :item [:chapter 8] :topics/id 50}]
          resumed))))

(deftest checkpoint-belongs-to-the-review-item-even-on-the-same-pdf
  (let [legacy {:user-id 1 :session-id "s" :index 0 :total 3 :topic-id 7 :page 6}]
    (try
      (is (= 6 (resume/initial-page legacy [:topic 7])))
      (is (nil? (resume/initial-page legacy [:chapter 7])))
      (resume/checkpoint! 1 legacy "s" 1 3 [:chapter 7] 7)
      (is (nil? (:page @resume/!active)))
      (resume/remember-page! [:chapter 7] 25)
      (let [saved (resume/read-checkpoint 1 "s" (pr-str @resume/!active))]
        (resume/checkpoint! 1 saved "s" 1 3 [:chapter 7] 7)
        (is (= 25 (resume/initial-page @resume/!active [:chapter 7])))
        (resume/checkpoint! 1 saved "s" 2 3 [:chapter 8] 7)
        (resume/remember-page! [:chapter 7] 26)
        (is (nil? (:page @resume/!active))))
      (finally (resume/unmount!)))))

(deftest browser-resume-only-accepts-the-matching-account-and-session
  (let [legacy {:user-id 1 :session-id "s" :index 2 :total 5 :topic-id 7 :page 6}
        chapter (assoc legacy :item [:chapter 42])]
    (doseq [saved [legacy chapter]]
      (is (= saved (resume/read-checkpoint 1 "s" (pr-str saved))))
      (is (nil? (resume/read-checkpoint 2 "s" (pr-str saved))))
      (is (nil? (resume/read-checkpoint 1 "other" (pr-str saved)))))
    (is (nil? (resume/read-checkpoint 1 "s" (pr-str (assoc legacy :item [:unknown 7])))))))

(deftest due-items-share-the-daily-order-and-freeze-independently
  (let [rows [{:item [:chapter 7] :priority 50 :daily "a"}
              {:item [:topic 8] :priority 50 :daily "b"}
              {:item [:topic 7] :priority 50 :daily "a"}
              {:item [:chapter 9] :priority 10 :daily "c"}
              {:item [:topic 10] :priority 50 :sm_rank 4 :daily "z"}]
        ordered (queue/order-due rows)
        items (mapv queue/item-key ordered)]
    (is (= [[:chapter 9] [:topic 10] [:topic 7] [:chapter 7] [:topic 8]] items))
    (is (= [[3 [:chapter 7]] [4 [:topic 8]]]
          (mapv (juxt :index :item)
            (queue/resolve-items (queue/thaw (queue/freeze items)) 2
              [(second rows) (first rows) {:item [:chapter 99]}]))))))

(deftest next-needs-the-same-live-chapter-and-confirmed-bounds
  (let [shown {:item [:chapter 7] :topics/id 7 :bounds [7 24]}
        current (assoc shown :interval-days 1.0 :a-factor 2.0)]
    (doseq [missing [nil (assoc current :item [:topic 7])
                     (assoc current :topics/id 8)]]
      (is (= {:skipped? true} (queue/chapter-next shown missing 36500))))
    (let [changed (assoc current :bounds [7 25])]
      (is (= {:changed changed} (queue/chapter-next shown changed 36500)))
      (is (= {:interval-days 2.0} (queue/chapter-next changed changed 36500))))
    (is (= {:interval-days 36500}
          (queue/chapter-next shown (assoc current :interval-days 20000) 36500)))))

(deftest postpone-moves-only-the-confirmed-chapters-due-date
  (let [shown {:item [:chapter 7] :topics/id 7 :bounds [7 24]}
        current (assoc shown :interval-days 14.0 :a-factor 2.5)
        changed (assoc current :bounds [7 25])]
    (is (= {:postpone-days 5} (queue/chapter-postpone shown current 5)))
    (doseq [missing [nil (assoc current :item [:topic 7])
                     (assoc current :item [:chapter 8]) (assoc current :topics/id 8)]]
      (is (= {:skipped? true} (queue/chapter-postpone shown missing 5))))
    (is (= {:changed changed} (queue/chapter-postpone shown changed 5)))
    (doseq [days [nil 0 -1 1.5 366]]
      (is (:error (queue/chapter-postpone shown current days))))))
