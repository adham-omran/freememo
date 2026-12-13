(ns freememo.chapter-pause-test
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.db :as db]
            [freememo.learn-queue :as queue]
            [freememo.schedule :as schedule]
            [freememo.staged-delete :as deletion]
            [freememo.user-state :as us]))

(deftest schedule-changes-notify-an-open-learn-overview
  (let [user -17001
        queue (us/get-atom user :queue-mutations)
        plans (us/get-atom user :schedule-mutations)]
    (with-redefs [db/archive-study-schedule! (constantly 1)
                  db/restore-study-schedule! (constantly 1)]
      (doseq [change! [schedule/archive-schedule! schedule/restore-schedule!]]
        (let [before [@queue @plans]]
          (is (:ok (change! user 7)))
          (is (= (mapv inc before) [@queue @plans])))))))

(deftest hiding-the-pdf-from-the-viewer-refreshes-learn-and-schedule
  (let [user -17002
        queue (us/get-atom user :queue-mutations)
        plans (us/get-atom user :schedule-mutations)
        before [@queue @plans]]
    (with-redefs [db/stage-topic-for-deletion! (constantly {:entry-id 1})]
      (deletion/stage-deletion! user 7 false)
      (is (= (mapv inc before) [@queue @plans])))))

(deftest chapter-availability-agrees-across-counts-resume-and-actions
  (let [shown {:item [:chapter 7] :topics/id 12 :bounds [1 2] :interval-days 4.0}
        frozen [[:chapter 7] [:topic 7] [:chapter 8]]
        others [{:topics/id 7 :item [:topic 7]} {:item [:chapter 8] :topics/id 9}]
        active {:unarchived true :visible true :undismissed true :unstaged true
                :pdf-present true :in-window true}]
    (doseq [[label changes expected]
            [[:active {} 3]
             [:archived {:unarchived false} 2]
             [:dismissed {:undismissed false} 2]
             [:hidden {:visible false} 2]
             [:staged {:unstaged false} 2]
             [:deleted {:pdf-present false} 2]
             [:complete {:all-pages-done true} 3]
             [:overdue {:deadline-passed true :days-late 8} 3]
             [:future {:in-window false} 2]]]
      (testing (name label)
        (let [facts (merge active changes)
              current (when (every? true? (queue/chapter-conditions facts)) shown)
              available (queue/order-due (cond-> others current (conj current)))
              resumed (queue/resolve-items frozen 0 available)]
          (is (= expected (count available)))
          (is (= (if (= expected 3) frozen (subvec frozen 1)) (mapv :item resumed)))
          (is (= (if (= expected 3) {:interval-days 8.0} {:skipped? true})
                (queue/chapter-next shown current 36500)))
          (is (= (if (= expected 3) {:postpone-days 5} {:skipped? true})
                (queue/chapter-postpone shown current 5))))))))
