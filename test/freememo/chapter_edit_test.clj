(ns freememo.chapter-edit-test
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.chapter-confirmation :as confirmation]))

(def saved {:chapter_name "Coasts" :first_page 2 :last_page 5
            :target_date "2027-06-20" :daily_capacity 40})

(def current {[2 5] {:total 4 :covered 3 :known 1}
              [1 6] {:total 6 :covered 5 :known 2}
              [3 4] {:total 2 :covered 1 :known 0}
              [3 6] {:total 4 :covered 3 :known 1}})

(deftest correcting-physical-pages-previews-progress-and-replaces-both-starting-counts
  (doseq [[bounds after] [[[1 6] {:total 6 :covered 5 :known 2}]
                          [[3 4] {:total 2 :covered 1 :known 0}]
                          [[3 6] {:total 4 :covered 3 :known 1}]]]
    (testing (str bounds)
      (let [edit (confirmation/chapter-edit saved
                   (zipmap [:first_page :last_page] bounds) [1 2 3 4 5 6] current)]
        (is (= {:total 4 :covered 3 :known 1} (:before edit)))
        (is (= after (:after edit)))
        (is (= (select-keys after [:known :covered]) (:baseline edit)))))))

(deftest other-edits-keep-the-original-baseline-even-after-an-append
  (doseq [fields [{:chapter_name "Cliffs"} {:target_date "2027-06-22"} {:daily_capacity 75}]]
    (let [edit (confirmation/chapter-edit saved fields [1 2 3 4 5 6 7] current)]
      (is (:ok edit))
      (is (= 5 (:last_page (:plan edit))))
      (is (= {:total 4 :covered 3 :known 1} (:before edit) (:after edit)))
      (is (nil? (:baseline edit))))))

(deftest only-valid-fields-and-complete-physical-ranges-can-be-saved
  (doseq [fields [{:chapter_name " "} {:chapter_name "Bad\nname"} {:first_page 0}
                  {:last_page nil} {:last_page 1} {:last_page 7} {:first_page 2.5}
                  {:target_date "2027-02-29"} {:daily_capacity 0} {:daily_capacity nil}
                  {:chapter_interval_days 4}]]
    (is (false? (:ok (confirmation/chapter-edit saved fields [1 2 3 4 5 6] current))) (str fields)))
  (doseq [pages [[1 2 4 5] [1 2 2 4 5]]]
    (is (false? (:ok (confirmation/chapter-edit saved {:chapter_name "Bay"} pages current))))))
