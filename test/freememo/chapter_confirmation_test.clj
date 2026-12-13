(ns freememo.chapter-confirmation-test
  (:require [clojure.test :refer [deftest is]]
            [freememo.chapter-preview :as preview]
            [freememo.chapter-confirmation :as confirmation]))

(def book {:root 5 :source-version "original" :pages #{1 2 3 4} :total 4 :covered #{}})
(def request
  {:root 5 :source-version "original" :confirmation-id (str (random-uuid))
   :finish "2026-06-10"
   :chapters [{:title "One" :start 1 :end 2 :daily-capacity 30
               :deadline "2026-06-05" :first-learn "2026-06-01"}
              {:title "Two" :start 3 :end 4 :daily-capacity 20
               :deadline "2026-06-10" :first-learn "2026-06-06"}]})

(deftest only-confirm-concrete-conflict-free-chapters
  (let [check #(confirmation/decide "2026-06-01" %1 %2)]
    (is (:ok (check book request)))
    (doseq [change [{:title ""} {:title "a\nb"} {:title (apply str (repeat 501 "a"))}
                    {:start 0} {:start 1.2} {:end nil} {:end 3} {:end 5}
                    {:daily-capacity 0} {:daily-capacity 2147483648}
                    {:override "2026-06-11"} {:override "bad"}]]
      (is (false? (:ok (check book (update-in request [:chapters 0] merge change)))) (str change)))
    (doseq [change [{:finish "2026-05-31"} {:chapters []} {:root 6} {:user-id 1}
                    {:confirmation-id nil} {:choices {3 :keep}}]]
      (is (false? (:ok (check book (merge request change))))))
    (doseq [change [{:pages #{1 3 4}} {:source-version "changed"}
                    {:plans [{:id 3 :root 5 :start 2 :end 3}]}]]
      (is (false? (:ok (check (merge book change) request)))))))

(deftest revised-dates-need-approval
  (doseq [[day covered expected] [["2026-06-02" #{} [["2026-06-06" "2026-06-02"] ["2026-06-10" "2026-06-07"]]]
                                  ["2026-06-01" #{1} [["2026-06-04" "2026-06-01"] ["2026-06-10" "2026-06-05"]]]]]
    (let [current (assoc book :covered covered)
          {:keys [ok revised]} (confirmation/decide day current request)]
      (is (false? ok))
      (is (= expected (mapv (juxt :deadline :first-learn) revised)))
      (is (:ok (confirmation/decide day current (assoc request :chapters revised))))))
  (let [manual (-> request (assoc-in [:chapters 0 :override] "2026-06-03")
                 (assoc-in [:chapters 0 :deadline] "2026-06-03"))]
    (is (false? (:ok (confirmation/decide "2026-06-01" book manual))))
    (is (:ok (confirmation/decide "2026-06-01" book
               (assoc-in manual [:chapters 1 :first-learn] "2026-06-04"))))))

(deftest retry-is-bound-to-the-reader-and-reviewed-choices
  (let [receipt {:user-id 7 :request request :result {:ok true :created [22 23]}}]
    (is (= (:result receipt) (confirmation/replay 7 (into (sorted-map) request) receipt)))
    (is (false? (:ok (confirmation/replay 8 request receipt))))
    (doseq [change [{:title "Renamed"} {:daily-capacity 22} {:override "2026-06-05"}]]
      (is (false? (:ok (confirmation/replay 7 (update-in request [:chapters 0] merge change) receipt)))))))

(def exact {:id 8 :root 5 :title "Earlier title" :start 1 :end 2 :deadline "2026-06-20"})
(def whole {:id 9 :root 5 :start nil :end nil :deadline "2026-06-22"})
(def existing (assoc book :plans [exact whole]))
(def skipping
  (-> request
    (assoc :choices {8 :keep 9 :archive} :reviewed-plans [exact whole])
    (update-in [:chapters 0] select-keys [:title :start :end])
    (assoc-in [:chapters 1 :first-learn] "2026-06-01")))

(deftest keeping-a-renamed-match-redistributes-the-days-before-confirmation
  (let [shown (preview/preview existing (preview/rows :starts "1,3" 4) (:choices skipping))
        saved (confirmation/decide "2026-06-01" existing skipping)]
    (is (= [8] (:kept shown) (:kept saved)))
    (is (= [9] (:archived shown) (:archived saved)))
    (is (= [1] (mapv :start (:skipped shown)) (mapv :start (:skipped saved))))
    (is (= [(second (:chapters skipping))] (:chapters saved)))
    (is (= (:chapters skipping)
          (:revised (confirmation/decide "2026-06-01" existing
                      (assoc-in skipping [:chapters 1 :first-learn] "2026-06-06")))))))

(deftest approval-only-covers-current-effective-intersections
  (let [save #(confirmation/decide "2026-06-01" %1 %2)
        partial {:id 10 :root 5 :start 2 :end 2}
        current (update existing :plans conj partial)]
    (is (:ok (save current skipping)))
    (doseq [changed [(assoc skipping :choices {8 :keep})
                     (assoc-in skipping [:choices 10] :archive)
                     (assoc-in skipping [:choices 11] :archive)
                     (assoc-in skipping [:choices 9] :other)
                     (dissoc skipping :reviewed-plans)
                     (assoc skipping :chapters [(first (:chapters skipping))]
                       :choices {8 :keep} :reviewed-plans [exact])]]
      (is (false? (:ok (save current changed)))))
    (doseq [plans [[exact] [whole] [exact whole (assoc partial :end 3)]
                   [(assoc exact :title "Edited") whole]
                   [exact (assoc whole :deadline "2026-06-23")]
                   [exact (assoc whole :start 2)]
                   [exact (assoc whole :root 6)]]]
      (is (false? (:ok (save (assoc book :plans plans) skipping)))))))

(deftest distinguish-exact-replacements-from-other-archives
  (let [replace-both (assoc request :choices {8 :archive 9 :archive}
                       :reviewed-plans [exact whole])
        saved (confirmation/decide "2026-06-01" existing replace-both)]
    (is (= [8 9] (:archived saved)))
    (is (= [8] (:replaced saved)))
    (is (= (:chapters request) (:chapters saved)))
    (is (false? (:ok (confirmation/replay 7 skipping
                       {:user-id 7 :request replace-both :result {:ok true}}))))))
