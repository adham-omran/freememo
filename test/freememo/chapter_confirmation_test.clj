(ns freememo.chapter-confirmation-test
  (:require [clojure.test :refer [deftest is]]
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
