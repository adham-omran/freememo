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

(def textbook (assoc book :total 100 :pages (set (range 1 101))))
(def corrected
  (-> preview/initial-state
    (preview/change-input {:text "7,25,60"})
    (preview/step textbook 2 1)
    (preview/correct textbook 2 {:included? false})
    (preview/correct textbook 1 {:capacity "12" :override "2026-06-04"})
    (assoc :finish "2026-06-10")))

(deftest review-the-same-pages-and-dates-that-schedule-will-save
  (let [{:keys [result proposal]} (preview/review textbook corrected "2026-06-01")]
    (is (= [60 40 [[1 6] [26 59]]] ((juxt :selected :unassigned :gaps) result)))
    (is (= [{:title "Chapter 1" :start 7 :end 25 :daily-capacity 12
             :override "2026-06-04" :deadline "2026-06-04" :first-learn "2026-06-01"}
            {:title "Chapter 3" :start 60 :end 100 :daily-capacity 30
             :deadline "2026-06-10" :first-learn "2026-06-05"}]
          (:chapters proposal)))
    (is (:ok (confirmation/decide "2026-06-01" textbook
               (assoc proposal :confirmation-id (str (random-uuid))))))))

(deftest approve-only-resolved-new-plans
  (let [exact {:id 8 :root 5 :start 7 :end 25}
        whole {:id 9 :root 5 :start 1 :end nil}
        pdf (assoc textbook :plans [whole exact])
        propose #(-> (preview/review %1 %2 "2026-06-01") :proposal)
        resolved (assoc corrected :choices {8 :keep 9 :archive})
        proposal (propose pdf resolved)]
    (is (= [whole exact] (:reviewed-plans proposal)))
    (is (= {:ok true :kept [8] :archived [9]
            :skipped [{:title "Chapter 1" :start 7 :end 25}]}
          (select-keys (confirmation/decide "2026-06-01" pdf
                         (assoc proposal :confirmation-id (str (random-uuid))))
            [:ok :kept :archived :skipped])))
    (is (nil? (propose pdf corrected)))
    (is (nil? (propose pdf (preview/correct resolved pdf 3 {:included? false}))))
    (is (nil? (propose (dissoc textbook :source-version) corrected)))
    (doseq [state [(assoc corrected :finish "2026-05-31")
                   (preview/change-input corrected {:text "1,2"})
                   (preview/correct corrected textbook 1 {:title "A\nB"})
                   (preview/correct corrected textbook 1 {:capacity "0"})
                   (preview/correct corrected textbook 1 {:to "101"})]]
      (is (nil? (propose textbook state))))))

(deftest recover-exactly-the-confirmed-request
  (let [proposal (:proposal (preview/review textbook corrected "2026-06-01"))
        pending (preview/submit {} corrected proposal)
        sent (:request pending)
        recovered (clojure.edn/read-string (pr-str pending))
        failed (preview/settle recovered {:ok false :error "Retry"})
        changed (assoc proposal :choices {8 :archive})
        receipt {:ok true :created [11 12]}]
    (is (confirmation/valid-request? sent))
    (is (= pending (preview/submit pending corrected changed)))
    (is (= receipt (confirmation/replay 4 (:request recovered)
                     {:user-id 4 :request sent :result receipt})))
    (is (= corrected (:draft failed)))
    (is (= sent (:request (preview/submit failed corrected proposal))))
    (doseq [revision [changed (assoc proposal :source-version "replacement")
                      (:proposal (preview/review textbook corrected "2026-06-02"))]]
      (is (not= (:confirmation-id sent)
            (get-in (preview/submit failed corrected revision) [:request :confirmation-id]))))
    (let [done (preview/settle recovered receipt)]
      (is (= done (preview/submit done corrected proposal))))))

(deftest refreshed-review-keeps-corrections-but-requires-new-conflict-approval
  (let [pdf (assoc textbook :plans [{:id 1 :root 5 :start 7 :end 25}])
        state (assoc corrected :choices {1 :archive})
        proposal (:proposal (preview/review pdf state "2026-06-01"))
        session (preview/settle (preview/submit {} state proposal) {:ok false :error "Refresh"})]
    (is (= {1 :archive} (:choices (preview/resume pdf session))))
    (doseq [fresh [(assoc pdf :source-version "another")
                   (assoc-in pdf [:plans 0 :end] 26)]]
      (let [reopened (preview/resume fresh session)]
        (is (empty? (:choices reopened)))
        (is (= "26" (:from (nth (preview/draft fresh reopened) 2))))
        (is (nil? (:proposal (preview/review fresh reopened "2026-06-01"))))))))

(deftest undo-replacement-after-study
  (let [fresh {:id 7 :title "New" :start 3 :end 4 :daily-capacity 30}
        prior {:id 6 :title "Original" :start 3 :end 4 :archived-at "yesterday"}
        whole {:id 4 :archived-at "yesterday"}
        batch {:created [fresh] :archived [prior whole] :other-ranges [{:id 5 :start 1 :end 2}]}
        kept {:id 5 :title "Skipped match" :start 1 :end 2}]
    (is (= {:ok true :archive [7] :restore [6 4]}
          (confirmation/reversal batch
            [prior whole kept (assoc fresh :history ["advance"] :due "tomorrow")])))))

(deftest undo-refuses-changes-to-either-side-of-a-replacement
  (let [new {:id 8 :title "Chapter" :start 3 :end 4 :daily-capacity 30}
        old {:id 6 :archived-at "yesterday" :deadline "2026-06-10"}
        batch {:created [new] :archived [old]}]
    (doseq [plans [[old] [new] [new (dissoc old :archived-at)]
                   [new (assoc old :deadline "2026-06-11")]
                   [new (assoc old :archived-at "today")]
                   [(assoc new :archived-at "today") old]
                   [(assoc new :title "Renamed") old]
                   [(assoc new :daily-capacity 42) old]
                   [(assoc new :end 5) old]]]
      (is (= {:ok false :error "A schedule changed after this split. No schedules were changed by Undo."}
            (confirmation/reversal batch plans))))))

(deftest undo-wont-restore-over-a-new-overlap
  (let [new {:id 8 :start 3 :end 4}
        old {:id 6 :start 2 :end 4 :archived-at "yesterday"}
        check #(confirmation/reversal {:created [new] :archived [old]} [new old %])]
    (is (:ok (check {:id 9 :start 5})))
    (is (re-find #"overlap" (or (:error (check {:id 9 :end 2})) "")))))
