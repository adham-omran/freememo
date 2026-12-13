(ns freememo.chapter-preview-test
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.chapter-preview :as chapter]))

(def book {:total 100 :pages (set (range 1 101))})

(defn preview [mode text]
  (chapter/preview book (chapter/rows mode text 100)))

(deftest starts-in-a-hundred-page-book
  (let [{:keys [rows selected gaps]} (preview :starts "7, 25, 60")]
    (is (= [["Front matter" 1 6 6 false]
            ["Chapter 1" 7 24 18 true]
            ["Chapter 2" 25 59 35 true]
            ["Chapter 3" 60 100 41 true]]
          (mapv (juxt :title :start :end :length :included?) rows)))
    (is (= 94 selected))
    (is (= [[1 6]] gaps))))

(deftest explicit-ranges-keep-gaps-and-single-pages
  (let [result (preview :ranges "7–24, 30 - 59, 65-65")]
    (is (= [18 30 1] (mapv :length (:rows result))))
    (is (= [[1 6] [25 29] [60 64] [66 100]] (:gaps result)))
    (is (= 51 (:unassigned result))))
  (is (= [99 1] (mapv :length (:rows (preview :starts "1,100"))))))

(deftest invalid-fields-stay-editable
  (doseq [[mode text] [[:starts ""] [:starts "1,"] [:starts "1,,3"]
                       [:starts "0"] [:starts "101"] [:starts "1.5"]
                       [:ranges "2"] [:ranges "7-"] [:ranges "8-3"]
                       [:ranges "-1"] [:ranges "1–101"] [:ranges "2-3.5"]]]
    (testing text
      (let [result (preview mode text)]
        (is (some :error (:rows result)))
        (is (nil? (:selected result))))))
  (let [result (chapter/preview (update book :pages disj 12)
                 (chapter/rows :ranges "7-24" 100))]
    (is (re-find #"12" (get-in result [:rows 0 :error])))))

(deftest conflicts-identify-both-rows-in-input-order
  (doseq [[mode text] [[:starts "1,1"] [:starts "1,8,4"]
                       [:ranges "1-4,4-6"] [:ranges "9–12,2–5"]]]
    (testing text
      (let [{:keys [rows selected]} (preview mode text)
            [left right] (take-last 2 rows)]
        (is (nil? selected))
        (is (re-find (re-pattern (str "row " (count rows))) (or (:error left) "")))
        (is (re-find (re-pattern (str "row " (dec (count rows)))) (or (:error right) ""))))))
  (is (= ["9" "2"] (mapv :from (:rows (preview :ranges "9–12,2–5"))))))

(deftest row-edits-preserve-the-reader-s-title-and-omissions
  (let [draft (-> (chapter/rows :starts "7,25,60" 100)
                (assoc-in [1 :title] "Rocky shores")
                (assoc-in [2 :included?] false))
        result (chapter/preview book draft)]
    (is (= 59 (:selected result)))
    (is (= [[1 6] [25 59]] (:gaps result)))
    (is (= "Rocky shores" (get-in result [:rows 1 :title])))
    (is (= 65 (:selected (chapter/preview book (assoc-in draft [0 :included?] true)))))))

(deftest inventory-is-required
  (is (:error (chapter/preview {:total 0 :pages #{}} []))))

(deftest suggest-only-the-first-depth-with-distinct-physical-starts
  (let [{:keys [levels suggested]}
        (chapter/outline book [{:depth 1 :title "Part" :page 7}
                               {:depth 2 :title "Shore" :page 7 :parent "Part"}
                               {:depth 3 :title "A" :page 7}
                               {:depth 3 :title "B" :page 8}
                               {:depth 2 :title "Index" :page 100}])
        rows (chapter/outline-rows book (:entries (second levels)) {})]
    (is (= 2 suggested))
    (is (= [1 2 2] (mapv :usable levels)))
    (is (= [["Front matter" "1" "6" false] ["Shore" "7" "99" true] ["Index" "100" "100" true]]
          (mapv (juxt :title :from :to :included?) rows)))
    (is (= "Part" (:parent (second rows))))))

(deftest repair-before-inferring-ends
  (let [items (mapv (fn [p] {:depth 1 :page p}) [7 7 nil 101 4 100])
        entries (-> (chapter/outline book items) :levels first :entries)
        proposal #(chapter/preview book (chapter/outline-rows book entries %))
        broken (proposal {})
        fixed (proposal {1 {:from "25" :title "Moved"} 2 {:omit? true}
                         3 {:from "60"} 4 {:omit? true}})]
    (is (nil? (:suggested (chapter/outline book (take 4 items)))))
    (is (nil? (:selected broken)))
    (is (= ["" "" "" "" ""] (mapv :to (take 5 (rest (:rows broken))))))
    (is (every? :error (take 5 (rest (:rows broken)))))
    (is (= ["6" "24" "59" "99" "100"] (mapv :to (:rows fixed))))
    (is (= "Moved" (get-in fixed [:rows 2 :title])))
    (is (= 94 (:selected fixed)))))

(deftest late-detection-and-replacement-respect-corrections
  (let [detected {:suggested 2 :levels [{:depth 2}]}
        initial (chapter/detected chapter/initial-state detected)
        edited (assoc initial :touched? true :edits {1 {:from "15"}})
        pending (chapter/change-input edited {:text "10,30"})
        manual (chapter/change-input chapter/initial-state {:text "7,25"})]
    (is (= "2" (get-in initial [:input :depth])))
    (is (= (:input manual) (:input (chapter/detected manual detected))))
    (is (= "2" (get-in pending [:input :depth])))
    (is (= "15" (get-in pending [:edits 1 :from])))
    (is (= edited (dissoc pending :pending)))
    (is (= {:mode "starts" :depth "" :text "10,30"} (:input (chapter/replace-rows pending))))
    (is (empty? (:edits (chapter/replace-rows pending))))))

(deftest retry-keeps-the-chosen-level-and-repaired-starts
  (let [before (chapter/outline book [{:depth 2 :page 7} {:depth 2} {:depth 2 :page 60}])
        after (chapter/outline book [{:depth 1 :page 1} {:depth 1 :page 12}
                                     {:depth 2 :page 7} {:depth 2 :page 30} {:depth 2 :page 60}])
        corrected (-> (chapter/detected chapter/initial-state before)
                    (assoc :edits {1 {:from "25" :title "Recovered"}}))
        updated (chapter/detected corrected after)]
    (is (= "2" (get-in updated [:input :depth])))
    (is (= ["1" "7" "25" "60"] (mapv :from (chapter/draft book updated))))))

(deftest choosing-a-level-preserves-manual-input-until-confirmed
  (let [manual (chapter/change-input chapter/initial-state {:text "7,25"})
        pending (chapter/change-input manual {:depth "1"})]
    (is (= "7,25" (get-in pending [:input :text])))
    (is (= "1" (get-in pending [:pending :depth])))))

(deftest switching-mode-needs-approval-before-reinterpreting-manual-pages
  (let [manual (chapter/change-input chapter/initial-state {:mode "ranges" :text "7-24,30-50"})
        pending (chapter/change-input manual {:mode "starts"})
        replaced (chapter/replace-rows (chapter/change-input pending {:text "7,30"}))]
    (is (= "starts" (get-in pending [:pending :mode])))
    (is (= manual (chapter/keep-edits pending)))
    (is (= ["24" "50"] (mapv :to (chapter/draft book pending))))
    (is (= ["6" "29" "100"] (mapv :to (chapter/draft book replaced))))
    (is (= (:input manual) (:input (chapter/undo replaced))))))

(defn proposal [state]
  (chapter/preview book (chapter/draft book state)))

(deftest inspecting-moving-and-skipping-a-chapter
  (let [initial (chapter/change-input chapter/initial-state {:text "7,25,60"})
        inspected (chapter/inspect initial 2)
        moved (chapter/correct inspected book 2 {:from "26"})
        skipped (chapter/correct moved book 2 {:included? false})
        spans #(mapv (juxt :start :end :length) (:rows (proposal %)))]
    (is (= 2 (:current moved)))
    (is (= 94 (:selected (proposal inspected)) (:selected (proposal moved))))
    (is (= [[1 6 6] [7 25 19] [26 59 34] [60 100 41]] (spans moved) (spans skipped)))
    (is (= 60 (:selected (proposal skipped))))
    (is (= [[1 6] [26 59]] (:gaps (proposal skipped))))))

(deftest typing-one-correction-preserves-the-original-cut-and-undo
  (let [initial (chapter/change-input chapter/initial-state {:mode "ranges" :text "7-24,30-59,60-100"})
        edited (-> initial
                 (chapter/correct book 1 {:from "25"})
                 (chapter/correct book 1 {:from "26"}))
        moved (chapter/correct edited book 1 {:to "63"})
        spans #(mapv (juxt :start :end) (:rows (proposal %)))]
    (is (= [[7 24] [26 63] [64 100]] (spans moved)))
    (is (= (spans edited) (spans (chapter/undo moved))))
    (is (= (spans initial) (spans (chapter/undo edited))))
    (let [retyped (-> initial
                    (chapter/correct book 2 {:from ""})
                    (chapter/correct book 2 {:from "61"}))]
      (is (= [[7 24] [30 60] [61 100]] (spans retyped))))))

(deftest remove-add-split-and-merge-under-an-editable-name
  (let [initial (chapter/change-input chapter/initial-state {:text "7,25,60"})
        removed (chapter/restructure initial book 2 :remove)
        added (chapter/restructure removed book nil [:add 25 59])
        divided (chapter/restructure added book (:current added) [:split 40])
        merged (chapter/restructure divided book (:current added) :merge)
        renamed (chapter/correct merged book (:current merged) {:title "Coasts"})]
    (is (= [[25 59]] (:holes (proposal removed))))
    (is (= removed (chapter/restructure removed book 1 :merge)))
    (is (= [6 18 15 20 41] (mapv :length (:rows (proposal divided)))))
    (is (= ["Coasts" 25 59] ((juxt :title :start :end) (get-in (proposal renamed) [:rows 2]))))
    (is (= 94 (:selected (proposal renamed))))
    (is (= (proposal divided) (proposal (chapter/undo merged))))))

(deftest outline-repair-and-reset-protect-a-custom-split
  (let [outline (chapter/outline book (mapv #(hash-map :depth 2 :page %) [7 7 60]))
        initial (chapter/detected chapter/initial-state outline)
        repaired (chapter/correct initial book 1 {:from "25"})
        removed (chapter/restructure repaired book 1 :remove)
        pending (chapter/reset-outline removed)
        manual (chapter/change-input removed {:text "10,30"})]
    (is (= 94 (:selected (proposal repaired))))
    (is (:pending pending))
    (is (= [[25 59]] (:holes (proposal (dissoc pending :pending)))))
    (is (= (proposal initial) (proposal (chapter/replace-rows pending))))
    (is (= 91 (:selected (proposal (chapter/replace-rows manual)))))
    (is (= 94 (:selected (proposal (chapter/correct initial book 1 {:omit? true})))))))

(deftest undo-one-step-at-a-time
  (let [initial (chapter/change-input chapter/initial-state {:text "7,25,60"})
        twice (-> initial (chapter/step book 2 1) (chapter/step book 2 1))]
    (is (= 27 (get-in (proposal twice) [:rows 2 :start])))
    (is (= 26 (get-in (proposal (chapter/undo twice)) [:rows 2 :start])))))

(deftest inclusion-does-not-change-the-inspected-row
  (let [state (chapter/change-input chapter/initial-state {:text "7,25,60"})
        skipped (chapter/correct state book 1 {:included? false})
        front (chapter/correct skipped book 0 {:included? true})]
    (doseq [s [state skipped front]]
      (is (= "Chapter 1" (:title (chapter/current-row s (:rows (proposal s)))))))))

(deftest a-step-cannot-erase-a-single-page-chapter
  (let [state (chapter/change-input chapter/initial-state {:text "1,2,100"})
        earlier (chapter/step state book 2 -1)]
    (is (= state (chapter/step state book 1 -1)))
    (is (= state (chapter/step state book 2 1)))
    (is (= [1 97 2] (mapv :length (:rows (proposal earlier)))))))

(deftest inspecting-the-cut-and-browsing-away
  (let [rows (:rows (preview :starts "7,25,60"))
        pages #(chapter/inspection rows (rows 2) %)]
    (is (= [[24 "Chapter 1 ends"] [25 "Chapter 2 begins"]] (pages 25)))
    (is (= [[59 "Chapter 2 ends"]] (pages 59)))
    (is (= [[26 "Chapter 2"]] (pages 26)))
    (is (= [[nil "Start of PDF"] [1 "Front matter begins"]]
          (chapter/inspection rows (first rows) 1))))
  (let [rows (:rows (preview :ranges "7-24,30-59"))]
    (is (= [[29 "Unassigned"] [30 "Chapter 2 begins"]]
          (chapter/inspection rows (second rows) 30)))))

(def scheduled-book
  (assoc book :root 8 :plans
    [{:id 1 :root 8 :deadline "2027-01-01"}
     {:id 2 :root 8 :start 7 :end 24 :title "Old title" :repetitions? true}
     {:id 3 :root 8 :start 24 :end 30}
     {:id 4 :root 8 :start 25 :end 29}
     {:id 5 :root 8 :archived? true}
     {:id 6 :root 9}]))

(def proposed (chapter/rows :ranges "7-24,30-59" 100))

(deftest only-active-plans-on-this-pdf-intersect-inclusively
  (let [result (chapter/preview scheduled-book proposed)]
    (is (= [[1 1 100 [7 30]] [2 7 24 [7]] [3 24 30 [7 30]]]
          (mapv (fn [{:keys [id start end affected]}]
                  [id start end (mapv :start affected)]) (:intersections result))))
    (is (= [1 2 3] (:unresolved result)))
    (is (= "2027-01-01" (-> result :intersections first :deadline)))))

(deftest exact-keep-skips-even-with-another-name-and-rechecks-the-rest
  (let [result (chapter/preview scheduled-book proposed {1 :keep 2 :keep 3 :archive})]
    (is (= ["Chapter 1"] (mapv :title (:skipped result))))
    (is (= ["Chapter 2"] (mapv :title (:new result))))
    (is (= [1 2] (:kept result)))
    (is (= [3] (:archived result)))
    (is (= [[30] [7] [30]] (mapv #(mapv :start (:affected %)) (:intersections result))))
    (is (= [] (:unresolved result)))
    (is (= 30 (:selected result)))
    (is (= [[1 29] [60 100]] (:gaps result)))))

(deftest skipped-and-unchecked-rows-cannot-leave-an-archive-behind
  (let [state (-> chapter/initial-state
                (chapter/change-input {:mode "ranges" :text "7-24,30-59"})
                (chapter/choose scheduled-book 1 :archive)
                (chapter/choose scheduled-book 3 :archive)
                (chapter/correct scheduled-book 1 {:included? false})
                (chapter/choose scheduled-book 2 :keep))
        show #(chapter/preview scheduled-book (chapter/draft scheduled-book %) (:choices %))
        result (show state)]
    (is (= [[] [] [] [2] 0] ((juxt :new :archived :unresolved :kept :selected) result)))
    (is (= [1 3] (:unresolved (show (chapter/choose state scheduled-book 2 :archive)))))
    (is (= [1 3] (:unresolved (show (chapter/correct state scheduled-book 1 {:included? true})))))
    (is (= [1 2 3] (:unresolved (show (chapter/undo state)))))))

(deftest a-whole-book-plan-matches-a-single-chapter-through-the-last-page
  (let [whole (assoc book :root 8 :plans [{:id 1 :root 8}])
        rows (chapter/rows :starts "1" 100)
        kept (chapter/preview whole rows {1 :keep})
        replacement (chapter/preview whole rows {1 :archive})]
    (is (true? (-> kept :intersections first :exact?)))
    (is (= [1] (:kept kept)))
    (is (= 0 (:selected kept)))
    (is (= [1] (:archived replacement)))
    (is (= 100 (:selected replacement)))
    (is (= [1] (:unresolved (chapter/preview whole rows {1 :other}))))))

(def june-rows (:new (preview :starts "1,11,41")))

(deftest deadlines-and-first-learn-dates-follow-remaining-pages
  (let [result (chapter/plan-dates "2030-06-01" "2030-06-10" #{} june-rows)]
    (is (= [["2030-06-01" "2030-06-01"]
            ["2030-06-04" "2030-06-02"]
            ["2030-06-10" "2030-06-05"]]
          (mapv (juxt :deadline :first-learn) (:chapters result))))))

(deftest short-windows-share-deadlines-and-cap-learn-starts
  (let [plan #(->> june-rows (chapter/plan-dates "2030-06-01" % #{}) :chapters)]
    (is (= [["2030-06-01" "2030-06-01" true]
            ["2030-06-01" "2030-06-01" true]
            ["2030-06-02" "2030-06-02" false]]
          (mapv (juxt :deadline :first-learn :shared?) (plan "2030-06-02"))))
    (is (= (repeat 3 ["2030-06-01" "2030-06-01"])
          (map (juxt :deadline :first-learn) (plan "2030-06-01"))))))

(deftest only-uncovered-pages-of-new-chapters-contribute
  (let [rows (assoc-in (chapter/rows :ranges "7-24,30-59,60-79,81-100" 100)
               [2 :included?] false)
        selected (:new (chapter/preview scheduled-book rows {2 :keep}))
        dates #(mapv :deadline (:chapters (chapter/plan-dates "2030-06-01" "2030-06-10" % selected)))]
    (is (= ["2030-06-01" "2030-06-10"] (dates (set (range 30 60)))))
    (is (= ["2030-06-05" "2030-06-10"] (dates (:pages book))))
    (is (= ["2030-06-04" "2030-06-10"] (dates (set (range 30 50)))))))

(deftest overrides-survive-corrections-without-redistributing-other-deadlines
  (let [state (-> chapter/initial-state
                (chapter/change-input {:text "1,11,41"})
                (chapter/correct book 1 {:override "2030-06-06"})
                (chapter/correct book 2 {:override "2030-06-08"})
                (chapter/correct book 0 {:included? false})
                (chapter/correct book 2 {:from "51"}))
        plan (fn [state finish]
               (chapter/plan-dates "2030-06-01" finish #{}
                 (:new (chapter/preview book (chapter/draft book state)))))
        result (plan state "2030-06-10")]
    (is (= [["2030-06-05" "2030-06-06" "2030-06-01"]
            ["2030-06-10" "2030-06-08" "2030-06-07"]]
          (mapv (juxt :suggested :deadline :first-learn) (:chapters result))))
    (is (= 2 (:unused-days result)))
    (is (= ["2030-06-06" "2030-06-12"]
          (mapv :deadline (:chapters (plan (chapter/correct state book 2 {:override nil}) "2030-06-12")))))))

(deftest rechecking-after-midnight-uses-the-new-schedule-day
  (let [plan #(chapter/plan-dates %1 %2 #{} [(first june-rows)])]
    (is (= ["2030-06-03" "2030-06-02"]
          ((juxt :deadline :first-learn) (first (:chapters (plan "2030-06-02" "2030-06-03"))))))
    (doseq [finish ["2030-06-01" "2030-02-30" ""]]
      (is (:finish-error (plan "2030-06-02" finish))))))

(deftest invalid-overrides-identify-the-row-to-correct
  (doseq [date ["2030-05-31" "2030-06-11" "2030-06-02" "bad"]]
    (let [rows (-> june-rows (assoc-in [0 :override] "2030-06-03")
                 (assoc-in [1 :override] date))
          result (chapter/plan-dates "2030-06-01" "2030-06-10" #{} rows)]
      (is (get-in result [:chapters 1 :date-error]))
      (is (false? (:valid? result))))))

(deftest a-past-override-cannot-propose-a-past-learn-start
  (let [rows (assoc-in june-rows [0 :override] "2030-05-28")
        result (chapter/plan-dates "2030-06-01" "2030-06-10" #{} rows)]
    (is (nil? (get-in result [:chapters 1 :first-learn])))))

(deftest duplicate-merge-keeps-the-chosen-row-and-undo-restores-both
  (let [outline (chapter/outline book [{:depth 2 :page 7 :title "Part"}
                                       {:depth 2 :page 7 :title "Shore"}
                                       {:depth 2 :page 25 :title "Tides"}])
        original (-> (chapter/detected chapter/initial-state outline)
                   (chapter/correct book 1 {:included? false})
                   (chapter/inspect 0))
        merged (chapter/restructure original book 1 [:merge-start 0])
        restored (chapter/undo merged)]
    (is (= [["Front matter" 1 6 false] ["Shore" 7 24 false] ["Tides" 25 100 true]]
          (mapv (juxt :title :start :end :included?) (:rows (proposal merged)))))
    (is (= 1 (:current merged)))
    (is (= (proposal original) (proposal restored)))
    (is (= 0 (:current restored)))))

(deftest capacities-share-one-default-and-reject-invalid-edits
  (let [plan #(chapter/plan-dates "2030-06-01" "2030-06-10" #{}
                (assoc-in (:new (preview :starts "1,11,41")) [1 :capacity] %))]
    (is (= [20 7 20] (mapv :daily-capacity (:chapters (plan "7")))))
    (doseq [bad ["" "0" "-1" "1.5" "2x" "2147483648"]]
      (is (false? (:valid? (plan bad))))
      (is (seq (get-in (plan bad) [:chapters 1 :capacity-error]))))))

(deftest combine-only-reliable-new-work-on-the-same-calendar-days
  (let [rows (mapv #(assoc %1 :id %2) (chapter/rows :starts "7,25,60" 100) (range))
        compare-plans (fn [choice last-estimate]
                        (chapter/review-work
                          (chapter/preview scheduled-book rows {1 :archive 2 :keep 3 choice 4 :archive})
                          {1 {:status :ok :daily-load {0 50}}
                           2 {:status :ok :daily-load {0 2 1 5}}
                           3 last-estimate}))
        good {:status :ok :daily-load {0 4 1 1 2 3}}
        both (compare-plans :archive good)
        overlap (compare-plans :keep good)]
    (is (= {0 6 1 6 2 3} (:daily-load both)))
    (is (== 6 (:peak both)))
    (is (= :overlap (get-in overlap [:statuses 2])))
    (is (= (:daily-load good) (:daily-load overlap)))
    (is (:partial? overlap))
    (doseq [status [:no-config :no-cards :stale]]
      (let [work (compare-plans :keep {:status status :daily-load {0 70}})]
        (is (= status (get-in work [:statuses 3])))
        (is (nil? (:peak work)))
        (is (nil? (:daily-load work)))))
    (is (= :unavailable (get-in (compare-plans :archive nil) [:statuses 3])))))
