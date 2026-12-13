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
