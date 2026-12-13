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
