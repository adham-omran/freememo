(ns freememo.chapter-wizard-model-test
  "Seam 2 of plans/pdf-chapter-split-wizard.md: the pure part model."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.chapter-wizard-model :as w]))

(def book {:title "Book" :total 100})

(defn- opened [starts]
  (-> w/initial (w/choose :method :pages) (w/choose :starts starts) (w/to-chapters 100)))

(defn- summary [st]
  (mapv (juxt :name :from :to :included?) (w/rows st book)))

(deftest page-starts-make-front-matter-and-parts
  (is (= [["Book: front matter" 1 6 false]
          ["Book: pages 7-24" 7 24 true]
          ["Book: pages 25-59" 25 59 true]
          ["Book: pages 60-100" 60 100 true]]
        (summary (opened "7, 25, 60")))))

(deftest a-start-at-page-one-makes-no-front-matter
  (is (= [["Book: pages 1-49" 1 49 true] ["Book: pages 50-100" 50 100 true]]
        (summary (opened "1 50")))))

(deftest page-text-is-parsed-loosely
  (is (= [7 25 60] (w/parse-pages "60; 7, x 25, 25, 0, 101" 100))))

(deftest next-needs-two-parts
  (let [st (w/choose w/initial :method :pages)]
    (is (= 0 (w/part-count (w/choose st :starts "") 100)))
    (is (= 1 (w/part-count (w/choose st :starts "1") 100)))
    (is (= 2 (w/part-count (w/choose st :starts "7") 100)) "front matter plus one part")
    (is (= "3 parts: front matter 1–6, pages 7–24, pages 25–100"
          (w/parts-line (w/choose (w/choose st :starts "7 25") :x 1) book)))))

(deftest add-and-remove-a-break
  (let [st (opened "7 25")
        added (w/toggle-break st 40)]
    (is (= [[1 6] [7 24] [25 39] [40 100]] (mapv (juxt :from :to) (w/rows added book))))
    (is (:included? (nth (w/rows added book) 3)))
    (is (= "Book: pages 40-100" (:name (nth (w/rows added book) 3))) "a new part has a default name")
    (is (= (summary st) (summary (w/toggle-break added 40))) "toggling again removes it")))

(deftest the-first-parts-start-cannot-be-removed
  (let [st (opened "7 25")]
    (is (= st (w/toggle-break st 1)))
    (is (= (summary st) (summary (w/toggle-break st 1))))))

(deftest an-edited-name-wins-and-survives-a-move
  (let [st (-> (opened "7 25") (w/set-field 1 :name "Intro"))
        moved (-> st (w/toggle-break 25) (w/toggle-break 26))]
    (is (= "Intro" (:name (second (w/rows st book)))))
    (is (= ["Book: front matter" "Intro" "Book: pages 26-100"]
          (mapv :name (w/rows moved book))))))

(deftest selection-decides-the-request
  (let [st (-> (opened "7 25") (w/set-field 0 :included? true) (w/set-field 2 :included? false))]
    (is (= [{:from 1 :to 6 :name "Book: front matter"} {:from 7 :to 24 :name "Book: pages 7-24"}]
          (w/request-parts st book)))))

(deftest a-new-step-1-choice-drops-the-edits
  (let [st (w/toggle-break (opened "7 25") 40)
        changed (w/choose st :starts "10")]
    (is (nil? (:custom changed)))
    (testing "back with no change keeps edits"
      (is (= (:custom st) (:custom (w/to-chapters st 100)))))
    (is (= [[1 9] [10 100]] (mapv (juxt :from :to) (w/rows (w/to-chapters changed 100) book))))))

(deftest labels
  (is (= "1 PDF" (w/plural-pdfs 1)))
  (is (= "4 PDFs" (w/plural-pdfs 4)))
  (is (= "7–24" (w/span {:from 7 :to 24})))
  (is (= "1 page" (w/page-count-label {:from 5 :to 5}))))

(deftest work-on-original-sums-the-selected-pages
  (let [counts {4 {:extracts 3 :cards 3} 6 {:extracts 0 :cards 1} 9 {:extracts 5 :cards 5}}
        rows [{:from 3 :to 6}]]
    (is (= {:extracts 3 :cards 4} (w/work-on-original counts rows)))
    (is (= "4 cards and 3 extracts stay on the original PDF. Each new PDF links to them."
          (w/work-note (w/work-on-original counts rows))))
    (is (= "1 card and 1 extract stay on the original PDF. Each new PDF links to them."
          (w/work-note {:extracts 1 :cards 1})))
    (is (nil? (w/work-note (w/work-on-original counts [{:from 1 :to 2}]))))))
