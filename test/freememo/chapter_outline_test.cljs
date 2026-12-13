;; From the repository root after vendor/fetch!
;; clj -M:test -m cljs.main -t node -d target/outline -o target/outline.js -c freememo.chapter-outline-test && node target/outline.js
(ns freememo.chapter-outline-test
  (:require [freememo.chapter-outline :as outline]
            [freememo.chapter-preview :as chapter]))

(def vendor (str (.cwd js/process) "/resources/public/freememo/vendor/pdf.js@3.11.174/"))
(set! (.-pdfjsWorker js/global) (js/require (str vendor "pdf.worker.min.js")))
(def pdfjs (js/require (str vendor "pdf.min.js")))
(def fixture (js/require (str (.cwd js/process) "/playwright/support/chapter-pdf.cjs")))
(def book {:total 100 :pages (set (range 1 101))})

(defn check! [kind verify]
  (-> (.getDocument pdfjs (js/Uint8Array. (fixture kind)))
    .-promise
    (.then (fn [doc]
             (-> (outline/read! doc book)
               (.then verify)
               (.finally #(.destroy doc)))))))

(-> (check! "nested"
      (fn [{:keys [levels suggested labels]}]
        (assert (= 2 suggested))
        (assert (= ["i" "ii" "iii" "iv" "v" "vi" "1"] (take 7 labels)))
        (assert (= ["Part <I>"] (mapv :title (:entries (first levels)))))
        (let [rows (chapter/outline-rows book (:entries (second levels)) {})]
          (assert (= ["1" "7" "25" "60" "100"] (mapv :from rows)))
          (assert (= "مصبات الأنهار" (:title (nth rows 2))))
          (assert (= "Part <I>" (:parent (last rows))))
          (assert (= "100" (:to (last rows)))))))
  (.then #(check! "broken"
            (fn [{:keys [levels unresolved?] :as detection}]
              (let [entries (:entries (second levels))
                    state (-> (chapter/detected chapter/initial-state detection)
                            (assoc :edits {1 {:from "15"} 2 {:omit? true}
                                           3 {:omit? true} 4 {:omit? true}}))
                    repaired (chapter/preview book (chapter/draft book state))]
                (assert unresolved?)
                (assert (= 94 (:selected repaired)))
                (assert (= 14 (get-in repaired [:rows 1 :end])))
                (assert (= ["7" "7" "" "" "4" "25" "60" "100"] (mapv :from entries)))
                (assert (every? :boundary-error (take 5 (rest (chapter/outline-rows book entries {})))))))))
  (.then
    (fn [_]
      (check! "broken"
        (fn [original]
          (let [edited (-> (chapter/detected chapter/initial-state original)
                         (chapter/restructure book 0 [:merge-start 1])
                         (chapter/correct book 0 {:title "Tide pools"})
                         (chapter/inspect 5))
                failed (chapter/detected edited {:failed? true})
                rows #(chapter/draft book %)]
            (assert (= (rows edited) (rows failed)))
            (assert (= (:labels original) (get-in failed [:outline :labels])))
            (check! "nested"
              (fn [late]
                (let [retried (chapter/detected failed late)
                      reset (chapter/reset-outline retried)]
                  (assert (= (rows edited) (rows retried)))
                  (doseq [pending [reset (chapter/change-input retried {:depth "1"})
                                   (chapter/change-input retried {:text "10,30"})]]
                    (assert (:pending pending))
                    (assert (= (rows edited) (rows (chapter/keep-edits pending)))))
                  (let [accepted (chapter/replace-rows reset)
                        restored (chapter/undo accepted)]
                    (assert (= ["1" "7" "25" "60" "100"] (mapv :from (rows accepted))))
                    (assert (= (rows edited) (rows restored)))
                    (assert (= 5 (:current restored))))))))))))
  (.then #(check! "scan" (fn [result] (assert (empty? (:levels result))) (assert (nil? (:suggested result))))))
  (.then #(outline/read! #js {:getOutline (fn [] (js/Promise.reject (js/Error. "Broken outline")))
                              :getPageLabels (fn [] (js/Promise.resolve #js ["i"]))} book))
  (.then (fn [result]
           (assert (:failed? result))
           (assert (= ["i"] (:labels result)))))
  (.then #(println "PDF.js nested, broken and scan proposals passed.")))
