;; From the repository root after vendor/fetch!
;; clj -M:test -m cljs.main -t node -d target/outline -o target/outline.js -c freememo.chapter-outline-test && node target/outline.js
(ns freememo.chapter-outline-test
  (:require [freememo.chapter-outline :as outline]
            [freememo.chapter-wizard-model :as model]))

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
      (fn [{:keys [levels suggested labels] :as detection}]
        (assert (= 2 suggested))
        (assert (= ["i" "ii" "iii" "iv" "v" "vi" "1"] (take 7 labels)))
        (assert (= ["Part <I>"] (mapv :title (:entries (first levels)))))
        (let [starts (model/outline-starts detection 2 100)]
          (assert (= [7 25 60 100] (mapv :from starts)))
          (assert (= "مصبات الأنهار" (:title (nth starts 1))))
          (assert (= "Part <I>" (:parent (last (:entries (second levels))))))
          (assert (= 2 (model/depth {:outline detection} 100))))))
  (.then #(check! "broken"
            (fn [{:keys [levels unresolved?] :as detection}]
              (let [entries (:entries (second levels))
                    starts (model/outline-starts detection 2 100)]
                (assert unresolved?)
                (assert (= [7 7 nil nil 4 25 60 100] (mapv :page entries)))
                ;; Repeated, missing and backward starts are dropped, not guessed.
                (assert (= [7 25 60 100] (mapv :from starts)))))))
  (.then #(check! "scan" (fn [result] (assert (empty? (:levels result))) (assert (nil? (:suggested result))))))
  (.then #(outline/read! #js {:getOutline (fn [] (js/Promise.reject (js/Error. "Broken outline")))
                              :getPageLabels (fn [] (js/Promise.resolve #js ["i"]))} book))
  (.then (fn [result]
           (assert (:failed? result))
           (assert (= ["i"] (:labels result)))))
  (.then #(println "PDF.js nested, broken and scan proposals passed.")))
