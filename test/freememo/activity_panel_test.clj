(ns freememo.activity-panel-test
  "What a finished Activity row says under its label. Needs no database."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.activity-panel :as panel]))

(deftest a-finished-row-says-why-then-what-then-how-far
  (testing "an error wins over everything"
    (is (= "Sync failed: boom"
          (panel/finished-line {:error "Sync failed: boom" :summary "12 sent to Anki"
                                :done 3 :total 9}))))
  (testing "a summary wins over progress"
    (is (= "12 sent to Anki"
          (panel/finished-line {:summary "12 sent to Anki" :done 12 :total 12}))))
  (testing "progress when no words were recorded"
    (is (= "12 / 40" (panel/finished-line {:done 12 :total 40}))))
  (testing "nothing at all"
    (is (= "" (panel/finished-line {})))
    (is (= "" (panel/finished-line {:error "" :summary "" :phase "writing"}))
      "never the phase of a run that has ended")))

(deftest an-import-batch-row-reads-file-k-of-n-and-the-file-name
  (testing "the phase names the file in flight, beside its bytes"
    (is (= "File 2 of 5: Lecture 2.pdf (1.0 MB / 4.0 MB)"
          (panel/status-line {:phase "File 2 of 5: Lecture 2.pdf"
                              :phase-with-progress? true
                              :progress-unit :bytes
                              :done 1048576 :total 4194304}))))
  (testing "with no proportion yet, the phase alone"
    (is (= "File 1 of 5: a.pdf"
          (panel/status-line {:phase "File 1 of 5: a.pdf" :phase-with-progress? true}))))
  (testing "another type keeps the proportion alone"
    (is (= "1.0 MB / 4.0 MB"
          (panel/status-line {:phase "uploading" :progress-unit :bytes
                              :done 1048576 :total 4194304}))))
  (testing "a finished batch says what it imported"
    (is (= "Imported 3 of 5 files, 2 not imported."
          (panel/finished-line {:summary "Imported 3 of 5 files, 2 not imported."
                                :done 10 :total 10})))))
