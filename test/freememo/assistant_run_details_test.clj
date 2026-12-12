(ns freememo.assistant-run-details-test
  "The Sources table of an answer's details. Runs with the database down."
  (:require [clojure.test :refer [deftest is]]
            [freememo.assistant-run-details :as details]))

(deftest an-image-records-row-shows-its-label-and-that-it-was-not-sent
  ;; plans/fix-images-uploaded-being-omitted-from-the-context.md D7
  (let [row (details/source-row {:document_topic_id 50 :page_number 3
                                 :anchor "fig" :document_title "Biology"
                                 :display_label "Page 3, Figure, image 2 (not sent)"
                                 :quoted_text "Krebs cycle"})]
    (is (= "Biology, page 3 — Page 3, Figure, image 2 (not sent)" (:label row)))
    (is (= "/viewer/topic/50/3#fig" (:target row)))
    (is (:excerpt? row))))
