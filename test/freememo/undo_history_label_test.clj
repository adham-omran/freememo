(ns freememo.undo-history-label-test
  "The undo history names what each entry undoes. Database-free."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.undo-history-modal]))

(def ^:private action-label #'freememo.undo-history-modal/action-label)

(deftest a-delete-document-entry-names-its-count
  ;; plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D3, story 24.
  (testing "one ref: the single-document wording"
    (is (= "Deleted a document" (action-label "delete-document" [7]))))
  (testing "several refs: one bulk Delete"
    (is (= "Deleted 3 documents" (action-label "delete-document" [7 8 9]))))
  (testing "an entry with no refs reads as one document"
    (is (= "Deleted a document" (action-label "delete-document" [])))))
