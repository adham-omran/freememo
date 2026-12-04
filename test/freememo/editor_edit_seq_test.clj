(ns freememo.editor-edit-seq-test
  "Each published edit carries an order the server can trust
   (plans/fix-open-risks/issues/02-editor-saves-ordered-per-document.md, D3
   and D8). The server half is `editor_save_order_test`."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [freememo.editor-pane :as editor-pane]
   [freememo.save-first :as save-first]
   [freememo.rich-text-editor :as editor]))

(use-fixtures :each
  (fn [f]
    (let [dirty @editor/!dirty-html
          saved @editor/!saved-edit-id
          state @editor/!editor-state]
      (try (f)
           (finally
             (reset! editor/!dirty-html dirty)
             (reset! editor/!saved-edit-id saved)
             (reset! editor/!editor-state state))))))

(def ^:private scope {:user-id 7 :topic-id 41})

(deftest each-published-edit-has-a-higher-seq
  (reset! editor/!editor-state {:topic-id 41 :save-scope scope})
  (let [edits (vec (for [html ["a" "ab" "abc"]]
                     (do (editor/publish-dirty! html) @editor/!dirty-html)))]
    (is (apply < (map :edit-seq edits)))
    (testing "the save scope carries the page load's client id"
      (is (every? #(= editor/client-id (get-in % [:save-scope :client-id])) edits))
      (is (string? editor/client-id)))
    (testing "the save scope is otherwise the editor's"
      (is (= scope (dissoc (:save-scope (peek edits)) :client-id))))))

(deftest the-pending-edit-carries-the-seq-to-the-save
  (reset! editor/!editor-state {:topic-id 41 :save-scope scope})
  (reset! editor/!saved-edit-id nil)
  (editor/publish-dirty! "<p>x</p>")
  (let [dirty @editor/!dirty-html
        pending (save-first/pending-edit 7)
        saved (atom nil)]
    (is (= (:edit-seq dirty) (:edit-seq pending)))
    (with-redefs [editor-pane/save-editor-html!* (fn [m] (reset! saved m) {:success true})]
      (save-first/save-then-act!* 7 41 pending "Next" (fn [])))
    (is (= (:edit-seq dirty) (:edit-seq @saved)))
    (is (= editor/client-id (:client-id @saved)))))

(deftest the-auto-save-sends-the-seq
  (let [dirty {:html "h" :save-scope (assoc scope :client-id "c") :edit-id "e" :edit-seq 4}]
    (is (= {:user-id 7 :topic-id 41 :client-id "c" :html "h" :edit-seq 4}
           (editor-pane/save-map dirty 7)))))

(deftest a-superseded-answer-never-moves-the-saved-mark-back
  (reset! editor/!editor-state {:topic-id 41 :save-scope scope})
  (editor/publish-dirty! "<p>old</p>")
  (let [old-id (:edit-id @editor/!dirty-html)]
    (editor/publish-dirty! "<p>new</p>")
    (let [new-id (:edit-id @editor/!dirty-html)]
      (reset! editor/!saved-edit-id new-id)
      (testing "the Auto-save's answer for the older edit"
        (editor/ack-saved-edit! old-id)
        (is (= new-id @editor/!saved-edit-id)))
      (testing "a save-first answer for the older edit"
        (save-first/mark-edit-saved! old-id)
        (is (= new-id @editor/!saved-edit-id)))
      (testing "the answer for the current edit marks it"
        (reset! editor/!saved-edit-id nil)
        (editor/ack-saved-edit! new-id)
        (is (= new-id @editor/!saved-edit-id))))))
