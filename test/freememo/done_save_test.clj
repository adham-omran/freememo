(ns freememo.done-save-test
  "Done saves the Pending Edit before it marks the topic done
   (plans/fix-open-risks/issues/03-done-saves-pending-edit-first.md, D2, D7).

   The browser checks are `done-saves-pending-edit` and `done-failed-save-stays`
   in `playwright/learn-session-run.mjs`. These tests hold the order and the
   failure rule of the server step and the hold rule of the click, with the
   database writes stubbed, so they need no database."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [freememo.activity :as activity]
   [freememo.commands :as commands]
   [freememo.content-toolbar-extract :as extract]
   [freememo.db :as db]
   [freememo.editor-pane :as editor-pane]
   [freememo.save-first :as save-first]
   [freememo.rich-text-editor :as editor]))

(use-fixtures :each
  (fn [f]
    (let [dirty @editor/!dirty-html
          saved @editor/!saved-edit-id
          held @editor/!held-topic-id]
      (try (f)
           (finally
             (reset! editor/!dirty-html dirty)
             (reset! editor/!saved-edit-id saved)
             (reset! editor/!held-topic-id held))))))

(def ^:private scope {:user-id 7 :topic-id 41})
(def ^:private pending {:html "<p>edit</p>" :save-scope scope :edit-id "e1" :edit-seq 3})

(defn- run-done
  "Calls the Done server step with stubbed writes. Returns the result and the
   calls, in order."
  [pending {:keys [save-result done-throws?]}]
  (let [calls (atom [])]
    (with-redefs [editor-pane/save-editor-html!*
                  (fn [m] (swap! calls conj [:save m]) save-result)
                  db/done-topic!
                  (fn [user-id topic-id]
                    (swap! calls conj [:done user-id topic-id])
                    (when done-throws? (throw (ex-info "db down" {}))))
                  commands/bump!
                  (fn [user-id channel] (swap! calls conj [:bump user-id channel]))
                  activity/record-failure!
                  (fn [user-id m] (swap! calls conj [:failure user-id m]) 1)]
      (let [result (extract/done-topic!* 7 41 pending)]
        {:result result :calls @calls}))))

(deftest done-saves-then-marks-the-topic-done
  (testing "a pending edit: the save runs first, then done and its :done bump"
    (let [{:keys [result calls]} (run-done pending {:save-result {:success true}})]
      (is (= [:save :done :bump] (mapv first calls)))
      (is (= 41 (:topic-id (second (first calls)))))
      (is (= [:done 7 41] (second calls)))
      (is (= [:bump 7 :done] (nth calls 2)))
      (is (= {:success true :saved-edit-id "e1"} result))))
  (testing "no pending edit: Done sends no body"
    (let [{:keys [result calls]} (run-done nil {})]
      (is (= [[:done 7 41] [:bump 7 :done]] calls))
      (is (= {:success true :saved-edit-id nil} result)))))

(deftest a-failed-save-does-not-mark-the-topic-done
  (testing "the save fails: no done, no bump, one failure row, the error back"
    (let [{:keys [result calls]} (run-done pending {:save-result {:success false :error "refused"}})]
      (is (= [:save :failure] (mapv first calls)))
      (is (= [:failure 7 {:error "refused" :what "Save before Done" :subject-id 41}] (second calls)))
      (is (= {:success false :error "refused"} result))))
  (testing "the done write throws: one failure row and the error, never a throw"
    (let [{:keys [result calls]} (run-done nil {:done-throws? true})]
      (is (= [:done :failure] (mapv first calls)))
      (is (= "Done" (:what (nth (second calls) 2))))
      (is (= {:success false :error "db down"} result)))))

(deftest done-holds-the-editor-only-when-it-advances-a-queue
  (testing "in a queue, on an editor kind: the click holds the editor and captures the edit"
    (reset! editor/!held-topic-id nil)
    (reset! editor/!dirty-html (assoc pending :topic-id 41))
    (reset! editor/!saved-edit-id nil)
    (let [event (save-first/tap-done! 41 true true 7)]
      (is (= 41 @editor/!held-topic-id))
      (is (= 41 (:topic-id event)))
      (is (string? (:id event)))
      (is (= pending (:pending event)))))
  (testing "two clicks give two events, so each one re-arms the token"
    (is (not= (:id (save-first/tap-done! 41 true true 7))
              (:id (save-first/tap-done! 41 true true 7)))))
  (testing "outside a queue (the Library): no hold, the edit is still captured"
    (reset! editor/!held-topic-id nil)
    (reset! editor/!dirty-html (assoc pending :topic-id 41))
    (reset! editor/!saved-edit-id nil)
    (let [event (save-first/tap-done! 41 false true 7)]
      (is (nil? @editor/!held-topic-id))
      (is (= pending (:pending event)))))
  (testing "in a queue, on a kind with no editor body: no hold"
    (reset! editor/!held-topic-id nil)
    (save-first/tap-done! 41 true false 7)
    (is (nil? @editor/!held-topic-id)))
  (testing "no pending edit: the event carries none"
    (reset! editor/!dirty-html nil)
    (is (nil? (:pending (save-first/tap-done! 41 true true 7)))))
  (testing "a failed save releases the editor"
    (reset! editor/!held-topic-id 41)
    (is (= :released (save-first/release-editor!)))
    (is (nil? @editor/!held-topic-id))))
