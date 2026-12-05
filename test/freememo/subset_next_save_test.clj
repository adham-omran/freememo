(ns freememo.subset-next-save-test
  "The subset review's Next saves the Pending Edit first
   (plans/fix-open-risks/issues/04-subset-review-next-saves-pending-edit-first.md,
   D17 to D20).

   The browser checks are in `playwright/subset-review-run.mjs`. These tests
   hold the order and the failure rule of the server step, with the database
   writes stubbed, so they need no database."
  (:require
   [clojure.test :refer [deftest is testing]]
   [freememo.activity :as activity]
   [freememo.commands :as commands]
   [freememo.db :as db]
   [freememo.editor-pane :as editor-pane]
   [freememo.rich-text-editor :as editor]
   [freememo.save-first :as save-first]
   [freememo.subset-review :as subset-review]))

(def ^:private scope {:user-id 7 :topic-id 41})
(def ^:private pending {:html "<p>edit</p>" :save-scope scope :edit-id "e1" :edit-seq 3})

(defn- run-next
  "Calls the subset review's Next server step with stubbed writes. Returns the
   result and the calls, in order."
  [outstanding? pending {:keys [save-result write-throws?]}]
  (let [calls (atom [])
        write (fn [tag]
                (fn [user-id topic-id]
                  (swap! calls conj [tag user-id topic-id])
                  (when write-throws? (throw (ex-info "db down" {})))))]
    (with-redefs [editor-pane/save-editor-html!*
                  (fn [m] (swap! calls conj [:save m]) save-result)
                  db/advance-topic! (write :advance)
                  db/touch-topic! (write :touch)
                  commands/bump!
                  (fn [user-id channel] (swap! calls conj [:bump user-id channel]))
                  activity/record-failure!
                  (fn [user-id m] (swap! calls conj [:failure user-id m]) 1)]
      (let [result (subset-review/next-topic* 7 41 outstanding? pending)]
        {:result result :calls @calls}))))

(deftest next-saves-then-writes-the-schedule
  (testing "a due topic: the save runs first, then advance-topic!, and no bump"
    (let [{:keys [result calls]} (run-next true pending {:save-result {:success true}})]
      (is (= [:save :advance] (mapv first calls)))
      (is (= 41 (:topic-id (second (first calls)))))
      (is (= [:advance 7 41] (second calls)))
      (is (= {:success true :saved-edit-id "e1"} result))))
  (testing "a topic that is not due: the save runs first too, then touch-topic!, and no bump"
    (let [{:keys [result calls]} (run-next false pending {:save-result {:success true}})]
      (is (= [:save :touch] (mapv first calls)))
      (is (= [:touch 7 41] (second calls)))
      (is (= {:success true :saved-edit-id "e1"} result))))
  (testing "no pending edit: Next sends no body"
    (let [{:keys [result calls]} (run-next true nil {})]
      (is (= [[:advance 7 41]] calls))
      (is (= {:success true :saved-edit-id nil} result)))))

(deftest a-failed-save-writes-no-schedule
  (doseq [outstanding? [true false]]
    (testing (str "outstanding? " outstanding? ": no schedule write, one failure row, the error back")
      (let [{:keys [result calls]} (run-next outstanding? pending
                                     {:save-result {:success false :error "refused"}})]
        (is (= [:save :failure] (mapv first calls)))
        (is (= [:failure 7 {:error "refused" :what "Save before Next" :subject-id 41}]
               (second calls)))
        (is (= {:success false :error "refused"} result))))))

(deftest a-failed-schedule-write-records-next
  (doseq [outstanding? [true false]]
    (testing (str "outstanding? " outstanding? ": one \"Next\" row and the error, never a throw")
      (let [{:keys [result calls]} (run-next outstanding? nil {:write-throws? true})]
        (is (= 2 (count calls)))
        (is (= :failure (first (second calls))))
        (is (= "Next" (:what (nth (second calls) 2))))
        (is (not-any? #(= :bump (first %)) calls))
        (is (= {:success false :error "db down"} result))))))

(deftest the-tap-captures-the-due-flag-and-closes-the-gate
  (let [dirty @editor/!dirty-html
        saved @editor/!saved-edit-id
        held @editor/!held-topic-id
        state @editor/!editor-state]
    (try
      (reset! editor/!dirty-html (assoc pending :topic-id 41))
      (reset! editor/!saved-edit-id nil)
      (reset! editor/!held-topic-id nil)
      (reset! editor/!editor-state {:topic-id 41})
      (let [!gate (atom nil)
            event (subset-review/tap-next! !gate 41 false true 7 1000)]
        (testing "the event carries the topic, its due flag and the Pending Edit"
          (is (= 41 (:topic-id event)))
          (is (false? (:outstanding? event)))
          (is (= pending (:pending event))))
        (testing "the gate is closed and the editor held"
          (is (save-first/next-gate-closed? @!gate 41 41 true))
          (is (= 41 @editor/!held-topic-id)))
        (testing "a second tap does not count, so a double tap advances one topic"
          (is (nil? (subset-review/tap-next! !gate 41 false true 7 1300)))))
      (finally
        (reset! editor/!dirty-html dirty)
        (reset! editor/!saved-edit-id saved)
        (reset! editor/!held-topic-id held)
        (reset! editor/!editor-state state)))))

(deftest the-session-finds-its-topic-by-id
  ;; Done bumps :refresh, and the re-read queue drops every topic done or
  ;; reviewed today. An index into it skipped topics; the passed set does not.
  (let [row (fn [id] {:topics/id id})
        before [(row 1) (row 2) (row 3) (row 4)]]
    (testing "Next on 1 shows 2"
      (is (= 2 (:topics/id (first (subset-review/remaining-queue before #{1}))))))
    (testing "Done on 2 after Next on 1: the re-read drops 1 and 2, and 3 shows"
      (is (= 3 (:topics/id (first (subset-review/remaining-queue
                                    [(row 3) (row 4)] #{1}))))))
    (testing "a passed topic the queue still holds is not shown again"
      (is (= [3 4] (map :topics/id (subset-review/remaining-queue before #{1 2})))))
    (testing "nil while the queue loads"
      (is (= [] (subset-review/remaining-queue nil #{}))))))
