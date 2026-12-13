(ns freememo.learn-chapter-test
  (:require [clojure.test :refer [deftest is]]
            [freememo.activity :as activity]
            [freememo.db :as db]
            [freememo.editor-pane :as editor]
            [freememo.learn-session :as session]))

(def shown {:item [:chapter 7] :topics/id 7 :bounds [7 24]})

(deftest postpone-limits-apply-only-to-chapters
  (is (= 366 (session/postpone-days nil "366")))
  (is (= 2 (session/postpone-days nil "2.5")))
  (is (= 365 (session/postpone-days shown "365")))
  (doseq [text ["366" "0" "2.5" ""]]
    (is (nil? (session/postpone-days shown text)))))

(deftest chapter-next-stays-on-a-failed-page-save
  (let [writes (atom [])
        pending {:html "edited" :edit-id "edit" :edit-seq 9
                 :save-scope {:user-id 3 :topic-id 42 :client-id "tab"}}]
    (with-redefs [editor/save-editor-html!* (fn [edit]
                                            (swap! writes conj (:topic-id edit))
                                            {:success false :error "refused"})
                  activity/record-failure! (constantly nil)
                  db/advance-chapter! (fn [& _] (swap! writes conj :chapter))]
      (is (= {:success false :error "refused"}
            (session/advance-chapter* 3 shown pending nil)))
      (is (= [42] @writes)))))

(deftest chapter-next-never-advances-past-an-unsaved-card
  (let [writes (atom [])]
    (with-redefs [activity/record-failure! (constantly nil)
                  db/advance-chapter! (fn [& _] (swap! writes conj :review))]
      (is (= {:success false :error "Missing answer"}
            (session/advance-chapter* 3 shown nil {:error "Missing answer"})))
      (is (empty? @writes)))))

(deftest chapter-next-exposes-a-changed-range-before-accepting-another-action
  (let [current (assoc shown :chapter "Shores" :topics/title "Book" :bounds [7 25] :page 8)]
    (with-redefs [db/advance-chapter! (fn [_ _] {:changed current})]
      (let [answer (session/advance-chapter* 3 shown nil nil)]
        (is (false? (:success answer)))
        (is (= "Shores · Book · pages 7–25" (session/chapter-label (:changed answer))))))))

(deftest postpone-stays-on-the-chapter-when-the-consulted-page-cannot-save
  (let [writes (atom [])
        pending {:html "edited" :edit-id "edit" :edit-seq 10
                 :save-scope {:user-id 3 :topic-id 42 :client-id "tab"}}]
    (with-redefs [editor/save-editor-html!* (fn [edit]
                                            (swap! writes conj (:topic-id edit))
                                            {:success false :error "refused"})
                  activity/record-failure! (constantly nil)
                  db/postpone-chapter! (fn [& _] (swap! writes conj :chapter))
                  db/postpone-topic! (fn [& _] (swap! writes conj :topic))]
      (is (= {:success false :error "refused"}
            (session/advance-review* 3 {:chapter shown :pending pending :days 5})))
      (is (= [42] @writes)))))

(deftest postpone-requires-a-fresh-action-after-a-range-change
  (let [current (assoc shown :bounds [8 24] :chapter "Shores" :topics/title "Book")]
    (with-redefs [db/postpone-chapter! (fn [user subject days]
                                        (when (= [3 shown 5] [user subject days])
                                          {:changed current}))]
      (let [answer (session/advance-review* 3 {:chapter shown :topic-id [:chapter 7] :days 5})]
        (is (false? (:success answer)))
        (is (= "Shores · Book · pages 8–24" (session/chapter-label (:changed answer))))))))
