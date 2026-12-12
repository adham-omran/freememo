(ns freememo.card-target-test
  "The card target that the Card Table row, the Hierarchy Panel's card row and
   the Card Page share (plans/supermemo-like-view-of-cards.md D9, D24; ticket
   08 of that spec)."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.card-components :as cc]
            [freememo.card-rows :as card-rows]
            [freememo.card-target :as card-target]
            [freememo.command-targets :as targets]
            [freememo.commands :as commands]
            [freememo.hierarchy-side-panel :as panel]))

(defn- card [id kind & {:as more}]
  (merge {:flashcards/id id :flashcards/kind kind :flashcards/topic_id 7
          :flashcards/root_topic_id 1 :flashcards/question "<p>Q</p>"
          :flashcards/answer "<p>A</p>"}
    more))

(defn- table-subject
  "The subject the Card Table row builds for the display row of `rows`."
  [rows]
  (card-target/card-subject (cc/card-view (first (card-rows/collapse-groups rows)))))

(defn- hierarchy-subject
  "The subject the Hierarchy Panel's card row builds for the same rows."
  [rows]
  (card-target/card-subject (panel/card-row-view (first (card-rows/collapse-groups rows)))))

(deftest a-card-row-states-the-facts-of-the-card-table-row
  (testing "a Basic card"
    (let [rows [(card 5 "basic")]]
      (is (= (table-subject rows) (hierarchy-subject rows)))
      (is (= {:member-ids [5] :topic-id 7 :history-scope [:card 5]
              :card-id 5 :copyable? true}
            (hierarchy-subject rows)))))
  (testing "an Occlusion group: every member, the group's history, no copy"
    (let [rows [(card 9 "occlusion" :flashcards/occlusion_group_id 3)
                (card 8 "occlusion" :flashcards/occlusion_group_id 3)]]
      (is (= (table-subject rows) (hierarchy-subject rows)))
      (is (= {:member-ids [8 9] :topic-id 7 :history-scope [:occlusion-group 3]
              :card-id 8 :copyable? false}
            (hierarchy-subject rows)))))
  (testing "a Score group keeps no history"
    (let [rows [(card 4 "score" :flashcards/score_group_id 2)
                (card 6 "score" :flashcards/score_group_id 2)]]
      (is (= (table-subject rows) (hierarchy-subject rows)))
      (is (nil? (:history-scope (hierarchy-subject rows))))
      (is (= [4 6] (:member-ids (hierarchy-subject rows)))))))

(defn- menu-ids [subject]
  (set (map :id (targets/menu-items commands/registry
                  (card-target/card-target subject :viewer (fn [_] nil))))))

(deftest a-card-row-offers-history-copy-and-delete
  (testing "a Basic card"
    (is (every? (menu-ids (card-target/card-subject
                            {:id 5 :kind "basic" :member-ids [5] :topic-id 7}))
          [:card-history :copy-card-row :delete-cards])))
  (testing "an Occlusion group has History and Delete, and its copy is the occlusion modal's"
    (let [ids (menu-ids (card-target/card-subject
                          {:id 8 :kind "occlusion" :group-id 3 :member-ids [8 9] :topic-id 7}))]
      (is (every? ids [:card-history :delete-cards]))
      (is (not (ids :copy-card-row)))))
  (testing "a Score card has Delete only of the three"
    (let [ids (menu-ids (card-target/card-subject
                          {:id 4 :kind "score" :member-ids [4 6] :topic-id 7}))]
      (is (ids :delete-cards))
      (is (not (ids :card-history)))
      (is (not (ids :copy-card-row))))))

(deftest history-scope-names-the-card-or-the-group
  (is (= [:card 5] (card-target/history-scope "basic" 5 nil)))
  (is (= [:card 5] (card-target/history-scope "overlapping" 5 nil)))
  (is (= [:occlusion-group 3] (card-target/history-scope "occlusion" 8 3)))
  (is (nil? (card-target/history-scope "score" 4 nil))))
