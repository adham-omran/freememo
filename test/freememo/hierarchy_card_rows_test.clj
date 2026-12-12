(ns freememo.hierarchy-card-rows-test
  "Cards in Hierarchy: `build-rows` lists each open topic's cards after its
   child topics (plans/supermemo-like-view-of-cards.md D7, D19, D20, D22).
   The shown-set read attaches each open topic's cards as :cards, oldest
   first, and gives every topic row :has_cards. No database."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.hierarchy-side-panel :as hsp]))

(defn- topic [id parent kind & {:as more}]
  (merge {:topics/id id :topics/parent_id parent :topics/kind kind
          :topics/title (str "t" id) :topics/status "active"}
         more))

(defn- card [id topic-id created & {:as more}]
  (merge {:flashcards/id id :flashcards/topic_id topic-id :flashcards/kind "basic"
          :label_src (str "q" id) :created created
          :flashcards/anki_note_id 9 :flashcards/local_current_digest "a"
          :flashcards/local_baseline_digest "a"}
         more))

(defn- rows [items open-id expanded]
  (let [root (first (filter #(nil? (:topics/parent_id %)) items))]
    (hsp/build-rows root open-id (group-by :topics/parent_id items) expanded items)))

(defn- shape
  "Each row as [depth kind id]: :topic or :card, with the card row's key."
  [rows]
  (mapv (fn [r] (if (:card r)
                  [(:depth r) :card (:card-key r)]
                  [(:depth r) :topic (:topics/id (:topic r))]))
        rows))

(deftest mode-off-gives-todays-rows
  (let [items [(topic 1 nil "basic" :has_children true)
               (topic 2 1 "basic" :has_children false)]
        out (rows items 2 #{})]
    (is (= [[0 :topic 1] [1 :topic 2]] (shape out)))
    (is (every? #(contains? % :topic) out))
    (is (not-any? #(contains? (:topic %) :cards) out))))

(deftest topics-first-then-cards-oldest-first
  (let [items [(topic 1 nil "basic" :has_children true :has_cards true
                      :cards [(card 30 1 100.0) (card 10 1 200.0)])
               (topic 2 1 "basic" :has_children false :has_cards false :cards [])]
        out (rows items 1 #{})]
    (is (= [[0 :topic 1] [1 :topic 2] [1 :card [:card 30]] [1 :card [:card 10]]]
           (shape out)))
    (testing "a topic row carries no card list onto the wire"
      (is (not-any? #(contains? (:topic %) :cards) out)))
    (testing "a card row carries its label, kind, unsynced fact and its target's facts"
      (is (= {:id 30 :topic-id 1 :kind "basic" :label "q30" :unsynced? false
              :member-ids [30] :group-id nil}
             (:card (nth out 2)))))))

(deftest a-topic-with-only-cards-is-expandable
  (let [items [(topic 1 nil "basic" :has_children true :has_cards false :cards [])
               (topic 2 1 "basic" :has_children false :has_cards true)]
        [_ child] (rows items 1 #{})]
    (is (true? (:has-children child)))
    (testing "and expanding it shows its cards"
      (let [items [(topic 1 nil "basic" :has_children true :has_cards false :cards [])
                   (topic 2 1 "basic" :has_children false :has_cards true
                          :cards [(card 5 2 1.0)])]]
        (is (= [[0 :topic 1] [1 :topic 2] [2 :card [:card 5]]]
               (shape (rows items 1 #{2}))))))))

(deftest a-collapsed-topic-shows-no-cards
  (let [items [(topic 1 nil "basic" :has_children true :has_cards false :cards [])
               (topic 2 1 "basic" :has_children false :has_cards true
                      :cards [(card 5 2 1.0)])]]
    (is (= [[0 :topic 1] [1 :topic 2]] (shape (rows items 1 #{}))))))

(deftest groups-are-one-row-each
  (let [items [(topic 1 nil "basic" :has_children false :has_cards true
                      :cards [(card 1 1 1.0 :flashcards/kind "occlusion" :flashcards/occlusion_group_id 7
                                    :occlusion_mask_count 3 :label_src "")
                              (card 2 1 1.0 :flashcards/kind "occlusion" :flashcards/occlusion_group_id 7
                                    :occlusion_mask_count 3 :label_src "")
                              (card 3 1 2.0 :flashcards/kind "score" :flashcards/score_group_id 8
                                    :flashcards/score_direction "audio-front")
                              (card 4 1 2.0 :flashcards/kind "score" :flashcards/score_group_id 8
                                    :flashcards/score_direction "sheet-front")
                              (card 5 1 3.0 :flashcards/kind "overlapping" :label_src "List")])]
        out (rows items 1 #{})]
    (is (= [[0 :topic 1] [1 :card [:occlusion-group 7]] [1 :card [:score-group 8]] [1 :card [:card 5]]]
           (shape out)))
    (is (= [1 2] (:member-ids (:card (nth out 1)))))
    (is (= "Image occlusion (3 masks)" (:label (:card (nth out 1)))))
    (is (= "Audio to sheet and sheet to audio" (:label (:card (nth out 2)))))))

(deftest a-group-is-unsynced-when-any-member-is
  (let [items [(topic 1 nil "basic" :has_children false :has_cards true
                      :cards [(card 1 1 1.0 :flashcards/occlusion_group_id 7 :flashcards/kind "occlusion")
                              (card 2 1 1.0 :flashcards/occlusion_group_id 7 :flashcards/kind "occlusion"
                                    :flashcards/anki_note_id nil)])]]
    (is (true? (:unsynced? (:card (second (rows items 1 #{}))))))))

(deftest a-card-on-a-hidden-page-sits-under-the-source-document
  (let [items [(topic 1 nil "pdf" :has_children true :has_cards true :cards [(card 21 1 5.0)])
               (topic 2 1 "page" :page_number 1 :has_children true :has_cards true
                      :cards [(card 20 2 1.0)])
               (topic 3 2 "basic" :has_children false :has_cards false :cards [])]
        out (rows items 1 #{})]
    (is (= [[0 :topic 1] [1 :topic 3] [1 :card [:card 20]] [1 :card [:card 21]]]
           (shape out)))))

(deftest a-topic-and-a-card-with-one-id-have-two-keys
  (let [items [(topic 5 nil "basic" :has_children false :has_cards true
                      :cards [(card 5 5 1.0)])]
        out (rows items 5 #{})
        keys (mapv hsp/panel-row-key out)]
    (is (= 2 (count (distinct keys))))
    (is (= (set keys) (hsp/panel-row-ids out)))
    (testing "the window marks only the row whose key arrived"
      (is (= [false true]
             (mapv :fresh? (hsp/panel-window out 0 10 #{[:card 5]})))))
    (testing "the DOM keys differ too"
      (is (= 2 (count (distinct (map hsp/dom-row-key out))))))))

(deftest the-selected-card-row-is-current
  ;; The Card Page (plans/supermemo-like-view-of-cards.md D12): the panel is
  ;; opened at the card's topic, and the card's row is the current one, so the
  ;; reveal scrolls to it and the topic row can be clicked to open the topic.
  (let [items [(topic 1 nil "basic" :has_children true :has_cards false :cards [])
               (topic 2 1 "basic" :has_children false :has_cards true
                      :cards [(card 5 2 1.0) (card 6 2 2.0)])]
        root (first items)
        out (hsp/build-rows root 2 (group-by :topics/parent_id items) #{} items 6)]
    (is (= [[0 :topic 1] [1 :topic 2] [2 :card [:card 5]] [2 :card [:card 6]]]
           (shape out)))
    (is (= [false false false true] (mapv #(boolean (:current? %)) out)))
    (is (= 3 (hsp/current-index out)))
    (testing "the card's topic stays open, its arrow down"
      (is (true? (:expanded-display? (nth out 1))))))
  (testing "a card in a group selects the group's row"
    (let [items [(topic 1 nil "basic" :has_children false :has_cards true
                        :cards [(card 7 1 1.0 :flashcards/occlusion_group_id 3
                                      :flashcards/kind "occlusion")
                                (card 8 1 1.0 :flashcards/occlusion_group_id 3
                                      :flashcards/kind "occlusion")])]
          out (hsp/build-rows (first items) 1 (group-by :topics/parent_id items) #{} items 8)]
      (is (= [false true] (mapv #(boolean (:current? %)) out)))))
  (testing "with the mode off the card's topic row is current"
    (let [items [(topic 1 nil "basic" :has_children true)
                 (topic 2 1 "basic" :has_children false)]
          out (hsp/build-rows (first items) 2 (group-by :topics/parent_id items) #{} items 6)]
      (is (= [false true] (mapv #(boolean (:current? %)) out))))))

(deftest the-topic-under-a-card-is-the-row-its-card-row-sits-under
  ;; plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md D2: a card
  ;; address mounts the topic whose row the card's row sits under, by the
  ;; same rule build-rows flattens page topics with.
  (testing "a card on an extract sits under the extract"
    (is (= 3 (hsp/row-topic-id {:topic-id 3 :topic-kind "basic" :topic-parent-id 2
                                :root-id 1 :root-kind "pdf"}))))
  (testing "a card on a hidden PDF, EPUB or web page topic sits under the Source Document"
    (doseq [kind ["pdf" "epub" "web" "wikipedia"]]
      (is (= 1 (hsp/row-topic-id {:topic-id 2 :topic-kind "page" :topic-parent-id 1
                                  :root-id 1 :root-kind kind}))
          kind)))
  (testing "a card on a Source Document sits under the Source Document"
    (is (= 1 (hsp/row-topic-id {:topic-id 1 :topic-kind "pdf" :topic-parent-id nil
                                :root-id 1 :root-kind "pdf"}))))
  (testing "a page topic is shown when its root does not flatten pages"
    (is (= 2 (hsp/row-topic-id {:topic-id 2 :topic-kind "page" :topic-parent-id 1
                                :root-id 1 :root-kind "basic"}))))
  (testing "build-rows agrees: the hidden page's card sits under the root's row"
    (let [items [(topic 1 nil "epub" :has_children true :has_cards false :cards [])
                 (topic 2 1 "page" :page_number 1 :has_children false :has_cards true
                        :cards [(card 20 2 1.0)])]
          out (vec (rows items 1 #{}))
          parent-of (fn [i] (->> (subvec out 0 i) reverse
                                 (some #(when (and (:topic %) (< (:depth %) (:depth (out i))))
                                          (:topics/id (:topic %))))))
          card-at (first (keep-indexed (fn [i r] (when (:card r) i)) out))]
      (is (= (parent-of card-at)
             (hsp/row-topic-id {:topic-id 2 :topic-kind "page" :topic-parent-id 1
                                :root-id 1 :root-kind "epub"}))))))

(deftest a-card-row-is-current-as-soon-as-the-client-selects-it
  ;; plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md D5: the
  ;; card's row is current at once, before the Card Page shows. The rows the
  ;; server built for the last selection still say which topic is open, so
  ;; the client marks the current row from the card it selected.
  (let [items [(topic 1 nil "basic" :has_children true :has_cards true
                      :cards [(card 5 1 1.0) (card 6 1 2.0)])]
        built (vec (rows items 1 #{}))
        [topic-row card-5 card-6] built
        current (fn [card-id cards?]
                  (mapv #(hsp/shown-current? % card-id cards?) built))]
    (testing "the rows the server built carry the open topic apart from the card"
      (is (:open-topic? topic-row))
      (is (not-any? :open-topic? [card-5 card-6])))
    (testing "a topic address: the open topic's row is current"
      (is (= [true false false] (current nil true))))
    (testing "a card selected on rows built without it: its row alone is current"
      (is (= [false true false] (current 5 true)))
      (is (= [false false true] (current 6 true))))
    (testing "rows built for card 5 give card 6 at once, and the topic back at once"
      (let [built-5 (vec (hsp/build-rows (first items) 1 (group-by :topics/parent_id items) #{} items 5))]
        (is (= [false false true] (mapv #(hsp/shown-current? % 6 true) built-5)))
        (is (= [true false false] (mapv #(hsp/shown-current? % nil true) built-5)))))
    (testing "an occlusion group's row is current for any of its masks"
      (is (hsp/shown-current? {:card {:member-ids [7 8]}} 8 true)))
    (testing "with the mode off the panel lists no cards, so the topic stays current"
      (is (hsp/shown-current? topic-row 5 false)))))
