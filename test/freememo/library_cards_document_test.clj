(ns freememo.library-cards-document-test
  "Library Cards for the open document (plans/supermemo-like-view-of-cards.md D9,
   ticket 09): the document filter's URL round trip, the query it narrows, and
   Find next marked, suspended and remarked card on Library Cards."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.command-bus :as bus]
            [freememo.library-cards :as library]
            [freememo.library-cards-document :as doc-filter]
            [freememo.library-cards-review :as lib-review]
            [freememo.db :as db]))

(def filters->query #'library/filters->query)
(def query->filters #'library/query->filters)

(deftest the-document-filter-goes-into-the-url-and-back
  (let [params (filters->query "" #{} #{} #{} :added :desc 42)]
    (is (= "42" (get params "doc")))
    (is (= 42 (:doc (query->filters params)))))
  (testing "no document filter leaves the parameter out"
    (is (nil? (get (filters->query "" #{} #{} #{} :added :desc nil) "doc"))))
  (testing "a word, a missing value or a non-positive number reads as no filter"
    (doseq [v [nil "" "abc" "12abc" "1.5" "-3" "0" "99999999999999999999"]]
      (is (nil? (:doc (query->filters (if v {"doc" v} {})))) (pr-str v))))
  (testing "the other filters still round trip beside it"
    (let [back (query->filters (filters->query "alpha" #{"cloze"} #{"unpushed"} #{"marked"}
                                 :document :asc 7))]
      (is (= {:text "alpha" :kinds #{"cloze"} :origins #{"unpushed"} :flags #{"marked"}
              :sort-col :document :sort-dir :asc :doc 7}
            back)))))

(def defaults {:text "" :kinds #{} :origins #{} :flags #{} :overlay-ids {}
               :sort-col :added :sort-dir :desc})

(defn card [id root title]
  {:flashcards/id id :flashcards/kind "basic" :flashcards/topic_id (+ root 1)
   :flashcards/root_topic_id root :flashcards/question (str "<p>Q" id "</p>")
   :flashcards/answer "<p>A</p>" :flashcards/created_at (java.sql.Timestamp. (* id 1000))
   :root_title title :topic_title "Page"})

(def data [(card 1 10 "Atlas") (card 2 20 "Zebra") (card 3 10 "Atlas")])

(deftest the-document-filter-shows-only-that-documents-cards
  (with-redefs [db/get-user-flashcards (constantly data)]
    (let [snapshot (library/load-user-cards* [0 0 0 0] 9001)
          q #(library/query-loaded-cards* snapshot 9001 (merge defaults %))]
      (is (= 3 (:count (q {}))))
      (let [r (q {:doc 10})]
        (is (= #{1 3} (set (mapcat :member-ids (:cards r)))))
        (is (= "Atlas" (:doc-title r))))
      (testing "an id the reader owns no cards under shows nothing and names nothing"
        (let [r (q {:doc 777})]
          (is (= 0 (:count r)))
          (is (nil? (:doc-title r)))))
      (testing "the filter is part of the view key, so a change resets the scroll"
        (is (not= (:view-key (q {:doc 10})) (:view-key (q {:doc 20}))))))))

(deftest the-chip-names-the-document
  (is (= "Document: Atlas" (doc-filter/chip-label "Atlas")))
  (is (= "Document (no cards)" (doc-filter/chip-label nil))))

(deftest a-request-sets-the-filter-once
  (let [!doc (atom nil)]
    (reset! doc-filter/!request nil)
    (doc-filter/request! 42)
    (doc-filter/apply-request! !doc @doc-filter/!request)
    (is (= 42 @!doc))
    (is (nil? @doc-filter/!request) "the request is spent")))

(deftest the-palette-command-opens-library-cards-for-the-open-document
  (let [navigations (atom [])
        ctx {:active-tab :viewer :cards-document-id 10
             :navigate! (fn [& args] (swap! navigations conj (vec args)))}]
    (reset! doc-filter/!request nil)
    (testing "available on the Viewer only with an open document"
      (is (bus/available? :open-document-cards ctx))
      (is (not (bus/available? :open-document-cards (dissoc ctx :cards-document-id))))
      (is (not (bus/available? :open-document-cards (assoc ctx :active-tab :library)))))
    (reset! bus/!ctx ctx)
    (try
      (is (= :dispatched (bus/dispatch! :open-document-cards)))
      (is (= [[:library {:type :library-cards}]] @navigations))
      (is (= 10 (:doc-id @doc-filter/!request)))
      (finally (reset! bus/!ctx {}) (reset! doc-filter/!request nil)))))

;; ── Find next marked, suspended and remarked card on Library Cards ───────

(deftest positions-count-display-rows-that-hold-a-flagged-member
  ;; rows 0..3; the visible list skips row 1 (a pending delete).
  (let [row-member-ids [[1] [2] [3 4] [5]]
        visible [0 2 3]
        ids {:marked #{4 2} :suspended #{5} :remarked #{}}]
    (is (= {:marked [1] :suspended [2] :remarked []}
          (lib-review/review-positions row-member-ids visible ids)))))

(deftest find-next-moves-through-the-matches-and-wraps
  (let [positions {:marked [1 4 7] :suspended [] :remarked [2]}
        step (fn [review state] (lib-review/find-next review positions state :v1 false))
        r1 (step nil :marked)
        r2 (step r1 :marked)
        r3 (step (step r2 :marked) :marked)]
    (is (= 1 (:target r1)))
    (is (= "Marked card 1 of 3" (:message r1)))
    (is (= 4 (:target r2)))
    (is (= "Marked card 2 of 3" (:message r2)))
    (is (= 1 (:target r3)) "it wraps to the first match")
    (testing "each state keeps its own cursor"
      (is (= 2 (:target (step r2 :remarked))))
      (is (= 7 (:target (step (step r2 :remarked) :marked)))))
    (testing "no match clears the outline and says so"
      (let [r (step r2 :suspended)]
        (is (nil? (:target r)))
        (is (= "No Suspended cards." (:message r))))
      (is (= "No Suspended cards match the filters."
            (:message (lib-review/find-next nil positions :suspended :v1 true)))))
    (testing "a new view starts again from the top and hides the old outline"
      (is (= 1 (:target (lib-review/find-next r2 positions :marked :v2 false))))
      (is (= 4 (lib-review/review-target r2 :v1)))
      (is (nil? (lib-review/review-target r2 :v2))))))

(deftest find-next-is-offered-where-a-list-can-serve-it
  (doseq [cmd [:find-next-marked-card :find-next-suspended-card :find-next-remarked-card]]
    (is (bus/available? cmd {:active-tab :library :library-cards-review? true}))
    (is (bus/available? cmd {:active-tab :viewer :card-table-review? true}))
    (testing "not on the Viewer with no Card Table (Cards in Hierarchy), nor on Library Documents"
      (is (not (bus/available? cmd {:active-tab :viewer :library-cards-review? true})))
      (is (not (bus/available? cmd {:active-tab :library}))))))
