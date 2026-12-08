(ns freememo.card-save-visit-test
  "Card Page saves keep their order per page load and card, and a visit writes
   one card version
   (plans/supermemo-like-view-of-cards/issues/01-card-saves-keep-their-order-and-write-one-version-per-visit.md,
   ADR-0012, ADR-0011).

   Database-free: the writes are thunks that record what they were asked to
   do. The database half (`update-flashcard-versioned!` with the flag off) is
   `card_versioned_flag_db_test`."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [freememo.card-visit :as card-visit]
   [freememo.db :as db]
   [freememo.occlusion :as occlusion]
   [freememo.save-order :as save-order]
   [freememo.score :as score]))

(use-fixtures :each
  (fn [f]
    (save-order/reset-entries!)
    (card-visit/reset-visits!)
    (try (f)
      (finally (save-order/reset-entries!) (card-visit/reset-visits!)))))

;; ---------------------------------------------------------------------------
;; Save order: the card key
;; ---------------------------------------------------------------------------

(deftest a-card-save-has-a-card-key
  (is (= ["client-a" :card 7] (save-order/save-key {:client-id "client-a" :card-id 7})))
  (testing "a card save and a topic save with the same number do not share a key"
    (is (not= (save-order/save-key {:client-id "client-a" :card-id 7})
              (save-order/save-key {:client-id "client-a" :topic-id 7}))))
  (testing "no client id, no key"
    (is (nil? (save-order/save-key {:card-id 7})))))

(defn- ordered
  "One card save through the order step and the visit record. Writes
   `[card-id seq write-version?]` into `log`."
  [log client card seq]
  (card-visit/ordered-card-write! {:client-id client :card-id card :edit-seq seq}
    (fn [write-version?]
      (swap! log conj [card seq write-version?])
      {:success true})))

(deftest an-older-edit-seq-for-the-same-card-is-dropped
  (let [log (atom [])]
    (is (= {:success true} (ordered log "client-a" 7 2)))
    (is (= {:success true :superseded true} (ordered log "client-a" 7 1)))
    (is (= {:success true :superseded true} (ordered log "client-a" 7 2)))
    (is (= [[7 2 true]] @log))))

(deftest saves-of-two-cards-from-one-page-load-do-not-drop-each-other
  (let [log (atom [])]
    (doseq [[card seq] [[7 1] [8 2] [7 3] [8 4]]]
      (is (= {:success true} (ordered log "client-a" card seq))))
    (is (= [[7 1 true] [8 2 true] [7 3 false] [8 4 false]] @log))))

(deftest a-card-save-and-a-topic-save-with-the-same-number-are-ordered-apart
  (let [writes (atom 0)
        write! (fn [] (swap! writes inc) {:success true})]
    (save-order/ordered-write! (save-order/save-key {:client-id "c" :topic-id 7}) 5 write!)
    (is (= {:success true}
           (card-visit/ordered-card-write! {:client-id "c" :card-id 7 :edit-seq 5}
             (fn [_] (write!)))))
    (is (= 2 @writes))))

(deftest an-older-save-that-waits-on-the-lock-is-skipped
  (let [log (atom [])
        slow (future
               (card-visit/ordered-card-write! {:client-id "c" :card-id 7 :edit-seq 2}
                 (fn [v] (Thread/sleep 300) (swap! log conj [2 v]) {:success true})))
        _ (Thread/sleep 50)
        older (future (ordered log "c" 7 1))]
    (is (= {:success true} (deref slow 2000 nil)))
    (is (= {:success true :superseded true} (deref older 2000 nil)))
    (is (= [[2 true]] @log))))

;; ---------------------------------------------------------------------------
;; Visit record
;; ---------------------------------------------------------------------------

(deftest two-saves-in-one-visit-give-one-version
  (let [log (atom [])]
    (ordered log "c" 7 1)
    (ordered log "c" 7 2)
    (is (= [true false] (map last @log)))))

(deftest a-save-after-leaving-and-coming-back-gives-a-second-version
  (let [log (atom [])]
    (ordered log "c" 7 1)
    (ordered log "c" 7 2)
    (card-visit/end-visit! "c" 7)
    (ordered log "c" 7 3)
    (ordered log "c" 7 4)
    (is (= [true false true false] (map last @log)))))

(deftest leaving-another-card-keeps-this-visit
  (let [log (atom [])]
    (ordered log "c" 7 1)
    (card-visit/end-visit! "c" 8)
    (ordered log "c" 7 2)
    (is (= [true false] (map last @log)))))

(deftest two-page-loads-on-one-card-each-get-their-own-first-version
  (let [log (atom [])]
    (ordered log "page-1" 7 1)
    (ordered log "page-2" 7 1)
    (ordered log "page-1" 7 2)
    (ordered log "page-2" 7 2)
    (is (= [true true false false] (map last @log)))))

(deftest a-failed-first-save-leaves-the-version-for-the-next-save
  (let [log (atom [])]
    (is (= false
           (:success (card-visit/ordered-card-write! {:client-id "c" :card-id 7 :edit-seq 1}
                       (fn [v] (swap! log conj [:failed v]) {:success false})))))
    (ordered log "c" 7 2)
    (ordered log "c" 7 3)
    (is (= [[:failed true] [7 2 true] [7 3 false]] @log))))

(deftest a-thrown-first-save-leaves-the-version-for-the-next-save
  (let [log (atom [])]
    (is (thrown? clojure.lang.ExceptionInfo
          (card-visit/ordered-card-write! {:client-id "c" :card-id 7 :edit-seq 1}
            (fn [_] (throw (ex-info "refused" {}))))))
    (ordered log "c" 7 2)
    (is (= [[7 2 true]] @log))))

(deftest an-idle-visit-ends
  (let [log (atom [])
        clock (atom 0)]
    (with-redefs [save-order/now-ms (fn [] @clock)]
      (ordered log "c" 7 1)
      (is (= 1 (card-visit/visit-count)))
      (reset! clock (+ card-visit/idle-ms 1))
      (ordered log "c" 8 2)
      (is (= 1 (card-visit/visit-count)) "the visit of card 7 went")
      (ordered log "c" 7 3)
      (is (= [true true true] (map last @log))))))

(deftest a-save-with-no-client-id-writes-a-version-as-the-edit-card-modal-does
  (let [log (atom [])]
    (dotimes [i 2]
      (card-visit/ordered-card-write! {:card-id 7 :edit-seq i}
        (fn [v] (swap! log conj v) {:success true})))
    (is (= [true true] @log))
    (is (zero? (card-visit/visit-count)))))

;; ---------------------------------------------------------------------------
;; The flag reaches the group writers
;; ---------------------------------------------------------------------------

(deftest the-write-version-flag-reaches-the-occlusion-and-score-group-writes
  (let [seen (atom [])
        occ-payload {:group-id 5 :mode "hide-one"
                     :geometry {:width 100 :height 100 :rects [{:x 1 :y 1 :w 5 :h 5 :ordinal 1}]}
                     :io-fields {}}
        score-payload {:group-id 6 :start-ms 0 :end-ms 1000 :clip-media-id 3
                       :geometry {:pages [{:page 1 :width 100 :height 100
                                           :rects [{:x 1 :y 1 :w 5 :h 5 :media-id 9}]}]}}]
    (with-redefs [db/occlusion-group-owner (fn [_] 1)
                  db/score-group-owner (fn [_] 1)
                  db/reconcile-occlusion-group! (fn [attrs]
                                                  (swap! seen conj [:occlusion (:write-version? attrs)])
                                                  {:group-id 5 :added-ids [] :removed []})
                  db/update-score-group! (fn [attrs]
                                           (swap! seen conj [:score (:write-version? attrs)])
                                           {:group-id 6})]
      (is (:success (occlusion/update-group! 1 occ-payload)))
      (is (:success (occlusion/update-group! 1 (assoc occ-payload :write-version? false))))
      (is (:success (score/update-group! 1 score-payload)))
      (is (:success (score/update-group! 1 (assoc score-payload :write-version? false))))
      (is (= [[:occlusion true] [:occlusion false] [:score true] [:score false]] @seen)))))
