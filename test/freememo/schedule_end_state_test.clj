(ns freememo.schedule-end-state-test
  "End states and chapter links in the Study Scheduler.

   1. Which schedule a reading view speaks for, when a document has more than
      one. The pill named the soonest target, which on a book split into a
      finished first half and a live second half is the half the reader has
      already left.
   2. A target date that has passed. `days-until` floors at 0, so `feasibility`
      could not tell a target three weeks gone from one today, and reported the
      lapse as a maturation window too short — a sentence about a horizon in
      days when the horizon is over.
   3. The overdue readout names its magnitude, because the day after a target
      and four months after it call for different actions.

   Chapter links and Home use fixed page progress without PostgreSQL or Anki."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.db :as db]
            [freememo.schedule :as schedule]
            [freememo.home-page :as home]
            [freememo.schedule-forecast :as fc]))

;; ---------------------------------------------------------------------------
;; Which schedule the reading view is about
;; ---------------------------------------------------------------------------

(def ^:private first-half
  "Pages 1–100, target forty days gone."
  {:id 1 :first-page 1 :last-page 100 :days-to-target -40})

(def ^:private second-half
  "Pages 101 to the end, target twelve days out."
  {:id 2 :first-page 101 :last-page nil :days-to-target 12})

(deftest the-page-in-view-outranks-the-nearest-deadline
  (testing "a page inside a range picks that range's schedule"
    (is (= 2 (:id (fc/pick-for-page [first-half second-half] 150))))
    (is (= 1 (:id (fc/pick-for-page [first-half second-half] 50)))))
  (testing "and it does so even when that schedule's target has passed —
            `overdue` about the right pages beats on-time about the wrong ones"
    (is (= 1 (:id (fc/pick-for-page [first-half second-half] 100)))))
  (testing "the order the rows arrive in does not decide"
    (is (= 2 (:id (fc/pick-for-page [second-half first-half] 150))))))

(deftest an-open-ended-range-runs-to-the-document-end
  (is (fc/covers-page? {:first-page 101 :last-page nil} 4000))
  (is (fc/covers-page? {:first-page nil :last-page 100} 1))
  (is (fc/covers-page? {:first-page nil :last-page nil} 7))
  (is (not (fc/covers-page? {:first-page 101 :last-page nil} 100))))

(deftest a-nil-page-is-inside-no-range
  (testing "a non-PDF and the PDF root's own screen report no page. Answering
            true would make every schedule equally relevant instead of none,
            which is the same thing as having no rule at all"
    (is (not (fc/covers-page? {:first-page nil :last-page nil} nil)))))

(deftest with-no-page-a-live-schedule-beats-an-expired-one
  (testing "this is the fallback, and it is already better than soonest-target:
            the expired row has the SOONER date and must still lose"
    (is (= 2 (:id (fc/pick-for-page [first-half second-half] nil))))))

(deftest among-expired-schedules-the-most-recent-lapse-wins
  (testing "`abs` reads in both directions: days remaining while live, days
            since once expired"
    (is (= 2 (:id (fc/pick-for-page [{:id 1 :days-to-target -90}
                                     {:id 2 :days-to-target -3}]
                    nil)))))
  (testing "and among live ones the soonest deadline still wins"
    (is (= 1 (:id (fc/pick-for-page [{:id 1 :days-to-target 3}
                                     {:id 2 :days-to-target 90}]
                    nil))))))

(deftest a-full-tie-breaks-on-id-so-the-choice-is-stable
  (is (= 4 (:id (fc/pick-for-page [{:id 9 :days-to-target 5}
                                   {:id 4 :days-to-target 5}]
                  nil)))))

(deftest no-schedules-means-no-badge
  (is (nil? (fc/pick-for-page [] 12)))
  (is (nil? (fc/pick-for-page nil 12))))

;; ---------------------------------------------------------------------------
;; A target date that has passed
;; ---------------------------------------------------------------------------

(defn- feas
  "`feasibility` over the shape a real past-target schedule produced: 7 of 23
   pages known, an 11-day maturation lead, and a horizon floored to 0."
  [past?]
  (fc/feasibility {:projected-known 7 :required-pages 23 :reachable-pages 23
                   :peak-load 0.0 :observed-capacity 60 :horizon 0
                   :past-target? past? :maturation-lead 11}))

(deftest a-passed-target-suppresses-the-maturation-window-reason
  (testing "both describe a horizon shorter than the lead, and only one of them
            is the fact the reader needs"
    (let [r (set (:reasons (feas true)))]
      (is (contains? r :past-target))
      (is (not (contains? r :no-maturation-window)))))
  (testing "a target TODAY still raises it — the window really is too short,
            and the date can still move"
    (let [r (set (:reasons (feas false)))]
      (is (contains? r :no-maturation-window))
      (is (not (contains? r :past-target))))))

(deftest a-passed-target-keeps-its-shortfall
  (testing "`:short-of-target` is what makes `earliest-feasible-day` run, and
            that search is the date the panel needs in order to say when the
            covered pages become known"
    (is (contains? (set (:reasons (feas true))) :short-of-target))))

(deftest the-flag-is-echoed-so-a-surface-can-switch-panels-on-it
  (is (true? (:past-target? (feas true))))
  (is (false? (:past-target? (feas false)))))

(deftest a-passed-target-is-never-feasible
  (is (false? (:feasible? (feas true)))))

(deftest a-schedule-that-reached-everything-still-reports-the-lapse
  (testing "nothing is short and nothing is over capacity, so `:past-target` is
            the only reason — which is the panel's 'this schedule is finished'
            branch"
    (let [f (fc/feasibility {:projected-known 23 :required-pages 23
                             :reachable-pages 23 :peak-load 0.0
                             :observed-capacity 60 :horizon 0
                             :past-target? true :maturation-lead 11})]
      (is (= [:past-target] (:reasons f)))
      (is (nil? (:earliest-day f))))))

;; ---------------------------------------------------------------------------
;; The deadline readout
;; ---------------------------------------------------------------------------

(deftest the-overdue-token-names-its-magnitude
  (is (= "12d overdue" (fc/deadline-token -12)))
  (is (= "1d overdue" (fc/deadline-token -1)))
  (is (= "today" (fc/deadline-token 0)))
  (is (= "5d" (fc/deadline-token 5)))
  (testing "nil has no deadline to miss"
    (is (= "today" (fc/deadline-token nil)))))

(deftest the-badge-face-keeps-its-today-anchor-past-the-target
  (testing "the label drops only when the day token is itself `today`, so an
            overdue face still anchors its quota"
    (is (= "today 3 pages, 12d overdue" (fc/schedule-badge-face 3 -12)))
    (is (= "3 pages, today" (fc/schedule-badge-face 3 0)))))

(def estuaries
  {:id 2 :title "Coastal Ecology" :root-topic-id 91 :chapter-name "Estuaries"
   :first-page 25 :last-page 59 :days-to-target 5})

(deftest chapter-links-distinguish-the-reading-destination-from-work-left
  (let [pages [{:page-number 4} {:page-number 25 :done? true} {:page-number 26} {:page-number 27}]
        link (fc/document-link estuaries pages)]
    (is (= "Estuaries in Coastal Ecology, pages 25–59" (:title link)))
    (is (= 91 (:root-topic-id link)))
    (is (= 26 (:document-page link) (:next-page-number link)))
    (let [complete (fc/document-link estuaries (mapv #(assoc % :done? true) pages))]
      (is (= 25 (:document-page complete)))
      (is (nil? (:next-page-number complete))))
    (let [ordinary (fc/document-link (dissoc estuaries :chapter-name) pages)]
      (is (= "Coastal Ecology" (:title ordinary)))
      (is (nil? (:document-page ordinary)))
      (is (= 26 (:next-page-number ordinary))))))

(deftest pace-identifies-the-winning-plan-across-overlaps-and-gaps
  (let [shores (assoc estuaries :id 1 :chapter-name "Rocky shores"
                 :first-page 7 :last-page 26)
        plans [estuaries shores]
        label #(fc/pace-context (fc/pick-for-page plans %) % (count plans))]
    (is (= "Rocky shores in Coastal Ecology, pages 7–26, 2 schedules on this document"
          (label 26)))
    (is (= "Estuaries in Coastal Ecology, pages 25–59, 2 schedules on this document"
          (label 27)))
    (is (= (label 26) (label 6)))
    (is (= "Estuaries in Coastal Ecology, pages 25–59"
          (fc/pace-context estuaries 60 1)))
    (is (= "covers pages 101–end" (fc/pace-context second-half 99 1)))
    (is (nil? (fc/pace-context second-half 101 1)))
    (is (not (fc/covers-page? estuaries 60)))
    (is (fc/covers-page? (assoc estuaries :last-page nil) 60))))

(deftest home-omits-completed-chapters-even-when-schedule-can-reopen-them
  (let [open (fc/document-link estuaries [{:page-number 25}])
        complete (fc/document-link (assoc estuaries :last-page 25)
                   [{:page-number 25 :done? true}])
        due (assoc open :pages-today 2)]
    (is (= [due] (home/scheduled-page-nudges
                   [due (assoc complete :pages-today 1)
                    (assoc open :pages-today 0) (assoc open :pages-today -1)])))))

(deftest chapter-identity-survives-every-schedule-read
  (let [row {:study_schedules/id 4 :study_schedules/root_topic_id 91
             :study_schedules/chapter_name "Estuaries" :topics/doc_title "Coastal Ecology"
             :study_schedules/first_page 25 :study_schedules/last_page 26
             :study_schedules/daily_capacity 30 :study_schedules/start_covered 1
             :study_schedules/target_date (str (java.time.LocalDate/now))}
        pages [{:page-number 25 :done? true} {:page-number 26 :done? false}]
        title "Estuaries in Coastal Ecology, pages 25–26"]
    (with-redefs [db/list-study-schedules (constantly [row])
                  db/list-archived-study-schedules (constantly [(assoc row :study_schedules/archived_at 1)])
                  db/get-study-schedule (constantly row)
                  db/active-study-schedules-for-root (constantly [row])
                  db/get-schedule-pages (fn [_ _ start _]
                                          (if start pages (into [{:page-number 1}] pages)))
                  db/get-anki-deck-config (constantly nil)
                  db/anki-state-cached-at (constantly nil)]
      (let [dashboard (schedule/schedule-summaries 0 1)]
        (doseq [link [(first (schedule/list-schedules 0 1))
                      (first (schedule/list-archived-schedules 0 1))
                      (:document (schedule/forecast 0 1 4))
                      (first dashboard)]]
          (is (= [title 91 26] ((juxt :title :root-topic-id :document-page) link))))
        (is (= [26] (mapv :next-page-number (home/scheduled-page-nudges dashboard))))
        (is (.contains (:tooltip (schedule/root-schedule-pace 0 1 91 27)) title))))))
