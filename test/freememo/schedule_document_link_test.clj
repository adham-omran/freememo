(ns freememo.schedule-document-link-test
  "Guards Schedule document links and forecasts over the linked pages.

   Three DB-backed properties of `db/get-study-schedule`, the single reader
   behind `schedule/forecast`, and one source-text property of the href.

   The joined title arrives under `:topics/doc_title` and NOT `:doc_title` —
   next.jdbc qualifies an aliased column by the table it was selected FROM, and
   reading the bare key returns nil that renders as 'Untitled' with nothing in
   any log. A schedule over a staged-for-deletion document reads as absent,
   which is the condition `db/schedules-where` applies to both lists; before
   that filter the detail pane rendered a forecast for a document the user had
   deleted, and gave that pane a link pointing at it.

   The href test reads both files as TEXT and never requires
   `freememo.schedule-page`. Loading that namespace pulls Electric's CLJ
   expander, which needs more stack than a test JVM has — `dev/load-app-
   namespaces!` exists for exactly that. `account_transfer_format_test` reads
   `db.clj` as text for the same class of reason.

   The DB tests SKIP rather than fail when no Postgres is reachable, matching
   `fsrs_integration_test`. Run them with the dev database up."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.fsrs :as fsrs]
            [freememo.schedule :as schedule]
            [freememo.schedule-fsrs :as sf]
            [freememo.db :as db]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(defn- new-user! []
  (let [tag (str "sched-read-" (System/nanoTime))]
    (:id (jdbc/execute-one! db/ds
           ["INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
            tag (str tag "@example.test")]
           {:builder-fn rs/as-unqualified-maps}))))

(defn- new-root! [uid title]
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO topics (user_id, title, kind) VALUES (?, ?, 'pdf') RETURNING id"
          uid title]
         {:builder-fn rs/as-unqualified-maps})))

(defn- new-schedule! [uid root-id]
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO study_schedules (user_id, root_topic_id, target_date)
           VALUES (?, ?, CURRENT_DATE + 30) RETURNING id"
          uid root-id]
         {:builder-fn rs/as-unqualified-maps})))

(defn- stage! [uid root-id]
  ;; The column, not `stage-topic-for-deletion!`: that fn hard-deletes cards and
  ;; frees usage bytes, and the read under test looks at one column. The undo
  ;; entry is real because `topics.staged_delete_id` FKs into `undo_log`.
  (let [entry (:id (jdbc/execute-one! db/ds
                     ["INSERT INTO undo_log (user_id, action_type, entity_type,
                                             entity_refs, snapshot)
                       VALUES (?, 'delete-document', 'document', '{}'::jsonb, '{}'::jsonb)
                       RETURNING id" uid]
                     {:builder-fn rs/as-unqualified-maps}))]
    (jdbc/execute-one! db/ds
      ["UPDATE topics SET staged_delete_id = ? WHERE id = ?" entry root-id])))

(defn- drop-user! [uid]
  (jdbc/execute-one! db/ds ["DELETE FROM users WHERE id = ?" uid]))

(deftest get-study-schedule-joins-the-document-title
  (if-not (db-up?)
    (println "SKIP get-study-schedule-joins-the-document-title — no database")
    (let [uid (new-user!)]
      (try
        (let [root (new-root! uid "Compilers: principles, techniques, and tools")
              sid (new-schedule! uid root)
              row (db/get-study-schedule uid sid)]
          (testing "the title arrives under the table-qualified key"
            (is (= "Compilers: principles, techniques, and tools"
                  (:topics/doc_title row)))
            (is (nil? (:doc_title row))
              "a bare :doc_title must stay nil — reading it renders 'Untitled'"))
          (testing "the schedule's own columns survive the join"
            (is (= sid (:study_schedules/id row)))
            (is (= root (:study_schedules/root_topic_id row)))
            (is (= [] (:study_schedules/excluded_pages row))
              "schedule-row->map still unwraps the array column")))
        (finally (drop-user! uid))))))

(deftest get-study-schedule-hides-a-staged-document
  (if-not (db-up?)
    (println "SKIP get-study-schedule-hides-a-staged-document — no database")
    (let [uid (new-user!)]
      (try
        (let [root (new-root! uid "Staged book")
              sid (new-schedule! uid root)]
          (is (some? (db/get-study-schedule uid sid))
            "readable while the document is live")
          (stage! uid root)
          (is (nil? (db/get-study-schedule uid sid))
            "absent once the document is staged — the same condition both lists apply"))
        (finally (drop-user! uid))))))

(deftest a-schedule-with-a-chapter-name-is-editable
  ;; The old split made these. They stay as ordinary schedules, so the edit
  ;; rule that skipped a row with a chapter name is gone.
  (if-not (db-up?)
    (println "SKIP a-schedule-with-a-chapter-name-is-editable — no database")
    (let [uid (new-user!)]
      (try
        (let [root (new-root! uid "Coastal Ecology")
              sid (new-schedule! uid root)]
          (jdbc/execute-one! db/ds
            ["UPDATE study_schedules SET chapter_name = 'Estuaries', first_page = 2, last_page = 5
               WHERE id = ?" sid])
          (is (:ok (schedule/update-schedule! uid sid {:daily_capacity 33 :last_page 6})))
          (let [row (db/get-study-schedule uid sid)]
            (is (= 33 (:study_schedules/daily_capacity row)))
            (is (= 6 (:study_schedules/last_page row)))
            (is (= "Estuaries" (:study_schedules/chapter_name row)))))
        (finally (drop-user! uid))))))

(deftest get-study-schedule-refuses-another-users-schedule
  (if-not (db-up?)
    (println "SKIP get-study-schedule-refuses-another-users-schedule — no database")
    (let [owner (new-user!)
          other (new-user!)]
      (try
        (let [sid (new-schedule! owner (new-root! owner "Owned book"))]
          (is (some? (db/get-study-schedule owner sid)))
          (is (nil? (db/get-study-schedule other sid))
            "the id comes from a URL, so ownership is checked here"))
        (finally (drop-user! owner) (drop-user! other))))))

;; --- the href agrees with the router (source text, no database) -----------

(defn- source [path] (slurp (io/file path)))

(deftest document-path-segments-match-the-router
  ;; `schedule-page/document-path` renders a URL string because an href needs
  ;; one, and `main/nav->route` builds the router's route form for the same
  ;; destination. Nothing links the two, so a renamed segment breaks the href
  ;; while the intercepted click keeps working — the defect would surface only
  ;; on a modifier-click, the path least often exercised.
  (let [page (source "src/freememo/schedule_page.cljc")
        main (source "src/freememo/main.cljc")
        literal (second (re-find #"\(defn document-path \[root-topic-id\]\s*\(str \"([^\"]+)\"" page))]
    (testing "document-path is still one string literal plus the id"
      (is (some? literal) "the fn's shape changed — reread it before trusting this test"))
    (let [segments (remove str/blank? (str/split literal #"/"))]
      (is (= ["viewer" "topic"] segments)
        "the href's segments")
      (testing "the router builds the same two segments for a bare topic"
        (is (str/includes? main
              (str "(list '" (first segments) " '" (second segments) " (:topic-id nav-map))"))
          "main/nav->route no longer builds this path — the href is now wrong")))))

(defn- cache-reviews! [uid card-notes]
  (let [config {:fsrsParams6 fsrs/default-parameters}
        review-ms (- (System/currentTimeMillis) (* 3 86400000))
        result (schedule/ingest-acquisition! uid
                 {:status :ok :deck "Book" :deck-config config
                  :fingerprint (sf/config-fingerprint config)
                  :infos (mapv (fn [[card note]]
                                 {:cardId card :note note :deckName "Book"
                                  :interval 1 :type 2}) card-notes)
                  :revlog (into {} (for [card (keys card-notes)]
                                     [card [{:id (+ review-ms card) :ease 3}]]))})]
    (is (= (count card-notes) (:stored result)) (pr-str result))))

(deftest disjoint-page-plans-use-only-their-own-cached-reviews
  (if-not (db-up?)
    (println "SKIP disjoint-page-plans-use-only-their-own-cached-reviews — no database")
    (let [uid (new-user!)]
      (try
        (let [root (new-root! uid "Unscanned book")
              attrs {:root-topic-id root :daily-capacity 1
                     :target-date (str (.plusDays (java.time.LocalDate/now) 5))}
              left (assoc attrs :last-page 3 :excluded-pages [2])
              right (assoc attrs :first-page 4)
              create! (fn [plan] (schedule/create-schedule! uid plan))
              forecast (fn [plan] (schedule/forecast 0 uid (:id plan)))]
          (doseq [n [1 2 3 4]]
            (let [page (:id (jdbc/execute-one! db/ds
                              ["INSERT INTO topics (user_id, parent_id, kind, title, page_number, status)
                                VALUES (?, ?, 'page', ?, ?, ?) RETURNING id"
                               uid root (str n) n (if (< n 3) "done" "active")]
                              {:builder-fn rs/as-unqualified-maps}))]
              (when (#{2 4} n)
                (jdbc/execute-one! db/ds
                  ["INSERT INTO flashcards (topic_id, root_topic_id, kind, question, answer, anki_note_id)
                    VALUES (?, ?, 'basic', 'Q', 'A', ?)" page root (+ 100 n)]))))
          (let [second-plan (create! right)
                offline (forecast second-plan)]
            (is (= :no-config (:status offline)))
            (is (= 1 (:cumulative (last (:plan offline)))))
            (cache-reviews! uid {2 102 4 104})
            (let [first-plan (create! left)
                  cardless (forecast first-plan)]
              (is (= :no-cards (:status cardless)))
              (is (= 2 (:start-covered first-plan) (:start-known first-plan)))
              (is (= 1 (:cumulative (last (:plan cardless)))))
              (jdbc/execute-one! db/ds
                ["INSERT INTO flashcards (topic_id, root_topic_id, kind, question, answer, anki_note_id)
                  SELECT id, parent_id, 'basic', 'Q', 'A', 101 FROM topics
                  WHERE parent_id = ? AND page_number = 1" root])
              (cache-reviews! uid {1 101})
              (let [before (forecast first-plan)
                    sibling (forecast second-plan)]
                (is (= :ok (:status before) (:status sibling)))
                (is (= {:total 3 :covered 2 :known 1}
                      (select-keys (:progress before) [:total :covered :known])))
                (is (= (:progress before) (schedule/range-progress uid left)))
                (cache-reviews! uid {5 104 6 104})
                (is (not= (:daily-load sibling) (:daily-load (forecast second-plan))))
                ;; The cache timestamp is shared by the account.
                (is (= (dissoc before :cached-at) (dissoc (forecast first-plan) :cached-at)))
                (is (= 2.0 (:reviews-today (schedule/combined-today-load 0 uid))))))))
        (finally (drop-user! uid))))))
