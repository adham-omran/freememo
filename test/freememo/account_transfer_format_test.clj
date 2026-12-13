(ns freememo.account-transfer-format-test
  "The archive format's contracts, and the schema-drift guard behind them.

   plans/user-data-export-import.md §5.1, §5.2. `every-table-has-a-disposition`
   is the test that matters most: a table added to `db.clj` with no entry in
   `entity-tables` or `excluded-tables` is user data silently absent from every
   export, and nothing else in the codebase would say so."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.account-transfer-format :as fmt]))

;; ── Manifest (§5.1.2, §5.1.3) ──────────────────────────────────────

(def ^:private valid-manifest
  {:format-version fmt/format-version
   :export-id "9f0c1f8e-0000-4000-8000-000000000000"
   :exported-at "2026-08-04T12:00:00Z"
   :source-instance "https://freememo.net"
   :counts {:topics 3}
   :tiers #{:video}})

(deftest validate-manifest-accepts-a-complete-manifest
  (is (= {:ok true} (fmt/validate-manifest valid-manifest))))

(deftest validate-manifest-names-every-missing-key
  (testing "one missing key appears in the message"
    (let [r (fmt/validate-manifest (dissoc valid-manifest :export-id))]
      (is (false? (:ok r)))
      (is (str/includes? (:error r) ":export-id"))))
  (testing "several missing keys all appear"
    (let [r (fmt/validate-manifest (dissoc valid-manifest :counts :tiers))]
      (is (false? (:ok r)))
      (is (str/includes? (:error r) ":counts"))
      (is (str/includes? (:error r) ":tiers")))))

(deftest validate-manifest-refuses-an-unsupported-version
  (let [r (fmt/validate-manifest (assoc valid-manifest :format-version 999))]
    (is (false? (:ok r)))
    (is (str/includes? (:error r) "999")
      "the message must name the version found, so the user knows which build wrote it")))

(deftest validate-manifest-never-throws-on-junk
  (doseq [junk [nil "manifest" 7 [] #{}]]
    (let [r (fmt/validate-manifest junk)]
      (is (false? (:ok r)) (str "junk input: " (pr-str junk)))
      (is (string? (:error r))))))

(deftest the-version-this-build-writes-is-a-version-it-reads
  ;; An export this build cannot re-import is a release blocker, and the two
  ;; constants live far enough apart to drift.
  (is (contains? fmt/supported-versions fmt/format-version)))

;; ── Entity order (§5.2.1) ──────────────────────────────────────────

(deftest entity-tables-is-a-set-of-53-in-a-fixed-order
  (is (= 53 (count fmt/entity-tables)))
  (is (= 53 (count (set fmt/entity-tables))) "no table may appear twice"))

(defn- before?
  "Whether `a` precedes `b` in `entity-tables`. Pre: both are members."
  [a b]
  (< (.indexOf ^java.util.List fmt/entity-tables a)
    (.indexOf ^java.util.List fmt/entity-tables b)))

(deftest entity-order-satisfies-every-foreign-key
  (testing "a referenced table precedes its referrer"
    (doseq [[referrer referenced]
            [[:topics :sources]
             ;; poem_packages.topic_id is NOT NULL and UNIQUE, so its row cannot
             ;; be inserted before the poem topic it belongs to.
             [:poem_packages :topics]
             [:neoreader_highlights :topics]
             [:topic_files :topics]
             [:topic_videos :topics]
             [:topic_code :topics]
             [:topic_youtube :topics]
             [:repo_selections :topics]
             [:video_transcripts :topics]
             [:video_segments :topics]
             [:topic_pins :topics]
             [:reading_positions :topics]
             [:topic_pins :media]
             [:occlusion_groups :media]
             [:score_groups :media]
             [:flashcards :topics]
             [:flashcards :occlusion_groups]
             [:flashcards :score_groups]
             [:card_schedules :flashcards]
             [:card_versions :topics]
             [:topic_versions :topics]
             [:topic_repetitions :topics]
             [:study_schedules :topics]
             [:curriculum_blocks :curricula]
             [:curriculum_materials :curriculum_blocks]
             [:curriculum_materials :topics]
             [:curriculum_exam_forms :curriculum_blocks]
             [:curriculum_exam_forms :curriculum_materials]
             [:curriculum_exam_sittings :curriculum_exam_forms]
             [:curriculum_grade_revisions :curriculum_exam_sittings]
             [:curriculum_unlock_overrides :curricula]
             [:curriculum_unlock_overrides :curriculum_blocks]
             [:assistant_chats :topics]
             [:assistant_messages :assistant_chats]
             [:assistant_runs :assistant_chats]
             [:assistant_runs :assistant_messages]
             [:assistant_runs :question_maps]
             [:assistant_checkpoints :assistant_chats]
             [:assistant_checkpoints :assistant_runs]
             [:assistant_checkpoints :assistant_messages]
             [:assistant_evidence :assistant_runs]
             [:assistant_message_images :assistant_messages]
             [:assistant_message_images :media]
             [:kg_facts :kg_entities]
             [:kg_facts :kg_predicates]
             [:kg_facts :topics]
             [:kg_question_facts :kg_questions]
             [:kg_question_facts :kg_facts]
             ;; Both of its topic columns are NOT NULL: graph_topic_id is the
             ;; document and page_topic_id the page inside it.
             [:kg_page_extractions :topics]
             ;; kg_reviews' CHECK requires exactly one of question_id /
             ;; flashcard_id (db.clj:1006), so it needs both tables present.
             [:kg_reviews :kg_questions]
             [:kg_reviews :flashcards]
             [:question_maps :topics]
             [:question_roots :question_maps]
             [:question_roots :kg_entities]
             [:question_roots :assistant_runs]
             [:question_pins :question_maps]
             [:question_pins :question_roots]
             [:question_pins :topics]
             [:question_pin_tombstones :question_maps]
             [:known_marks :kg_entities]
             [:known_marks :topics]
             [:known_marks :assistant_runs]
             [:flashcard_entities :flashcards]
             [:flashcard_entities :kg_entities]
             [:walkthroughs :topics]
             [:walkthrough_concepts :walkthroughs]
             [:walkthrough_hunks :walkthroughs]
             [:walkthrough_hunks :walkthrough_concepts]
             [:assistant_evidence :walkthroughs]]]
      (is (before? referenced referrer)
        (str (name referrer) " references " (name referenced) " and must follow it"))))
  (testing "settings is last — its keys embed topic ids (§5.4.8)"
    (is (= :settings (last fmt/entity-tables)))))

;; ── Schema drift (§5.2.2) ──────────────────────────────────────────

(defn- tables-created-by-schema-setup
  "Every table schema setup creates, read from its source files.

   Reading the source rather than a live database keeps this test runnable with
   no PostgreSQL. The `\\s*\\(` tail is load-bearing: db.clj:704 mentions the
   same SQL inside a comment, and without it the regex captures a word from
   that sentence."
  []
  (->> (str (slurp "src/freememo/db.clj")
            (slurp "src/freememo/comprehension.clj"))
    (re-seq #"CREATE TABLE IF NOT EXISTS (\w+)\s*\(")
    (map (comp keyword second))
    set))

(deftest every-table-has-a-disposition
  (let [created (tables-created-by-schema-setup)
        accounted (set/union (set fmt/entity-tables) (set (keys fmt/excluded-tables)))]
    (is (seq created) "the regex must find tables — a db.clj refactor can silence it")
    (is (empty? (set/difference created accounted))
      (str "a table exists with no export disposition: "
        (pr-str (set/difference created accounted))
        " — add it to entity-tables or excluded-tables"))
    (is (empty? (set/difference accounted created))
      (str "a table is listed but no longer exists: "
        (pr-str (set/difference accounted created))))))

(deftest sync-classes-cover-every-table
  (let [created (tables-created-by-schema-setup)
        classed (set (keys fmt/sync-classes))]
    (is (empty? (set/difference created classed))
      (str "a table has no sync class: " (pr-str (set/difference created classed))
        " — add it to fmt/sync-classes (plans/electron-local-db-sync.md §1.6)"))
    (is (empty? (set/difference classed created))
      (str "a sync class names a table that does not exist: "
        (pr-str (set/difference classed created))))
    (doseq [table fmt/entity-tables]
      (is (<= 1 (fmt/sync-classes table) 5)
        (str (name table) " is exported, so it must sync with a class from 1 to 5")))
    (is (every? #{1 2 3 4 5 6 7} (vals fmt/sync-classes)))))

(deftest exported-and-excluded-are-disjoint
  (is (empty? (set/intersection (set fmt/entity-tables) (set (keys fmt/excluded-tables))))))

(deftest every-exclusion-states-a-reason
  (doseq [[table reason] fmt/excluded-tables]
    (is (and (string? reason) (seq reason))
      (str (name table) " must say why it is excluded"))))

;; ── Export scope coverage ──────────────────────────────────────────

(deftest every-exported-table-has-a-scope
  (let [tables (set fmt/entity-tables)
        scoped (set (keys fmt/entity-scopes))]
    (is (empty? (set/difference tables scoped))
      (str "an exported table has no scope: " (pr-str (set/difference tables scoped))
        " — account-export/scope-of throws on it, which crashes the WebSocket on"
        " every Settings page load and fails every account export"))
    (is (empty? (set/difference scoped tables))
      (str "a scope names a table that is not exported: "
        (pr-str (set/difference scoped tables))))))

(deftest every-scope-declares-its-placeholder-count
  (doseq [[table {:keys [where params order]}] fmt/entity-scopes]
    (testing (name table)
      (is (= params (count (re-seq #"\?" where)))
        ":params must equal the number of ? placeholders — count-query binds the
         user id that many times, and a mismatch fails at request time")
      (is (and (string? order) (seq order))
        ":order must be non-empty — two exports of unchanged data must agree"))))

;; ── Entity paths (§5.1.4) ──────────────────────────────────────────

(deftest entity-path-round-trips-every-table
  (doseq [table fmt/entity-tables]
    (is (= table (fmt/table-of-entity-path (fmt/entity-path table))))))

(deftest entity-path-throws-on-a-table-it-does-not-export
  (is (thrown? clojure.lang.ExceptionInfo (fmt/entity-path :users)))
  (is (thrown? clojure.lang.ExceptionInfo (fmt/entity-path :nonesuch))))

(deftest table-of-entity-path-is-nil-for-anything-else
  (doseq [path [nil "" "manifest.edn" "entities/" "entities/users.ndjson"
                "entities/topics.edn" "topics.ndjson" "blobs/media/1"
                "entities/../secrets.ndjson"]]
    (is (nil? (fmt/table-of-entity-path path)) (str "path: " (pr-str path)))))

;; ── Blob paths (§5.1.5) ────────────────────────────────────────────

(deftest blob-path-round-trips-every-kind
  (testing "topic_files carries a role"
    (is (= {:kind :topic_files :source-id 42 :role "main"}
          (fmt/parse-blob-path (fmt/blob-path :topic_files 42 "main"))))
    (is (= {:kind :topic_files :source-id 42 :role "audio"}
          (fmt/parse-blob-path (fmt/blob-path :topic_files 42 "audio")))))
  (testing "media and topic_videos carry none"
    (is (= {:kind :media :source-id 7 :role nil}
          (fmt/parse-blob-path (fmt/blob-path :media 7 nil))))
    (is (= {:kind :topic_videos :source-id 7 :role nil}
          (fmt/parse-blob-path (fmt/blob-path :topic_videos 7 nil))))))

(deftest one-topic-can-own-two-topic-file-blobs
  ;; A score topic holds role='main' and role='audio' (db.clj:255-262). The path
  ;; must separate them, or an export overwrites one with the other.
  (is (not= (fmt/blob-path :topic_files 42 "main")
        (fmt/blob-path :topic_files 42 "audio"))))

(deftest blob-path-throws-on-a-value-it-cannot-round-trip
  (testing "unknown kind"
    (is (thrown? clojure.lang.ExceptionInfo (fmt/blob-path :flashcards 1 nil))))
  (testing "source id must be a positive integer"
    (doseq [bad [0 -1 nil "1" 1.5]]
      (is (thrown? clojure.lang.ExceptionInfo (fmt/blob-path :media bad nil))
        (str "source id: " (pr-str bad)))))
  (testing "a role that would escape the blob directory or parse back wrongly"
    (doseq [bad ["../../etc/passwd" "main/extra" "MAIN" "with.dot" "" nil]]
      (is (thrown? clojure.lang.ExceptionInfo (fmt/blob-path :topic_files 1 bad))
        (str "role: " (pr-str bad)))))
  (testing "a role on a kind that has none"
    (is (thrown? clojure.lang.ExceptionInfo (fmt/blob-path :media 1 "main")))
    (is (thrown? clojure.lang.ExceptionInfo (fmt/blob-path :topic_videos 1 "main")))))

(deftest parse-blob-path-is-nil-for-anything-else
  (doseq [path [nil "" "blobs/" "blobs/media" "blobs/media/0" "blobs/media/-1"
                "blobs/media/abc" "blobs/users/1" "blobs/media/1/extra"
                "blobs/topic_files/1" "blobs/topic_files/1.MAIN"
                "blobs/topic_files/0.main" "entities/topics.ndjson"
                "blobs/../manifest.edn"]]
    (is (nil? (fmt/parse-blob-path path)) (str "path: " (pr-str path)))))

;; ── Sync owner paths ───────────────────────────────────────────────

(deftest every-synced-table-has-an-owner-path
  ;; `sync-schema/install!` asserts this at boot, against a live database.
  ;; This test says it with none, so a new synced table fails here first.
  (let [owner-paths @(requiring-resolve 'freememo.sync-schema/owner-paths)]
    (doseq [table fmt/synced-tables]
      (is (contains? owner-paths table)
        (str (name table) " is synced, so sync-schema/owner-paths needs an entry")))
    (is (= [["message_id" :assistant_messages]] (owner-paths :assistant_message_images)))))

(deftest attached-image-rows-remap-their-message-and-media
  (let [fk-columns @(requiring-resolve 'freememo.account-import/fk-columns)
        required @(requiring-resolve 'freememo.account-import/required-fk-columns)]
    (is (= {:message_id :assistant_messages :media_id :media}
          (fk-columns :assistant_message_images)))
    (is (= #{:message_id :media_id} (required :assistant_message_images)))))

(def archive-ids
  {:user-id 42
   :maps {:topics {7 101} :study_schedules {8 202}
          :source-user-id 3
          :schedule-sources {7 {:user_id 3 :kind "pdf"}}}})

(def chapter
  {:id 7 :user_id 3 :root_topic_id 7 :chapter_name "Tides"
   :first_page 4 :last_page 9 :daily_capacity 15 :target_date "2027-01-15"
   :start_known 2 :start_covered 3 :covered_baseline_at "2026-12-01T10:00:00Z"
   :archived_at "2026-12-10T00:00:00Z" :chapter_priority 17
   :chapter_interval_days 8 :chapter_a_factor 2.0
   :chapter_next_review_at "2026-12-17T12:00:00"
   :chapter_last_review_at "2026-12-09T12:00:00"
   :chapter_history "[{\"event_type\":\"advance\",\"interval_days_before\":4}]"})

(deftest chapter-history-follows-the-new-schedule-even-when-topic-and-schedule-ids-collide
  (let [remap (requiring-resolve 'freememo.account-import/remap-schedule)]
    (is (= {:row (-> chapter (dissoc :id) (assoc :user_id 42 :root_topic_id 101))}
          (remap chapter archive-ids)))))

(deftest schedules-cannot-claim-another-owners-document-or-a-missing-source
  (let [remap (requiring-resolve 'freememo.account-import/remap-schedule)]
    (doseq [[row ids] [[(assoc chapter :user_id 9) archive-ids]
                       [chapter (assoc-in archive-ids [:maps :schedule-sources 7 :user_id] 9)]
                       [chapter (assoc-in archive-ids [:maps :source-user-id] 9)]
                       [chapter (assoc-in archive-ids [:maps :schedule-sources 7 :kind] "basic")]
                       [chapter (assoc-in archive-ids [:maps :topics] {})]
                       [(dissoc chapter :root_topic_id) archive-ids]]]
      (is (string? (:drop (remap row ids)))))))

(deftest legacy-ranges-stay-ordinary-and-have-no-orphan-history
  (let [remap (requiring-resolve 'freememo.account-import/remap-schedule)
        legacy {:id 7 :user_id 3 :root_topic_id 7 :first_page 4 :last_page nil
                :target_date "2026-12-31"}
        ids (update archive-ids :maps dissoc :source-user-id)]
    (is (= {:row {:user_id 42 :root_topic_id 101 :first_page 4 :last_page nil
                  :target_date "2026-12-31"}}
          (remap legacy ids)))
    (is (:drop (remap (dissoc chapter :chapter_name) ids)))))

(deftest only-durable-chapter-data-travels
  (is (= "entities/study_schedules.ndjson" (fmt/entity-path :study_schedules)))
  (is (empty? (:drop-keys (fmt/entity-scopes :study_schedules))))
  (doseq [local [:learn_session_queues :chapter_confirmations :undo_log]]
    (is (seq (fmt/excluded-tables local)))
    (is (thrown? clojure.lang.ExceptionInfo (fmt/entity-path local)))))

(deftest chapter-events-cannot-bring-foreign-ids-or-duplicate-a-plan
  (let [remap (requiring-resolve 'freememo.account-import/remap-schedule)]
    (doseq [history ["[{\"event_type\":\"advance\",\"schedule_id\":8}]" "[{\"event_type\":\"postpone\",\"topic_id\":7}]" "invalid"]]
      (is (:drop (remap (assoc chapter :chapter_history history) archive-ids))))
    (is (:drop (remap chapter (assoc-in archive-ids [:maps :study_schedules 7] 203))))))
