(ns freememo.chapter-creation-db-test
  (:require [clojure.test :refer [deftest is]]
            [freememo.account-export :as export]
            [freememo.account-import :as account]
            [freememo.archive :as archive]
            [freememo.db :as db]
            [freememo.schedule :as schedule]
            [freememo.undo :as undo]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- one [sql & args]
  (jdbc/execute-one! db/ds (into [sql] args) {:builder-fn rs/as-unqualified-maps}))

(defn- new-user []
  (:id (one "INSERT INTO users(username) VALUES (?) RETURNING id" (str (random-uuid)))))

(defn- with-book [test!]
  (when (try (one "SELECT 1") (catch Exception _ nil))
    (db/setup-schema)
    (let [user (new-user) other (new-user)]
      (try
        (let [root (:id (one "INSERT INTO topics(user_id,kind,title,priority,interval_days,a_factor)
                              VALUES (?,'pdf','Book',17,42,3) RETURNING id" user))
              today (java.time.LocalDate/now)
              finish (str (.plusDays today 2))]
          (one "INSERT INTO topic_files(topic_id,file_data,mime_type) VALUES (?,?,'application/pdf')"
            root (.getBytes "%PDF-a"))
          (one "INSERT INTO topics(user_id,parent_id,kind,title,page_number,status)
                SELECT ?,?,'page','Page',n,CASE WHEN n=1 THEN 'done' ELSE 'active' END
                FROM generate_series(1,4) n" user root)
          (test! user other
            {:root root :source-version (:source-version (schedule/chapter-inventory user root))
             :confirmation-id (str (random-uuid)) :finish finish
             :chapters [{:title "Alpha" :start 1 :end 2 :daily-capacity 30
                         :deadline (str today) :first-learn (str today)}
                        {:title "Beta" :start 3 :end 4 :daily-capacity 20
                         :deadline finish :first-learn (str (.plusDays today 1))}]}))
        (finally
          (one "DELETE FROM topics WHERE user_id=?" user)
          (one "DELETE FROM users WHERE id IN (?,?)" user other))))))

(deftest simultaneous-submissions-create-one-independent-pair
  (with-book
    (fn [user other request]
      (let [start (promise)
            submit #(future @start (schedule/create-chapters! user request))
            a (submit) b (submit)]
        (deliver start true)
        (let [{:keys [ok created undo-id] :as receipt} @a
              [x y] created
              plans (schedule/list-schedules nil user)]
          (is ok)
          (is (= receipt @b (schedule/create-chapters! user request)))
          (is (= created (mapv :id plans)))
          (is (= created (:entity_refs (db/get-undo-entry undo-id))))
          (is (= [["Alpha" 1 2 30] ["Beta" 3 4 20]]
                (mapv (juxt :chapter-name :first-page :last-page :capacity) plans)))
          (is (= (mapv :deadline (:chapters request)) (mapv :target-date plans)))
          (is (= #{1} (:covered (schedule/chapter-inventory user (:root request)))))
          (is (= [1 0] (mapv :start-known plans)))
          (is (= [1 0] (mapv :start-covered plans)))
          (doseq [[id row] (map vector [x y] (:chapters request))]
            (is (= {:item [:chapter id] :priority 17.0 :interval-days 1.0 :a-factor 2.0
                    :due (:first-learn row) :last-review nil}
                  (schedule/chapter-state user id)))
            (is (nil? (schedule/chapter-state other id))))
          (doseq [changed [(assoc request :confirmation-id (str (random-uuid)))
                           (assoc-in request [:chapters 0 :title] "Changed")]]
            (is (false? (:ok (schedule/create-chapters! user changed)))))
          (is (false? (:ok (schedule/create-chapters! other request)))))))))

(deftest recheck-the-source-before-writing
  (with-book
    (fn [user other {:keys [root] :as request}]
      (is (false? (:ok (schedule/create-chapters! other request))))
      (doseq [[status dismissed] [["hidden" false] ["active" true]]]
        (one "UPDATE topics SET status=?,dismissed=? WHERE id=?" status dismissed root)
        (is (:error (schedule/chapter-inventory user root)))
        (is (false? (:ok (schedule/create-chapters! user request))))
        (is (empty? (schedule/list-schedules nil user))))
      (one "UPDATE topics SET status='active',dismissed=false WHERE id=?" root)
      (one "UPDATE topic_files SET file_data=? WHERE topic_id=?" (.getBytes "%PDF-b") root)
      (is (false? (:ok (schedule/create-chapters! user request))))
      (let [updated (assoc request :source-version (:source-version (schedule/chapter-inventory user root)))]
        (db/stage-topic-for-deletion! user root)
        (is (false? (:ok (schedule/create-chapters! user updated)))))
      (is (empty? (filter #(= "split-chapters" (:action_type %)) (db/get-undo-entries user)))))))

(deftest competing-confirmations-cannot-both-win
  (with-book
    (fn [user _ request]
      (let [start (promise)
            submit #(future @start (schedule/create-chapters! user
                                    (assoc request :confirmation-id (str (random-uuid)))))
            a (submit) b (submit)]
        (deliver start true)
        (is (= {true 1 false 1} (frequencies (map :ok [@a @b]))))
        (is (= 2 (count (schedule/list-schedules nil user))))
        (is (= 1 (count (db/get-undo-entries user))))))))

(deftest failure-after-first-insert-rolls-back-the-batch-and-allows-retry
  (with-book
    (fn [user _ request]
      ;; Fail at the JDBC boundary after PostgreSQL has actually returned an ID.
      (let [execute! jdbc/execute-one!
            inserted (atom nil)]
        (with-redefs [jdbc/execute-one!
                      (fn [conn [sql & params :as statement] & options]
                        (let [result (apply execute! conn statement options)]
                          (when (and (= user (first params))
                                  (re-find #"(?i)insert into study_schedules" sql))
                            (reset! inserted (:id result))
                            (throw (java.sql.SQLException. "Lost connection after insert")))
                          result))]
          (is (false? (:ok (schedule/create-chapters! user request)))))
        (is (pos-int? @inserted))
        (is (nil? (schedule/chapter-state user @inserted)))
        (is (empty? (schedule/list-schedules nil user)))
        (is (empty? (db/get-undo-entries user)))
        (is (:ok (schedule/create-chapters! user request)))
        (is (= 2 (count (schedule/list-schedules nil user))))))))

(defn- replacement [user {:keys [root finish] :as request}]
  (let [[a b] (:created (schedule/create-chapters! user request))
        whole (:id (schedule/create-schedule! user {:root-topic-id root :target-date finish}))]
    ;; Both existing chapters have already been studied.
    (one "UPDATE study_schedules SET chapter_interval_days=12, chapter_a_factor=3,
          chapter_last_review_at=now()-interval '1 day' WHERE id IN (?,?)" a b)
    [a b whole
     (-> request
       (assoc :confirmation-id (str (random-uuid))
         :choices {a :keep b :archive whole :archive}
         :reviewed-plans (:plans (schedule/chapter-inventory user root)))
       (assoc-in [:chapters 0 :title] "Different name")
       (assoc-in [:chapters 1 :first-learn] (str (java.time.LocalDate/now))))]))

(defn- active [user] (set (map :id (schedule/list-schedules nil user))))
(defn- archived [user] (set (map :id (schedule/list-archived-schedules nil user))))

(deftest replacement-pauses-only-archived-chapters-and-replays-one-receipt
  (with-book
    (fn [user other request]
      (let [[a b whole submit] (replacement user request)
            kept (schedule/chapter-state user a)
            prior (schedule/chapter-state user b)
            start (promise)
            confirm #(future @start (schedule/create-chapters! user submit))
            first-tab (confirm) second-tab (confirm)]
        (deliver start true)
        (let [{:keys [created undo-id] :as receipt} @first-tab
              fresh (first created)
              undo (db/get-undo-entry undo-id)]
          (is (:ok receipt))
          (is (= receipt @second-tab (schedule/create-chapters! user submit)))
          (is (false? (:ok (schedule/create-chapters! other submit))))
          (is (false? (:ok (schedule/create-chapters! user (assoc-in submit [:choices whole] :keep)))))
          (is (= [a] (:kept receipt)))
          (is (= [1] (mapv :start (:skipped receipt))))
          (is (= [b] (:replaced receipt)))
          (is (= [b whole] (:archived receipt)))
          (is (= 1 (count created)))
          (is (= #{a fresh} (active user)))
          (is (= #{b whole} (archived user)))
          (is (= kept (schedule/chapter-state user a)))
          (is (= (assoc prior :paused? true) (schedule/chapter-state user b)))
          (is (nil? (schedule/chapter-state user whole)))
          (is (some? (:last-review kept)))
          (is (some? (:last-review prior)))
          (is (= {:item [:chapter fresh] :priority 17.0 :interval-days 1.0 :a-factor 2.0
                  :last-review nil :due (str (java.time.LocalDate/now))}
                (schedule/chapter-state user fresh)))
          (is (= #{fresh b whole} (set (:entity_refs undo))))
          (is (= [b whole] (mapv :id (:archived (:snapshot undo)))))
          (is (= 2 (count (db/get-undo-entries user)))))))))

(deftest failure-after-archive-preserves-the-old-plans
  (with-book
    (fn [user _ request]
      (let [[a b whole submit] (replacement user request)
            prior (schedule/chapter-state user b)
            execute! jdbc/execute-one!
            failed (atom false)]
        (with-redefs [jdbc/execute-one!
                      (fn [conn [sql & params :as statement] & options]
                        (let [result (apply execute! conn statement options)]
                          (when (and (some #{b} params)
                                  (re-find #"(?i)UPDATE study_schedules SET archived_at" sql))
                            (reset! failed true)
                            (throw (java.sql.SQLException. "Interrupted after archive")))
                          result))]
          (is (false? (:ok (schedule/create-chapters! user submit)))))
        (is @failed)
        (is (= #{a b whole} (active user)))
        (is (empty? (archived user)))
        (is (= prior (schedule/chapter-state user b)))
        (is (= 1 (count (db/get-undo-entries user))))
        (is (:ok (schedule/create-chapters! user submit)))))))

(deftest another-tab-changes-an-ordinary-plan-before-confirmation
  (with-book
    (fn [user _ request]
      (let [[a b whole submit] (replacement user request)
            changed (schedule/update-schedule! user whole {:daily_capacity 77})]
        (is (:ok changed))
        (is (false? (:ok (schedule/create-chapters! user submit))))
        (is (= #{a b whole} (active user)))
        (is (empty? (archived user)))
        (is (= 1 (count (db/get-undo-entries user))))))))

(deftest competing-replacements-require-fresh-approval-after-the-first-commit
  (with-book
    (fn [user _ request]
      (let [[a b whole submit] (replacement user request)
            start (promise)
            confirm #(future @start (schedule/create-chapters! user
                                      (assoc submit :confirmation-id (str (random-uuid)))))
            x (confirm) y (confirm)]
        (deliver start true)
        (let [results [@x @y]
              fresh (first (mapcat :created results))]
          (is (= {true 1 false 1} (frequencies (map :ok results))))
          (is (= #{a fresh} (active user)))
          (is (= #{b whole} (archived user)))
          (is (= 2 (count (db/get-undo-entries user)))))))))

(deftest learn-freezes-before-split-and-advances-one-chapter-once
  (with-book
    (fn [user other {:keys [root] :as request}]
      (let [old (db/open-learn-session! user nil)
            today (str (java.time.LocalDate/now))
            [a b] (:created (schedule/create-chapters! user
                              (-> request (assoc :finish today)
                                (assoc-in [:chapters 1 :deadline] today)
                                (assoc-in [:chapters 1 :first-learn] today))))
            pdf-state #(select-keys (db/get-topic root)
                         [:topics/priority :topics/status :topics/interval_days :topics/a_factor
                          :topics/next_review_at :topics/last_review_at])
            book (pdf-state)
            history (db/get-topic-history root)
            pages (db/get-schedule-pages user root nil nil)
            [card] (db/insert-flashcards!
                     [{:topic_id (:page-id (second pages)) :root_topic_id root
                       :kind "basic" :question "What is a shore?" :answer "An edge of land."
                       :anki_note_id 71}])
            _ (db/upsert-anki-card-states! user
                [{:anki_card_id 72 :anki_note_id 71 :flashcard_id card
                  :interval_days 14 :reps 3 :config_fingerprint "fixture"}])
            anki (db/get-anki-card-states user [71] "fixture")
            sibling (schedule/chapter-state user b)
            dates (mapv :target-date (schedule/list-schedules nil user))
            shown (db/current-learn-item user [:chapter a])
            fresh (db/open-learn-session! user nil)
            resume #(db/open-learn-session! user {:session-id (:session-id %) :index 0})]
        (is (= [[:topic root]] (mapv :item (:rows (resume old)))))
        (is (= 3 (:due-today (db/get-queue-summary user)) (db/get-learning-queue-count user)))
        (is (= #{[:topic root] [:chapter a] [:chapter b]} (set (map :item (:rows fresh)))))
        (is (= (mapv :item (:rows fresh)) (mapv :item (:rows (db/get-learning-queue-ids user)))))
        (is (= 2 (:page shown)))
        (is (:skipped? (db/advance-chapter! other shown)))
        (is (:changed (db/advance-chapter! user (assoc shown :bounds [1 1]))))
        (is (= [] (db/chapter-history user a)))
        (is (= 2.0 (:interval-days (db/advance-chapter! user shown))))
        (is (:skipped? (db/advance-chapter! user shown)))
        (is (= ["advance"] (mapv :event_type (db/chapter-history user a))))
        (is (= 2.0 (:interval-days (schedule/chapter-state user a))))
        (is (= (remove #(= [:chapter a] (:item %)) (:rows fresh)) (:rows (resume fresh))))
        (is (= [] (db/chapter-history user b)))
        (is (= sibling (schedule/chapter-state user b)))
        (let [second-chapter (db/current-learn-item user [:chapter b])
              first-state (schedule/chapter-state user a)
              first-history (db/chapter-history user a)]
          (is (:skipped? (db/postpone-chapter! other second-chapter 5)))
          (is (:changed (db/postpone-chapter! user (assoc second-chapter :bounds [3 3]) 5)))
          (is (= [] (db/chapter-history user b)))
          (is (= {:postpone-days 5} (db/postpone-chapter! user second-chapter 5)))
          (is (:skipped? (db/postpone-chapter! user second-chapter 5)))
          (is (= ["postpone"] (mapv :event_type (db/chapter-history user b))))
          (is (= (assoc sibling :due (str (.plusDays (java.time.LocalDate/parse today) 5)))
                (schedule/chapter-state user b)))
          (is (= first-state (schedule/chapter-state user a)))
          (is (= first-history (db/chapter-history user a)))
          (is (= [[:topic root]] (mapv :item (:rows (resume fresh))))))
        (is (= dates (mapv :target-date (schedule/list-schedules nil user))))
        (is (= pages (db/get-schedule-pages user root nil nil)))
        (is (= #{72} (set (keys anki))))
        (is (= anki (db/get-anki-card-states user [71] "fixture")))
        (is (= book (pdf-state)))
        (is (= history (db/get-topic-history root)))))))

(deftest archived-and-unavailable-chapters-keep-their-last-review
  (with-book
    (fn [user _ {:keys [root] :as request}]
      (let [[a b] (:created (schedule/create-chapters! user request))
            item [:chapter a]
            current #(db/current-learn-item user item)]
        (is (= 2.0 (:interval-days (db/advance-chapter! user (current)))))
        ;; Move the calendar past both deadlines and finish all pages.
        (one "UPDATE study_schedules SET chapter_next_review_at=CURRENT_DATE-2,
              target_date=CURRENT_DATE-1 WHERE user_id=?" user)
        (one "UPDATE topics SET status='done' WHERE parent_id=?" root)
        (let [state (schedule/chapter-state user a)
              history (db/chapter-history user a)
              sibling (schedule/chapter-state user b)
              book (db/get-topic-history root)
              shown (current)
              session (db/open-learn-session! user nil)
              resume #(db/open-learn-session! user {:session-id (:session-id session) :index 0})
              check! (fn [expected]
                       (is (= (count expected) (db/get-learning-queue-count user)
                             (:due-today (db/get-queue-summary user))))
                       (is (= expected (set (map :item (:rows (db/open-learn-session! user nil))))))
                       (is (= (filter #(expected (:item %)) (:rows session)) (:rows (resume))))
                       (when-not (expected item)
                         (is (nil? (current)))
                         (is (:skipped? (db/advance-chapter! user shown)))
                         (is (:skipped? (db/postpone-chapter! user shown 5))))
                       (is (= history (db/chapter-history user a))))
              both #{item [:chapter b] [:topic root]}]
          (is (= ["advance"] (mapv :event_type history)))
          (check! both)
          (is (:ok (schedule/archive-schedule! user a)))
          (is (= #{b} (active user)))
          (is (= #{a} (archived user)))
          (check! (disj both item))
          (is (= (assoc state :paused? true) (schedule/chapter-state user a)))
          (is (:ok (schedule/restore-schedule! user a)))
          (check! both)
          (is (= book (db/get-topic-history root)))
          (db/dismiss-topic! user root)
          (check! #{})
          (db/undismiss-topic! user root)
          (check! both)
          (one "UPDATE topics SET status='hidden' WHERE id=?" root)
          (check! #{})
          (one "UPDATE topics SET status='active' WHERE id=?" root)
          (let [{:keys [entry-id]} (db/stage-topic-for-deletion! user root)]
            (check! #{})
            (is (empty? (active user)))
            (db/restore-staged-document! user (db/get-undo-entry entry-id)))
          (check! both)
          (is (= #{a b} (active user)))
          (is (= state (schedule/chapter-state user a)))
          (is (= sibling (schedule/chapter-state user b)))
          (is (= shown (current)))
          (db/delete-topic-for-user! user root)
          (is (empty? (active user)))
          (is (empty? (:rows (resume))))
          (is (nil? (schedule/chapter-state user a)))
          (is (:skipped? (db/advance-chapter! user shown))))))))

(deftest editing-a-reviewed-chapter
  (with-book
    (fn [user other {:keys [root finish] :as request}]
      (let [[a b] (:created (schedule/create-chapters! user request))
            edit! #(schedule/update-schedule! user a %)
            plan #(get-in (schedule/forecast nil user a) [:schedule])
            original (:study_schedules/covered_baseline_at (plan))
            sibling (schedule/forecast nil user b)]
        (is (:interval-days (db/advance-chapter! user (db/current-learn-item user [:chapter a]))))
        (let [state (schedule/chapter-state user a)
              history (db/chapter-history user a)]
          (is (false? (:ok (schedule/update-schedule! other a {:chapter_name "Wrong"}))))
          (is (false? (:ok (edit! {:last_page nil}))))
          (is (false? (:ok (edit! {:last_page 5}))))
          (is (:ok (edit! {:chapter_name "Revised" :target_date finish :daily_capacity 42})))
          (is (= original (:study_schedules/covered_baseline_at (plan))))
          (is (:ok (edit! {:first_page 2})))
          (let [row (plan)]
            (is (= ["Revised" 2 2 finish 42 0 0]
                  (mapv row [:study_schedules/chapter_name :study_schedules/first_page
                             :study_schedules/last_page :study_schedules/target_date
                             :study_schedules/daily_capacity :study_schedules/start_known
                             :study_schedules/start_covered])))
            (is (.after (:study_schedules/covered_baseline_at row) original)))
          (is (= state (schedule/chapter-state user a)))
          (is (= history (db/chapter-history user a)))
          (is (= (:schedule sibling) (:schedule (schedule/forecast nil user b))))
          (is (= "Book" (:title (schedule/chapter-inventory user root))))
          (schedule/archive-schedule! user a)
          (is (false? (:ok (edit! {:first_page 1})))))))))

(deftest undo-after-review-is-atomic-and-owned
  (with-book
    (fn [user other request]
      (let [[a b whole submit] (replacement user request)
            original (schedule/chapter-state user b)
            {:keys [created undo-id]} (schedule/create-chapters! user submit)
            fresh (first created)
            states #(mapv (partial schedule/chapter-state user) [a b whole fresh])
            reverse! #(undo/undo-entry! user undo-id)]
        (is (:interval-days (db/advance-chapter! user (db/current-learn-item user [:chapter fresh]))))
        (let [[kept _ _ reviewed :as before] (states)
              history (db/chapter-history user fresh)
              execute! jdbc/execute-one!
              interrupted (atom false)]
          (is (false? (:ok? (undo/undo-entry! other undo-id))))
          (with-redefs [jdbc/execute-one!
                        (fn [conn [sql & params :as statement] & options]
                          (let [result (apply execute! conn statement options)]
                            (when (and (some #{fresh} params)
                                    (re-find #"(?i)UPDATE study_schedules SET archived_at" sql))
                              (reset! interrupted true)
                              (throw (java.sql.SQLException. "Disconnected after archive")))
                            result))]
            (is (false? (:ok? (reverse!)))))
          (is @interrupted)
          (is (= #{a fresh} (active user)))
          (is (= #{b whole} (archived user)))
          (is (= before (states)))
          (is (:ok? (reverse!)))
          (is (:nothing? (reverse!)))
          (is (= #{a b whole} (active user)))
          (is (= #{fresh} (archived user)))
          (is (= [kept original nil (assoc reviewed :paused? true)] (states)))
          (is (= history (db/chapter-history user fresh))))))))

(deftest undo-refuses-a-renamed-chapter
  (with-book
    (fn [user _ request]
      (let [{:keys [created undo-id]} (schedule/create-chapters! user request)]
        (is (:ok (schedule/update-schedule! user (second created) {:chapter_name "Revised"})))
        (is (re-find #"changed" (:error (undo/undo-entry! user undo-id))))
        (is (= (set created) (active user)))
        (is (empty? (archived user)))))))

(deftest concurrent-undo-after-source-restoration
  (with-book
    (fn [user _ {:keys [root] :as request}]
      (let [{:keys [created undo-id]} (schedule/create-chapters! user request)
            {:keys [entry-id]} (db/stage-topic-for-deletion! user root)
            reverse! #(undo/undo-entry! user undo-id)]
        (is (re-find #"unavailable" (:error (reverse!))))
        (db/restore-staged-document! user (db/get-undo-entry entry-id))
        (is (= (set created) (active user)))
        (let [start (promise)
              submit #(future @start (reverse!))
              x (submit) y (submit)]
          (deliver start true)
          (is (every? :ok? [@x @y]))
          (is (= 1 (count (filter :nothing? [@x @y]))))
          (is (empty? (active user)))
          (is (= (set created) (archived user))))))))

(deftest account-archive-resumes-active-and-paused-chapters
  (with-book
    (fn [user target {:keys [root] :as request}]
      (let [[a b] (:created (schedule/create-chapters! user request))
            due! #(one "UPDATE study_schedules SET chapter_next_review_at=CURRENT_DATE-2
                         WHERE user_id=?" user)
            out (java.io.ByteArrayOutputStream.)]
        (due!)
        (is (= 2.0 (:interval-days (db/advance-chapter! user (db/current-learn-item user [:chapter a])))))
        (is (= 5 (:postpone-days (db/postpone-chapter! user (db/current-learn-item user [:chapter b]) 5))))
        ;; Alpha is overdue. Keep Beta's distinct postponed date through restore.
        (one "UPDATE study_schedules SET chapter_next_review_at=CURRENT_DATE-2 WHERE id=?" a)
        (is (:ok (schedule/archive-schedule! user b)))
        (export/write-archive! db/ds user out "https://test")
        (let [dir (archive/extract-to-temp-dir! (.toByteArray out) {:prefix "chapter-transfer"})]
          (try
            (is (:ok (account/import-archive! db/ds target dir nil {})))
            (is (:already-imported? (account/import-archive! db/ds target dir nil {})))
            (let [plans (schedule/list-schedules nil target)
                  paused (schedule/list-archived-schedules nil target)
                  {x :id pdf :root-topic-id} (first plans)
                  y (:id (first paused))
                  shown (db/current-learn-item target [:chapter x])]
              (is (= ["Alpha"] (mapv :chapter-name plans)))
              (is (= ["Beta"] (mapv :chapter-name paused)))
              (is (= [[1 2 30 1 1] [3 4 20 0 0]]
                    (mapv (juxt :first-page :last-page :capacity :start-known :start-covered)
                      (concat plans paused))))
              (is (= (mapv :deadline (:chapters request)) (mapv :target-date (concat plans paused))))
              (is (not= root pdf))
              (is (= pdf (:root-topic-id (first paused)) (:topics/id shown)))
              (is (= 2 (:document-page (first plans)) (:page shown)))
              (is (= (seq (.getBytes "%PDF-a")) (seq (:topic_files/file_data (db/get-topic-file pdf)))))
              (is (= 1 (:chapters (db/get-queue-summary target))))
              (is (nil? (db/current-learn-item target [:chapter y])))
              (doseq [[old new event] [[a x "advance"] [b y "postpone"]]]
                (is (not= old new))
                (is (= (assoc (schedule/chapter-state user old) :item [:chapter new])
                      (schedule/chapter-state target new)))
                (is (= [event] (mapv :event_type (db/chapter-history target new))))
                (is (= (db/chapter-history user old) (db/chapter-history target new))))
              (is (empty? (db/get-undo-entries target)))
              (is (:ok (schedule/restore-schedule! target y)))
              (is (= 1 (:chapters (db/get-queue-summary target))))
              (is (= (assoc (dissoc (schedule/chapter-state user b) :paused?) :item [:chapter y])
                    (schedule/chapter-state target y))))
            (finally
              (doseq [^java.io.File f (reverse (file-seq dir))] (.delete f))
              (one "DELETE FROM topics WHERE user_id=?" target))))))))
