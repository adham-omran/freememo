(ns freememo.chapter-store
  "Schedule's PDF inventory and atomic chapter confirmation."
  (:require [clojure.edn :as edn]
            [freememo.chapter-confirmation :as confirmation]
            [freememo.db :as db]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(def ^:private opts {:builder-fn rs/as-unqualified-maps})

(defn- preview-plan
  [{:study_schedules/keys [id root_topic_id first_page last_page target_date chapter_name
                           daily_capacity theta excluded_pages]}]
  {:id id :root root_topic_id :start first_page :end last_page
   :open-ended? (nil? last_page) :deadline target_date :title chapter_name
   :daily-capacity daily_capacity :theta (some-> theta double) :excluded-pages excluded_pages
   :repetitions? (some? chapter_name)})

(def ^:private available-source
  " FROM topics t JOIN topic_files f ON f.topic_id=t.id AND f.role='main'
    WHERE t.id=? AND t.user_id=? AND t.kind='pdf' AND t.parent_id IS NULL
      AND t.status IS DISTINCT FROM 'hidden' AND NOT t.dismissed
      AND t.staged_delete_id IS NULL AND octet_length(f.file_data)>0")

(defn source-status [user-id root]
  (cond
    (not (jdbc/execute-one! db/ds [(str "SELECT 1" available-source) root user-id])) :unavailable
    (zero? (db/count-pages root)) :empty
    :else :available))

(defn- source [conn user-id root lock?]
  (jdbc/execute-one! conn
    [(str "SELECT t.title, coalesce(t.priority,50) AS priority,
                  encode(sha256(f.file_data),'hex') AS digest"
       available-source
       (when lock? " FOR UPDATE OF t,f"))
     root user-id] opts))

(defn- book [user-id root {:keys [digest title]}]
  (let [inventory (db/get-schedule-pages user-id root nil nil)
        pages (into #{} (map :page-number) inventory)
        ;; Completion changes dates, not source identity. Include page replacements
        ;; and renumbering even when the PDF's byte length and page count agree.
        ids (mapv (juxt :page-number :page-id) inventory)
        hash (.digest (java.security.MessageDigest/getInstance "SHA-256")
               (.getBytes (pr-str ids) "UTF-8"))]
    (if (and (every? pos-int? pages) (= (count pages) (count inventory)))
      {:root root :title title :version (count inventory) :pdf-digest digest
       :source-version (str digest "-" (format "%064x" (BigInteger. 1 hash)))
       :pages pages :total (reduce max 0 pages)
       :covered (into #{} (comp (filter :done?) (map :page-number)) inventory)
       :plans (mapv preview-plan (db/active-study-schedules-for-root user-id root))}
      {:error "Check the PDF page inventory."})))

(defn inventory [user-id root]
  (if-let [pdf (source db/ds user-id root false)]
    (book user-id root pdf)
    {:error "This PDF is unavailable."}))

(defn state [user-id id]
  (when-let [row (db/get-study-schedule user-id id)]
    (when (:study_schedules/chapter_name row)
      (cond->
        {:item [:chapter id]
         :priority (:study_schedules/chapter_priority row)
         :interval-days (:study_schedules/chapter_interval_days row)
         :a-factor (:study_schedules/chapter_a_factor row)
         :due (some-> (:study_schedules/chapter_next_review_at row) .toLocalDateTime .toLocalDate str)
         :last-review (:study_schedules/chapter_last_review_at row)}
        (:study_schedules/archived_at row) (assoc :paused? true)))))

(defn- insert! [tx user-id root priority progress
               {:keys [start end title deadline daily-capacity first-learn]}]
  (let [{:keys [known covered]} (progress user-id {:root-topic-id root :first-page start
                                                  :last-page end :daily-capacity daily-capacity})]
    (:id (jdbc/execute-one! tx
           ["INSERT INTO study_schedules
               (user_id,root_topic_id,chapter_name,first_page,last_page,target_date,
                daily_capacity,start_known,start_covered,covered_baseline_at,
                chapter_priority,chapter_interval_days,chapter_a_factor,chapter_next_review_at)
             VALUES (?,?,?,?,?,?::date,?,?,?,now(),?,1.0,2.0,?::date) RETURNING id"
            user-id root title start end deadline daily-capacity known covered priority first-learn]
           opts))))

(defn- archive! [tx user-id root id]
  ;; The schedule owns its Learn state. archived_at pauses it in place,
  ;; leaving the due date and all review history attached to the same ID.
  (when-not (jdbc/execute-one! tx
              ["UPDATE study_schedules SET archived_at=now()
                WHERE id=? AND user_id=? AND root_topic_id=? AND archived_at IS NULL
                RETURNING id" id user-id root] opts)
    (throw (ex-info "Schedule is no longer active" {:id id}))))

(defn- locked-plans [tx user-id root]
  ;; Keep a stable representation through the undo log's JSONB round trip.
  ;; No review state or history goes into the guard.
  (jdbc/execute! tx
    ["SELECT id, chapter_name AS title, first_page AS start, last_page AS \"end\",
             target_date::text AS deadline, daily_capacity AS \"daily-capacity\",
             theta::text AS theta, excluded_pages::text AS \"excluded-pages\",
             extract(epoch FROM covered_baseline_at)::text AS \"baseline-at\",
             extract(epoch FROM archived_at)::text AS \"archived-at\"
        FROM study_schedules WHERE user_id=? AND root_topic_id=? ORDER BY id FOR UPDATE"
     user-id root] opts))

(defn- undo-snapshot [tx user-id {:keys [root source-version]} ids archived]
  (let [plans (locked-plans tx user-id root)
        by-id (into {} (map (juxt :id identity)) plans)
        created? (set ids)]
    {:source-topic-id root :source-version source-version
     :created (mapv by-id ids) :archived (mapv by-id archived)
     :other-ranges (when (seq archived)
                     (mapv #(select-keys % [:id :start :end])
                       (remove #(or (:archived-at %) (created? (:id %))) plans)))}))

(defn- save! [tx user-id {:keys [root confirmation-id] :as request} pdf
              {:keys [chapters archived] :as decision} progress]
  (doseq [id archived] (archive! tx user-id root id))
  (let [ids (mapv #(insert! tx user-id root (:priority pdf) progress %) chapters)
        undo-id (db/insert-undo-entry-raw! tx user-id "split-chapters" "document" (into ids archived)
                  (undo-snapshot tx user-id request ids archived))
        result (assoc (dissoc decision :chapters) :created ids :undo-id undo-id)]
    (jdbc/execute-one! tx
      ["INSERT INTO chapter_confirmations(confirmation_id,user_id,request_edn,result_edn)
        VALUES (?::uuid,?,?,?)" confirmation-id user-id (pr-str request) (pr-str result)])
    result))

(defn- confirm! [tx user-id {:keys [root confirmation-id] :as request} progress]
  ;; Serialize the identity across roots, then different confirmations on one PDF.
  ;; A committed receipt wins before the newly created schedules can conflict.
  (jdbc/execute-one! tx ["SELECT pg_advisory_xact_lock(hashtextextended(?,0))" confirmation-id])
  (if-let [receipt (jdbc/execute-one! tx
                     ["SELECT * FROM chapter_confirmations WHERE confirmation_id=?::uuid"
                      confirmation-id] opts)]
    (confirmation/replay user-id request
      {:user-id (:user_id receipt) :request (edn/read-string (:request_edn receipt))
       :result (edn/read-string (:result_edn receipt))})
    (if-let [pdf (source tx user-id root true)]
      (do
        (jdbc/execute! tx ["SELECT id FROM topics WHERE parent_id=? AND kind='page'
                            ORDER BY id FOR SHARE" root])
        ;; The root FOR UPDATE conflicts with the FK key-share lock on
        ;; ordinary inserts. Lock even archived rows against edits/restores
        ;; before rereading the active set on this same connection.
        (jdbc/execute! tx ["SELECT id FROM study_schedules WHERE root_topic_id=?
                            ORDER BY id FOR UPDATE" root])
        (let [current (book user-id root pdf)
              today (str (java.time.LocalDate/now))
              decision (confirmation/decide today current request)]
          (if (:ok decision)
            (save! tx user-id request pdf decision progress)
            decision)))
      {:ok false :error "This PDF is unavailable."})))

(defn create! [user-id request progress]
  (if (and (pos-int? user-id) (confirmation/valid-request? request))
    (jdbc/with-transaction [tx db/ds]
      (binding [db/*schedule-connection* tx]
        (confirm! tx user-id request progress)))
    {:ok false :error "Check the chapter confirmation."}))

(defn- reverse-plans! [tx user-id root entry-id {:keys [archive restore]}]
  (doseq [id archive] (archive! tx user-id root id))
  (doseq [id restore]
    (when-not (jdbc/execute-one! tx
                ["UPDATE study_schedules SET archived_at=NULL
                  WHERE id=? AND user_id=? AND root_topic_id=? AND archived_at IS NOT NULL
                  RETURNING id" id user-id root] opts)
      (throw (ex-info "Schedule is no longer archived" {:id id}))))
  (when-not (jdbc/execute-one! tx
              ["UPDATE undo_log SET undone_at=now()
                WHERE id=? AND user_id=? AND undone_at IS NULL RETURNING id" entry-id user-id] opts)
    (throw (ex-info "Split no longer available" {:id entry-id})))
  {:ok true})

(defn- undo-available-split! [tx user-id entry-id {:keys [source-topic-id source-version] :as snapshot}]
  (let [root source-topic-id
        pdf (source tx user-id root true)]
    (cond
      (nil? pdf)
      {:ok false :error "This PDF is unavailable. Restore it before undoing the split."}

      (nil? source-version)
      {:ok false :error "This older split lacks the plan details needed for safe undo. Check Schedule."}

      :else
      (do
        (jdbc/execute! tx ["SELECT id FROM topics WHERE parent_id=? AND kind='page'
                            ORDER BY id FOR SHARE" root])
        (let [plans (locked-plans tx user-id root)
              decision (confirmation/reversal snapshot plans)]
          (cond
            (not= source-version (:source-version (book user-id root pdf)))
            {:ok false :error "The PDF or its pages changed. Check Schedule before changing plans."}
            (:ok decision) (reverse-plans! tx user-id root entry-id decision)
            :else decision))))))

(defn undo-batch! [user-id entry-id]
  (jdbc/with-transaction [tx db/ds]
    (binding [db/*schedule-connection* tx]
      (let [{:keys [snapshot undone_at live] :as entry} (db/lock-chapter-undo tx user-id entry-id)]
        (cond
          (nil? entry) {:ok false :error "Split not found."}
          undone_at {:ok true :nothing? true}
          (not live) {:ok false :error "The 12-hour recovery window has ended."}
          :else (undo-available-split! tx user-id entry-id snapshot))))))

(defn- edit-decision [conn user-id id fields progress lock?]
  (if-let [row (db/editable-chapter conn user-id id lock?)]
    (let [{:study_schedules/keys [root_topic_id theta excluded_pages daily_capacity]} row
          saved (select-keys (update-keys row (comp keyword name))
                  [:chapter_name :first_page :last_page :target_date :daily_capacity])]
      (when lock?
        (jdbc/execute! conn ["SELECT id FROM topics WHERE parent_id=? AND kind='page'
                              ORDER BY id FOR SHARE" root_topic_id]))
      (confirmation/chapter-edit saved fields
        (mapv :page-number (db/get-schedule-pages user-id root_topic_id nil nil))
        (fn [[start end]]
          (select-keys (progress user-id {:root-topic-id root_topic_id :first-page start
                                          :last-page end :theta theta :excluded-pages excluded_pages
                                          :daily-capacity daily_capacity})
            [:total :covered :known]))))
    {:ok false :error "This chapter or PDF is unavailable."}))

(defn preview-edit [user-id id fields progress]
  (edit-decision db/ds user-id id fields progress false))

(defn edit! [user-id id fields progress]
  (jdbc/with-transaction [tx db/ds]
    (binding [db/*schedule-connection* tx]
      (let [{:keys [ok plan baseline] :as decision} (edit-decision tx user-id id fields progress true)
            {:keys [chapter_name first_page last_page target_date daily_capacity]} plan]
        (if-not ok
          decision
          (do
            (jdbc/execute-one! tx
              (cond-> [(str "UPDATE study_schedules SET chapter_name=?, first_page=?, last_page=?,
                             target_date=?::date, daily_capacity=?"
                         (when baseline ", start_known=?, start_covered=?, covered_baseline_at=clock_timestamp()")
                         " WHERE user_id=? AND id=?")
                       chapter_name first_page last_page target_date daily_capacity]
                baseline (conj (:known baseline) (:covered baseline))
                true (conj user-id id)))
            {:ok true}))))))
