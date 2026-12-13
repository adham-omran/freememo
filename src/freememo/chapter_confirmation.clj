(ns freememo.chapter-confirmation
  "Rebuild the preview from the reviewed fields and the server's current book."
  (:require [clojure.string :as str]
            [freememo.chapter-preview :as preview]
            [freememo.input-check :as input]))

(defn- chapter? [{:keys [title start end daily-capacity override deadline first-learn] :as row}]
  (and (map? row)
       (every? #{:title :start :end :daily-capacity :override :deadline :first-learn} (keys row))
       (string? title) (not (str/blank? title)) (<= (count title) input/title-max)
       (= title (input/sanitize-title title))
       (pos-int? start) (pos-int? end)
       (or (nil? daily-capacity) (and (pos-int? daily-capacity) (<= daily-capacity Integer/MAX_VALUE)))
       (or (nil? override) (string? override))
       (or (nil? deadline) (string? deadline)) (or (nil? first-learn) (string? first-learn))))

(defn valid-request? [{:keys [root confirmation-id source-version finish chapters choices reviewed-plans] :as request}]
  (and (map? request)
       (every? #{:root :confirmation-id :source-version :finish :chapters :choices :reviewed-plans} (keys request))
       (pos-int? root) (string? confirmation-id)
       (= confirmation-id (some-> (parse-uuid confirmation-id) str))
       (string? source-version) (not (str/blank? source-version))
       (string? finish) (vector? chapters) (seq chapters) (every? chapter? chapters)
       (or (nil? choices) (and (map? choices) (every? pos-int? (keys choices))
                                (every? #{:keep :archive} (vals choices))))
       (or (nil? reviewed-plans) (vector? reviewed-plans))))

(defn- draft [{:keys [start end daily-capacity] :as row}]
  (assoc row :from (str start) :to (str end) :included? true :capacity (str daily-capacity)))

(defn decide [today {:keys [root source-version covered] :as book} {:keys [finish chapters] :as request}]
  (cond
    (not (valid-request? request)) {:ok false :error "Check chapter names, ranges and capacities."}
    (not (and (= root (:root request)) (= source-version (:source-version request))))
    {:ok false :error "The PDF changed. Refresh the preview."}
    :else
    (let [{:keys [choices reviewed-plans]} request
          {:keys [new skipped unresolved kept archived rows error intersections]}
          (preview/preview book (mapv draft chapters) choices)
          ids (set (concat kept archived))
          plans (filterv #(contains? ids (:id %)) (:plans book))
          by-start (into {} (map (juxt :start identity)) chapters)
          creating (mapv #(by-start (:start %)) new)]
      (cond
        (or error (some :error rows)) {:ok false :error (or error (some :error rows))}
        (or (seq unresolved) (not= ids (set (keys choices)))
            (not= plans (or reviewed-plans [])))
        {:ok false :error "Schedules changed. Refresh the preview and review Keep or Archive."}
        (empty? new) {:ok false :error "Select at least one new chapter."}
        (not (every? #(and (:daily-capacity %) (:deadline %) (:first-learn %)) creating))
        {:ok false :error "Check chapter dates and capacities."}
        :else
        (let [proposal (preview/plan-dates today finish covered new)
              dates (into {} (map (juxt :start #(select-keys % [:deadline :first-learn])))
                      (:chapters proposal))
              revised (mapv #(merge % (dates (:start %))) chapters)]
          (cond
            (not (:valid? proposal)) {:ok false :error "Check the finish date and deadlines."}
            (not= chapters revised)
            {:ok false :error "Review the updated dates before saving." :revised revised}
            :else
            {:ok true :chapters creating :kept kept :archived archived
             :replaced (mapv :id (filter #(and (:exact? %) (= :archive (:choice %))) intersections))
             :skipped (mapv #(by-start (:start %)) skipped)}))))))

(defn replay [user-id request receipt]
  (if (and (= user-id (:user-id receipt)) (= request (:request receipt)))
    (:result receipt)
    {:ok false :error "This confirmation was already used. Refresh the preview."}))

(defn chapter-edit
  "Measure the old and proposed inclusive ranges. Only a changed range
   supplies a new baseline, even if the counts happen to match."
  [saved fields pages measure]
  (let [plan (merge saved fields)
        bounds (juxt :first_page :last_page)
        old (bounds saved)
        new (bounds plan)
        [start end] new
        {:keys [chapter_name daily_capacity target_date]} plan]
    (cond
      (not (and (map? fields)
                (every? #{:chapter_name :first_page :last_page :target_date :daily_capacity} (keys fields))
                daily_capacity
                (chapter? {:title chapter_name :start start :end end :daily-capacity daily_capacity})))
      {:ok false :error "Enter a chapter name, whole page numbers and a positive daily capacity."}

      (not (and (string? target_date) (re-matches #"[0-9]{4}-[0-9]{2}-[0-9]{2}" target_date)
                (try (pos? (.getYear (java.time.LocalDate/parse target_date)))
                     (catch java.time.DateTimeException _ false))))
      {:ok false :error "Choose a valid target date."}

      (not (and (<= start end) (<= end Integer/MAX_VALUE)
                (= (range start (inc end)) (filter #(<= start % end) pages))))
      {:ok false :error "Choose a range of consecutive pages in this PDF."}

      :else
      (let [before (measure old)
            after (if (= old new) before (measure new))]
        (cond-> {:ok true :plan plan :before before :after after}
          (not= old new) (assoc :baseline (select-keys after [:known :covered])))))))

(defn- intersects? [a b]
  (and (<= (or (:start a) 1) (or (:end b) Integer/MAX_VALUE))
       (<= (or (:start b) 1) (or (:end a) Integer/MAX_VALUE))))

(defn reversal
  "Compare plan fields only. Later study belongs to the same schedule."
  [{:keys [created archived other-ranges]} current]
  (let [by-id (into {} (map (juxt :id identity)) current)
        plan (juxt :id :title :start :end :deadline :daily-capacity :theta
               :excluded-pages :archived-at :baseline-at)
        unchanged? #(= (plan %) (plan (by-id (:id %))))
        removing (set (map :id created))
        bounds (juxt :id :start :end)
        existing (set (map bounds other-ranges))]
    (cond
      (or (empty? created) (not-every? unchanged? (concat created archived)))
      {:ok false :error "A schedule changed after this split. No schedules were changed by Undo."}

      (some (fn [row]
              (and (not (:archived-at row)) (not (removing (:id row)))
                   (not (existing (bounds row)))
                   (some #(intersects? row %) archived)))
        current)
      {:ok false :error "Restoring a schedule would overlap a new or changed plan. Check Schedule."}

      :else {:ok true :archive (mapv :id created) :restore (mapv :id archived)})))
