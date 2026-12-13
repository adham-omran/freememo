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
