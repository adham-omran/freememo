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
       (pos-int? daily-capacity) (<= daily-capacity Integer/MAX_VALUE)
       (or (nil? override) (string? override))
       (string? deadline) (string? first-learn)))

(defn valid-request? [{:keys [root confirmation-id source-version finish chapters choices] :as request}]
  (and (map? request)
       (every? #{:root :confirmation-id :source-version :finish :chapters :choices} (keys request))
       (pos-int? root) (string? confirmation-id)
       (= confirmation-id (some-> (parse-uuid confirmation-id) str))
       (string? source-version) (not (str/blank? source-version))
       (string? finish) (vector? chapters) (seq chapters) (every? chapter? chapters)
       (or (nil? choices) (= {} choices))))

(defn- draft [{:keys [start end daily-capacity] :as row}]
  (assoc row :from (str start) :to (str end) :included? true :capacity (str daily-capacity)))

(defn decide [today {:keys [root source-version covered] :as book} {:keys [finish chapters] :as request}]
  (cond
    (not (valid-request? request)) {:ok false :error "Check chapter names, ranges and capacities."}
    (not (and (= root (:root request)) (= source-version (:source-version request))))
    {:ok false :error "The PDF changed. Refresh the preview."}
    :else
    (let [{:keys [new intersections rows error]} (preview/preview book (mapv draft chapters))
          proposal (preview/plan-dates today finish covered new)]
      (cond
        (or error (some :error rows)) {:ok false :error (or error (some :error rows))}
        (seq intersections) {:ok false :error "Schedules overlap. Refresh the preview."}
        (not (:valid? proposal)) {:ok false :error "Check the finish date and deadlines."}
        :else
        (let [revised (mapv #(merge %1 (select-keys %2 [:deadline :first-learn]))
                        chapters (:chapters proposal))]
          (if (= chapters revised)
            {:ok true :chapters revised}
            {:ok false :error "Review the updated dates before saving." :revised revised}))))))

(defn replay [user-id request receipt]
  (if (and (= user-id (:user-id receipt)) (= request (:request receipt)))
    (:result receipt)
    {:ok false :error "This confirmation was already used. Refresh the preview."}))
