(ns freememo.chapter-preview
  "Manual chapter proposals. Keep field text separate from physical page numbers."
  (:require [clojure.string :as str]))

(defn- number-of [s]
  (when (re-matches #"[0-9]+" s) (parse-long s)))

(defn rows [mode text total]
  (let [items (mapv str/trim (str/split text #"," -1))
        first-page (number-of (first items))]
    (into (if (and (= mode :starts) first-page (< 1 first-page (inc total)))
            [{:title "Front matter" :from "1" :to (str (dec first-page)) :included? false}]
            [])
      (map-indexed
        (fn [i item]
          (let [next-item (get items (inc i))
                [from to] (if (= mode :ranges)
                            (map str/trim (str/split item #"[-–]" 2))
                            [item (str (if next-item (some-> next-item number-of dec) total))])]
            {:title (str "Chapter " (inc i)) :included? true
             :from from :to (or to "")}))
        items))))

(defn- check-row [{:keys [total pages]} {:keys [from to title] :as row}]
  (let [start (number-of from)
        end (number-of to)
        error (cond
                (str/blank? title) "Enter a chapter name."
                (not (and start end (<= 1 start total) (<= 1 end total)))
                (str "Enter whole PDF pages from 1 to " total ".")
                (> start end) "The end must be on or after the start."
                :else (when-let [missing (first (remove pages (range start (inc end))))]
                        (str "PDF page " missing " is unavailable.")))]
    (assoc row :start start :end end :error error
      :length (when-not error (inc (- end start))))))

(defn- mark-conflicts [checked]
  ;; Keep the furthest boundary so a long range also flags nested later rows.
  (loop [rows checked i 0 previous nil]
    (if (= i (count rows))
      rows
      (let [{:keys [included? start end]} (rows i)
            prior (get rows previous)
            boundary (max (or (:start prior) 0) (or (:end prior) 0))]
        (if (and included? start)
          (let [problem (cond
                          (= start (:start prior)) "Same start as row "
                          (< start (or (:start prior) 0)) "Starts before row "
                          (<= start boundary) "Overlaps row ")]
            (recur (if (and previous problem)
                     (-> rows
                       (assoc-in [previous :error] (str "Conflicts with row " (inc i) "."))
                       (assoc-in [i :error] (str problem (inc previous) ".")))
                     rows)
              (inc i) (if (or (nil? previous) (> (max start (or end 0)) boundary)) i previous)))
          (recur rows (inc i) previous))))))

(defn- checked-preview
  "Validate the editable draft in reading order. Withhold totals for invalid selections."
  [{:keys [total] :as book} draft]
  (let [checked (mark-conflicts (mapv #(check-row book %) draft))
        included (filter :included? checked)]
    (if (some :error included)
      {:rows checked}
      (let [selected (reduce + (map :length included))]
        {:rows checked :selected selected :unassigned (- total selected)
         :gaps (for [[left right] (partition 2 1 (concat [{:end 0}] included [{:start (inc total)}]))
                     :let [a (inc (:end left)) b (dec (:start right))]
                     :when (<= a b)]
                 [a b])}))))

(defn preview [book draft]
  (if (and (pos-int? (:total book)) (seq (:pages book)))
    (checked-preview book draft)
    {:error "This PDF has no schedulable pages."}))
