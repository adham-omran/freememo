(ns freememo.chapter-preview
  "PDF chapter proposals. Keep field text separate from physical page numbers."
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
                (:boundary-error row) (:boundary-error row)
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
        (if (and included? start (not (:boundary-error (rows i))))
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
    (if (or (some :boundary-error checked) (some :error included))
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

(defn outline [{:keys [pages total]} bookmarks]
  (let [levels (mapv (fn [[depth items]]
                       (let [starts (into #{} (comp (keep :page)
                                                (filter #(and (<= 1 % total) (pages %)))) items)]
                         {:depth depth :usable (count starts)
                          :entries (mapv (fn [i item]
                                           (assoc item :id i :included? true :from (str (:page item))
                                             :title (if (str/blank? (:title item))
                                                      (str "Chapter " (inc i)) (:title item))))
                                     (range) items)}))
                 (sort-by key (group-by :depth bookmarks)))]
    {:levels levels
     :suggested (:depth (first (filter #(>= (:usable %) 2) levels)))}))

(defn- check-starts [{:keys [total pages]} entries]
  ;; Retain the highest valid start across broken bookmarks. A later
  ;; destination can still conflict with it across a missing reference.
  (loop [[row & more] entries seen {} high 0 checked []]
    (if-not row
      checked
      (let [p (number-of (:from row))
            valid? (and p (<= 1 p total) (pages p))
            error (cond
                    (not valid?) (str "Missing or invalid start. Enter an available page from 1 to " total " or omit this start.")
                    (seen p) (str "Same start as “" (seen p) "”. Move or omit a start.")
                    (< p high) (str "Starts before “" (seen high) "”. Move or omit a start."))]
        (recur more
          (if (and valid? (not (seen p))) (assoc seen p (:title row)) seen)
          (if valid? (max high p) high)
          (conj checked (assoc row :boundary-error error)))))))

(defn outline-rows [{:keys [total] :as book} entries edits]
  (let [starts (check-starts book (->> entries
                                    (map #(merge % (get edits (:id %))))
                                    (remove :omit?)))
        first-page (when-not (:boundary-error (first starts))
                     (some-> starts first :from number-of))]
    (into (if (and first-page (> first-page 1))
            [(merge {:id :front :title "Front matter" :from "1" :to (str (dec first-page))
                     :included? false} (:front edits))]
            [])
      (map-indexed
        (fn [i row]
          (let [following (get starts (inc i))
                error (or (:boundary-error row)
                        (when (:boundary-error following)
                          (str "Check the start of “" (:title following) "” before setting this end.")))]
            (if error
              (assoc row :boundary-error error :to (get row :to ""))
              (merge {:to (str (if following (dec (number-of (:from following))) total))} row))))
        starts))))

(def initial-state {:input {:mode "starts" :text "" :depth ""}})

(defn detected [state result]
  (let [ready (dissoc state :loading?)]
    (if (:failed? result)
      (-> ready (assoc :failed? true) (assoc-in [:outline :labels] (:labels result)))
      (cond-> (assoc ready :outline result :failed? false)
        (and (:suggested result) (empty? (:edits state)) (not (:touched? state)))
        (assoc-in [:input :depth] (str (:suggested result)))))))

(defn change-input [{:keys [input edits pending] :as state} change]
  (let [next-input (merge (or pending input)
                     (if (:depth change) {:text ""} {:depth ""}) change)
        protect? (or (seq edits) (and (seq (:text input)) (seq (:depth next-input))))
        touched (assoc state :touched? true)]
    (if (and protect? (not= next-input input))
      (assoc touched :pending next-input)
      (-> touched (assoc :input next-input) (dissoc :pending)))))

(defn replace-rows [state]
  (-> state (assoc :input (:pending state)) (dissoc :pending :edits)))

(defn draft [book {:keys [input outline edits]}]
  (let [{:keys [mode text depth]} input]
    (if (seq depth)
      (let [level (first (filter #(= depth (str (:depth %))) (:levels outline)))]
        (outline-rows book (:entries level) edits))
      (when (seq text)
        (mapv (fn [i row] (merge row {:id i} (get edits i)))
          (range) (rows (keyword mode) text (:total book)))))))
