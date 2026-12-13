(ns freememo.chapter-preview
  "PDF chapter proposals. Keep field text separate from physical page numbers."
  (:require [clojure.string :as str]
            [freememo.schedule-forecast :as fc]))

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
                (or (> (count title) 500) (re-find #"[\x00-\x1F\x7F]" title)
                    (not= title (str/trim title)))
                "Use one line of up to 500 characters without surrounding spaces."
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
      (let [{:keys [start end]} (rows i)
            prior (get rows previous)
            boundary (max (or (:start prior) 0) (or (:end prior) 0))]
        (if (and start (not (:boundary-error (rows i))))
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

(defn- gaps [total rows]
  (for [[left right] (partition 2 1 (concat [{:end 0}] rows [{:start (inc total)}]))
        :let [a (inc (:end left)) b (dec (:start right))]
        :when (<= a b)]
    [a b]))

(defn- intersections [{:keys [root total plans]} included choices]
  (vec
    (for [plan plans
          :when (and (= root (:root plan)) (not (:archived? plan)))
          :let [start (or (:start plan) 1)
                end (or (:end plan) total)
                affected (filterv #(and (<= start (:end %)) (<= (:start %) end)) included)]
          :when (seq affected)]
      (assoc plan :start start :end end :affected affected
        :choice (get #{:keep :archive} (get choices (:id plan)))
        :exact? (and (= start (:start (first affected))) (= end (:end (first affected))))))))

(defn- resolve-plans [book included choices]
  (let [plans (intersections book included choices)
        exact-keep? #(and (:exact? %) (= :keep (:choice %)))
        skipped? (into #{} (mapcat :affected) (filter exact-keep? plans))
        ;; Keep the exact decision visible so the reader can reverse it.
        remaining (for [plan plans
                        :let [affected (if (exact-keep? plan) (:affected plan)
                                         (filterv (complement skipped?) (:affected plan)))]
                        :when (seq affected)]
                    (assoc plan :affected affected))
        ids (fn [choice] (mapv :id (filter #(= choice (:choice %)) remaining)))]
    {:intersections (vec remaining) :unresolved (ids nil)
     :kept (ids :keep) :archived (ids :archive)
     :new (filterv (complement skipped?) included)
     :skipped (filterv skipped? included)}))

(defn- checked-preview [{:keys [total] :as book} draft choices]
  (let [checked (mark-conflicts (mapv #(check-row book %) draft))]
    (if (some :error checked)
      {:rows checked}
      (let [result (resolve-plans book (filter :included? checked) choices)
            selected (reduce + (map :length (:new result)))]
        (assoc result :rows checked :selected selected :unassigned (- total selected)
          :holes (gaps total checked)
          :gaps (gaps total (:new result)))))))

(defn preview
  ([book draft] (preview book draft {}))
  ([book draft choices]
   (if (and (pos-int? (:total book)) (seq (:pages book)))
     (checked-preview book draft choices)
     {:error "This PDF has no schedulable pages."})))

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
            duplicate (seen p)
            error (cond
                    (not valid?) (str "Missing or invalid start. Enter an available page from 1 to " total " or omit this start.")
                    duplicate (str "Same start as “" (:title duplicate) "”. Merge, move or omit a start.")
                    (< p high) (str "Starts before “" (:title (seen high)) "”. Move or omit a start."))]
        (recur more
          (if (and valid? (not (seen p))) (assoc seen p (select-keys row [:id :title])) seen)
          (if valid? (max high p) high)
          (conj checked (cond-> (assoc row :boundary-error error)
                          duplicate (assoc :duplicate-of duplicate))))))))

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
      (cond-> (assoc ready :failed? true)
        (seq (:labels result)) (assoc-in [:outline :labels] (:labels result)))
      (cond-> (assoc ready :outline result :failed? false)
        (and (:suggested result) (empty? (:edits state)) (not (:touched? state)))
        (assoc-in [:input :depth] (str (:suggested result)))))))

(defn change-input [{:keys [input edits pending] :as state} change]
  (let [next-input (merge (or pending input)
                     (if (:depth change) {:text ""} {:depth ""}) change)
        protect? (or (:custom state) (seq edits) (and (seq (:text input))
                                                     (or (seq (:depth next-input))
                                                         (not= (:mode input) (:mode next-input)))))
        touched (assoc state :touched? true)]
    (cond
      (= next-input input) (dissoc state :pending)
      protect? (assoc touched :pending next-input)
      :else (-> touched (assoc :input next-input)
              (dissoc :pending :current :undo :field :choices :base-outline)))))

(def ^:private proposal-keys [:input :custom :edits :current :base-outline])

(defn undo [state]
  (if-let [previous (:undo state)]
    (merge (apply dissoc state :undo :field :pending :choices proposal-keys) previous)
    state))

(defn- remember [state]
  ;; Bookmark ids are local to a detection result. Pin the source of the
  ;; current proposal (and its undo snapshot) while a retry recovers a new one.
  (let [pinned (cond-> state
                 (seq (get-in state [:input :depth]))
                 (assoc :base-outline (or (:base-outline state) (:outline state))))]
    (assoc (dissoc pinned :field) :undo (select-keys pinned proposal-keys) :touched? true)))

(defn keep-edits [state]
  (dissoc state :pending))

(defn replace-rows [state]
  (-> (remember state)
    (assoc :input (:pending state))
    (dissoc :pending :edits :custom :current :base-outline :choices)))

(defn reset-outline [{:keys [outline input] :as state}]
  (let [level (or (not-empty (:depth input)) (:suggested outline)
                (-> outline :levels first :depth))]
    (assoc state :pending (assoc (:input initial-state) :depth (str level)))))

(defn- input-rows [book {:keys [input outline base-outline edits]}]
  (let [{:keys [mode text depth]} input]
    (if (seq depth)
      (let [level (first (filter #(= depth (str (:depth %))) (:levels (or base-outline outline))))]
        (outline-rows book (:entries level) edits))
      (when (seq text)
        (mapv (fn [i row] (merge row {:id i} (get edits i)))
          (range) (rows (keyword mode) text (:total book)))))))

(defn draft [book state]
  (or (:custom state) (input-rows book state)))

(defn- retain-choices [state book]
  (if-let [choices (:choices state)]
    (let [{:keys [kept archived]} (preview book (draft book state) choices)]
      (assoc state :choices (select-keys choices (concat kept archived))))
    state))

(defn choose [state book id choice]
  (retain-choices (assoc-in state [:choices id] choice) book))

(defn inspect [state id]
  (assoc state :current id))

(defn current-row [state rows]
  (or (first (filter #(= (:current state) (:id %)) rows))
    (first (filter :included? rows))
    (first rows)))

(defn- adjacent? [left right]
  (let [a (some-> left :to number-of)
        b (some-> right :from number-of)]
    (and a b (= (inc a) b))))

(defn- edit-row [rows i edit]
  (let [row (rows i)
        start (some-> edit :from number-of)
        end (some-> edit :to number-of)]
    (cond-> (update rows i merge edit)
      (and start (adjacent? (get rows (dec i)) row))
      (assoc-in [(dec i) :to] (str (dec start)))
      (and end (adjacent? row (get rows (inc i))))
      (assoc-in [(inc i) :from] (str (inc end))))))

(defn correct [state book id edit]
  ;; During one field edit, infer adjacency from the original proposal.
  ;; A partial number may temporarily close a gap or blank a shared cut.
  (let [field [id (first (keys edit))]
        typing? (= field (:field state))
        rows (draft book (if typing? (:undo state) state))
        i (first (keep-indexed #(when (= id (:id %2)) %1) rows))
        saved (if typing? state (assoc (remember state) :current (:id (current-row state rows))))]
    (cond-> (if (some :boundary-error rows)
              (update-in saved [:edits id] merge edit)
              (assoc saved :custom (edit-row rows i edit)))
      (some edit [:from :to :title :capacity]) (assoc :field field)
      (contains? edit :included?) (retain-choices book)
      (some edit [:from :to :omit?]) (dissoc :choices))))

(defn- splice [rows i n replacements]
  (into (into (subvec rows 0 i) replacements) (subvec rows (+ i n))))

(defn restructure [state book id action]
  (let [rows (draft book state)
        i (first (keep-indexed #(when (= id (:id %2)) %1) rows))
        row (get rows i)
        next-row (when i (get rows (inc i)))
        [op a b] (if (vector? action) action [action])
        added {:id (random-uuid) :title (str "Chapter " (inc (count rows)))
               :included? true :from (str a) :to (str b)}
        save (fn [rs current] (assoc (dissoc (remember state) :choices) :custom rs :current current))]
    (case op
      :remove (let [remaining (splice rows i 1 [])]
                (save remaining (:id (current-row state remaining))))
      :add (if (some #{[a b]} (:holes (preview book rows)))
             (save (splice rows (count (take-while #(< (number-of (:to %)) a) rows))
                     0 [added]) (:id added))
             state)
      :split (if (and a (< (number-of (:from row)) a (inc (number-of (:to row)))))
               (save (splice rows i 1 [(assoc row :to (str (dec a)))
                                       (assoc added :to (:to row) :included? (:included? row))]) id)
               state)
      :merge-start
      (let [other (first (filter #(= a (:id %)) rows))]
        (if (or (= a (get-in row [:duplicate-of :id]))
                (= id (get-in other [:duplicate-of :id])))
          (-> (correct state book a {:omit? true}) (inspect id))
          state))
      :merge (if (adjacent? row next-row)
               (save (splice rows i 2 [(assoc row :to (:to next-row))]) id)
               state))))

(defn can-step? [previous row delta]
  (let [start (some-> row :from number-of)
        end (some-> row :to number-of)]
    (and start end
      (case delta
        -1 (if (adjacent? previous row)
             (< (number-of (:from previous)) (dec start))
             (> start 1))
        1 (< start end)
        false))))

(defn step [state book id delta]
  (let [rows (draft book state)
        i (first (keep-indexed #(when (= id (:id %2)) %1) rows))
        row (get rows i)]
    (if (and i (can-step? (get rows (dec i)) row delta))
      (-> (dissoc state :field)
        (correct book id {:from (str (+ delta (number-of (:from row))))})
        (dissoc :field))
      state)))

(defn inspection
  "At the divider show both sides. Browsing elsewhere shows one physical page."
  [rows current page]
  (letfn [(caption [p]
            (if-let [{:keys [title start end]} (some #(when (<= (:start %) p (:end %)) %) rows)]
              (str title (cond (= p end) " ends" (= p start) " begins"))
              "Unassigned"))]
    (if (= page (:start current))
      [(if (= 1 page) [nil "Start of PDF"] [(dec page) (caption (dec page))])
       [page (str (:title current) " begins")]]
      [[page (caption page)]])))

;; Treat ISO dates as calendar days. UTC here only encodes the day number
;; in JS. Schedule supplies today from the server's local calendar.
(defn- iso-date [day]
  #?(:clj (str (java.time.LocalDate/ofEpochDay day))
     :cljs (subs (.toISOString (js/Date. (* day 86400000))) 0 10)))

(defn- day-number [iso]
  (when (and (string? iso) (re-matches #"[0-9]{4}-[0-9]{2}-[0-9]{2}" iso))
    #?(:clj (try (.toEpochDay (java.time.LocalDate/parse iso))
              (catch java.time.DateTimeException _ nil))
       :cljs (let [day (/ (js/Date.parse iso) 86400000)]
               ;; Date.parse normalizes some impossible dates into next month.
               (when (and (js/Number.isFinite day) (= iso (iso-date day))) day)))))

(defn- suggestions [start days covered rows]
  (let [weights (mapv (fn [{:keys [start end]}]
                        (max 1 (count (remove covered (range start (inc end))))))
                  rows)
        total (reduce + weights)]
    ;; Zero-based offset = ceil(days * cumulative / total) - 1.
    (mapv #(+ start (quot (dec (* days %)) total))
      (rest (reductions + 0 weights)))))

(defn plan-dates
  "Plan the validated :new rows of a preview in physical order.
   covered is the set of physical pages marked done. Pass Schedule's current
   ISO day again at confirmation, so a changed day or progress revises dates."
  [today finish covered rows]
  (let [start (day-number today)
        end (day-number finish)]
    (if-not (and end (<= start end))
      {:valid? false :finish-error (str "Choose a finish date on or after " today ".")}
      (let [share (max 1 (quot fc/default-daily-capacity (max 1 (count rows))))
            automatic (suggestions start (inc (- end start)) covered rows)
            deadlines (mapv (fn [row day]
                              (if-some [date (:override row)] (day-number date) day))
                        rows automatic)
            counts (frequencies deadlines)
            chapters
            (mapv (fn [row suggested deadline previous]
                    (let [text (or (:capacity row) (str share))
                          capacity (number-of text)
                          error (cond
                                  (not (and deadline (<= start deadline end)))
                                  (str "Choose a deadline from " today " through " finish ".")
                                  (and previous (< deadline previous))
                                  (str "Choose " (iso-date previous) " or later."))]
                      (assoc row :suggested (iso-date suggested)
                        :capacity text
                        :daily-capacity capacity
                        :capacity-error (when-not (and (pos-int? capacity) (<= capacity 2147483647))
                                          "Enter a positive whole number of reviews per day.")
                        :deadline (some-> deadline iso-date)
                        :shared? (and (some? deadline) (> (counts deadline) 1))
                        :date-error error
                        :first-learn (when (and (not error) previous)
                                       (iso-date (min deadline (inc previous)))))))
              rows automatic deadlines
              (cons (dec start) (map #(when (and % (<= start % end)) %) deadlines)))
            valid? (and (pos? (count chapters)) (not-any? (some-fn :date-error :capacity-error) chapters))]
        {:chapters chapters :valid? valid?
         :unused-days (when valid? (- end (peek deadlines)))}))))

(defn review-work
  "Compare only new plans. A kept or undecided intersection makes its
   chapter unsafe to add. Day zero is today for every chapter."
  [{:keys [new intersections]} estimates]
  (let [overlap (into #{} (comp (remove #(= :archive (:choice %)))
                            (mapcat :affected) (map :id)) intersections)
        statuses (into {}
                   (for [{:keys [id]} new
                         :let [{:keys [status daily-load]} (get estimates id)]]
                     [id (cond
                           (contains? overlap id) :overlap
                           (and (= status :ok) (nil? daily-load)) :unavailable
                           :else (or status :unavailable))]))
        loads (for [[id status] statuses :when (= :ok status)]
                (:daily-load (get estimates id)))
        combined (when (seq loads) (fc/combined-daily-load loads))]
    {:statuses statuses :partial? (< (count loads) (count new))
     :daily-load combined :peak (when combined (fc/peak-daily-load combined))}))

(defn review [book state today]
  (let [draft (draft book state)
        result (preview book draft (:choices state))
        dates (plan-dates today (:finish state) (:covered book) (:new result))]
    {:draft draft :result result :dates dates
     :proposal
     (when (and (:valid? dates) (empty? (:unresolved result)) (not (:pending state))
             (pos-int? (:root book)) (not (str/blank? (:source-version book))))
       (let [choices (into {} (map (juxt :id :choice)) (:intersections result))
             plans (into {} (map (juxt :start identity)) (:chapters dates))]
         (assoc (select-keys book [:root :source-version])
           :finish (:finish state) :choices choices
           :reviewed-plans (filterv #(contains? choices (:id %)) (:plans book))
           :chapters
           (mapv (fn [row]
                   (merge (select-keys row [:title :start :end])
                     (select-keys (plans (:start row)) [:override :deadline :first-learn :daily-capacity])))
             (filter :included? (:rows result))))))}))

(defn submit
  "Freeze the reviewed values before dispatch. A retry of the same review
   keeps its receipt key, even when the last attempt reported a write error."
  [{:keys [phase request] :as session} state proposal]
  (if (or (nil? proposal) (#{:saving :created} phase))
    session
    (assoc session :phase :saving :draft state :error nil
      :request (if (= proposal (dissoc request :confirmation-id))
                 request
                 (assoc proposal :confirmation-id (str (random-uuid)))))))

(defn settle [session result]
  (if (:ok result)
    (assoc session :phase :created :receipt result)
    (assoc session :phase :review :error (:error result))))

(defn resume [book {:keys [draft request]}]
  (if-not draft
    initial-state
    (let [ids (set (keys (:choices request)))
          reviewed (filterv #(ids (:id %)) (:plans book))]
      (cond-> (dissoc draft :loading? :field)
        (or (not= (:source-version request) (:source-version book))
            (not= reviewed (:reviewed-plans request)))
        (dissoc :choices)))))
