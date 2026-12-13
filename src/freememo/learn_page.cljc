(ns freememo.learn-page
  "Learn tab — incremental reading with spaced review queue."
  (:require
   [clojure.string :as str]
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.context-menu-surface :as menu-surface]
   [hyperfiddle.electric-svg3 :as svg]
   [freememo.scroll :refer [Scroll-window]]
   [hyperfiddle.electric-scroll0 :refer [Tape]]
   [contrib.data :refer [clamp-left]]
   [freememo.a11y :as a11y]
   [freememo.learn-resume :as resume]
   [freememo.navigation :as nav]
   [freememo.bibliography-form :as bibform]
   [freememo.loading :as loading]
   [freememo.read-region :as read-region]
   [freememo.route-timing :as route-timing]
   [freememo.viewport :as viewport]
   #?(:clj [freememo.user-state :as us])
   [freememo.util :as util]
   #?(:clj [freememo.learn-queue :as queue])
   #?(:clj [freememo.db :as db])))

;; Queue data helpers

#?(:clj
   (defn- ts->local-date [ts]
     (when ts
       (.toLocalDate (java.time.LocalDateTime/ofInstant (.toInstant ts) (java.time.ZoneId/systemDefault))))))

#?(:clj
   (defn format-due-date
     "Absolute review date for the Learn-tab Date column, e.g. \"Jun 21, 2026\".
      nil when there is no scheduled date (new/done) — caller renders an em dash."
     [next-review-at]
     (when next-review-at
       (.format (ts->local-date next-review-at)
         (java.time.format.DateTimeFormatter/ofPattern "MMM d, yyyy")))))

#?(:clj
   (defn format-due [next-review-at status]
     (cond
       (= status "done") "done"
       (nil? next-review-at) "new"
       :else (let [now (java.time.LocalDate/now)
                   due (ts->local-date next-review-at)
                   days (.between java.time.temporal.ChronoUnit/DAYS now due)]
               (cond
                 (neg? days) (str (- days) "d ago")
                 (zero? days) "today"
                 (= days 1) "tomorrow"
                 (<= days 30) (str "in " days "d")
                 :else (.format due (java.time.format.DateTimeFormatter/ofPattern "MMM d")))))))

(defn prepare-queue-ids
  "The Learn queue as item keys in LRN-002 order, with no text.

   Pre : `user-id` identifies an existing user.
   Post: `{:rows [id …] :error nil}`, or `{:rows [] :error message}`, carrying
         db/get-learning-queue-ids's failure through untouched. The caller MUST
         render `:error` — an empty `:rows` alone does not mean an empty queue.
         The count of `:rows` is the scroll length of the list."
  [_refresh user-id]
  #?(:clj
     (let [{:keys [rows error]} (db/get-learning-queue-ids user-id)]
       {:error error :rows (mapv :item rows)})
     :cljs {:rows [] :error nil}))

#?(:clj
   (defn- prepare-queue-row
     "One display row for the overview table, from a db/get-queue-display-rows row."
     [row]
     (let [kind (:topics/kind row)
           parent-id (:topics/parent_id row)
           title (or (:topics/title row) "")
           ;; 400 characters of ALREADY-STRIPPED text from the content_preview
           ;; generated column, so extract-preview only truncates here.
           ;; Qualified key: it is a real column, not an expression.
           content (or (:topics/content_preview row) "")
           is-root (nil? parent-id)
           display-title (if is-root
                           title
                           (let [preview (util/extract-preview content 80)]
                             (if (seq preview) preview title)))]
       {:id (:topics/id row)
        :page (:page row)
        :chapter (:chapter row)
        :kind kind
        :title title
        :root? is-root
        :display-title (if-let [chapter (:chapter row)]
                         (str chapter " · pages " (first (:bounds row)) "–" (second (:bounds row)))
                         display-title)
        ;; Line 1 of the row (plans/learn-queue-source-lines.md). nil for a
        ;; Source Document, whose own title fills the row.
        :source-document (if (:chapter row) title
                           (when-not is-root (not-empty (:topics/source_document_title row))))
        :due-label (format-due (:topics/next_review_at row) (or (:topics/status row) "active"))
        :due-date (format-due-date (:topics/next_review_at row))
        :status (or (:topics/status row) "active")
        :source-container (:sources/container_title row)
        :source-title (:sources/title row)})))

(defn queue-window-rows
  "Display rows for the visible window of the queue, batched by item kind.

   Pre : `ids` is the vector that `prepare-queue-ids` returned. `offset` and
         `limit` come from Scroll-window. `_refresh` is the refresh value of the
         queue read. It is unused, and it is an argument so that a refresh
         that leaves `ids` equal still runs this fn again (a rename, a status
         or a source change keeps a topic in the queue at the same index).
   Post: a map from queue index to display row, for the indexes in the window
         that still have a topic. Only these rows are formatted. A failed read
         gives `{}`: the id read already reported the failure, and a window that
         shows no row for a moment is not a claim that the queue is empty."
  [_refresh user-id ids offset limit]
  #?(:clj
     (let [n (count ids)
           from (max 0 (min n (long offset)))
           to (max from (min n (+ from (long limit))))
           {:keys [rows]} (db/get-queue-display-rows user-id (subvec ids from to))
           by-item (into {} (map (juxt queue/item-key identity)) rows)]
       (into {}
         (keep (fn [i]
                 (let [id (nth ids i)]
                   (when-let [row (by-item (if (vector? id) id [:topic id]))]
                     [i (prepare-queue-row row)]))))
         (range from to)))
     :cljs {}))

(defn get-queue-summary* [_refresh user-id]
  #?(:clj (db/get-queue-summary user-id)
     :cljs {:total 0 :inactive 0 :due-today 0 :due-week 0}))

;; Dashboard data — zero-filled 14-day series + scalar stats, server-sited.

#?(:clj
   (defn- weekday-letter [^java.time.LocalDate d]
     (subs (.getDisplayName (.getDayOfWeek d)
             java.time.format.TextStyle/SHORT java.util.Locale/ENGLISH)
       0 1)))

#?(:clj
   (defn- fill-series
     "n maps (oldest→newest) {:label :count :today :date}, gaps zero-filled.
      Day i = today + start-offset + i."
     [start-offset n counts-map]
     (let [today (java.time.LocalDate/now)]
       (mapv (fn [i]
               (let [d (.plusDays today (+ start-offset i))
                     iso (.toString d)]
                 {:label (weekday-letter d)
                  :count (long (get counts-map iso 0))
                  :today (= d today)
                  :date iso}))
         (range n)))))

(defn queue-result* [_refresh user-id]
  #?(:clj
     (read-region/measured-result :learn-queue
       (fn []
       (let [{:keys [rows error] :as queue} (prepare-queue-ids _refresh user-id)]
         (if error
           (throw (ex-info error {:region :learn-queue}))
           ;; :refresh rides in the value so the window read can depend on
           ;; it: a bump with an equal id vector must still refetch the rows.
           (assoc queue :rows (vec rows) :refresh _refresh)))))
     :cljs (loading/region-success {:rows [] :error nil})))

(defn queue-summary-result* [_refresh user-id]
  #?(:clj
     (read-region/measured-result :learn-summary
       #(get-queue-summary* _refresh user-id))
     :cljs (loading/region-success {:total 0 :inactive 0 :due-today 0 :due-week 0})))

(defn studied-series-result* [_refresh user-id]
  #?(:clj
     (read-region/measured-result :learn-studied-series
       (fn []
       (let [studied-map (into {} (map (juxt :d :c) (db/get-study-calendar user-id)))]
         ;; The chart ends yesterday. Today has its own KPI.
         (fill-series -14 14 studied-map))))
     :cljs (loading/region-success [])))

(defn future-due-result* [_refresh user-id]
  #?(:clj
     (read-region/measured-result :learn-future-due
       (fn []
       (let [due-map (into {} (map (fn [row] [(str (:review_date row)) (:count row)])
                                (db/get-review-calendar user-id 30)))]
         {:backlog (db/get-overdue-count user-id)
          :days (fill-series 0 31 due-map)})))
     :cljs (loading/region-success {:backlog 0 :days []})))

(defn learn-kpis-result* [_refresh user-id]
  #?(:clj
     (read-region/measured-result :learn-kpis
       (fn []
       (let [summary (db/get-queue-summary user-id)
             today (.toString (java.time.LocalDate/now))
             studied-today (->> (db/get-study-calendar user-id)
                             (some #(when (= today (:d %)) (:c %)))
                             (or 0))]
         {:due-today (:due-today summary)
          :studied-today studied-today
          :due-week (:due-week summary)
          :streak (db/get-study-streak user-id)
          :reviews (db/get-review-counts user-id)})))
     :cljs (loading/region-success
             {:due-today 0 :studied-today 0 :due-week 0 :streak 0
              :reviews {:all-time 0 :this-week 0}})))

(defn status-breakdown-result* [_refresh user-id]
  #?(:clj
     (read-region/measured-result :learn-status
       #(db/get-status-breakdown user-id))
     :cljs (loading/region-success {:active 0 :done 0 :dismissed 0})))

;; Dashboard UI

;; The charts are one markup string each. A bar as Electric DOM cost about 15
;; frames (g, title, rect, text, their props and styles). A string costs none.

(defn- esc
  "HTML-escape text for markup. Post: a string."
  [s]
  (-> (str s)
    (str/replace "&" "&amp;")
    (str/replace "<" "&lt;")
    (str/replace ">" "&gt;")
    (str/replace "\"" "&quot;")))

(defn- num-str [x] (str (double x)))

(defn- bar-title [n date]
  (str n (if (= 1 n) " topic on " " topics on ") date))

(defn- label-fill [today?]
  (if today? "var(--color-success-dark)" "var(--color-text-secondary)"))

(defn- text-markup [x y size weight today? s]
  (str "<text x=\"" (num-str x) "\" y=\"" (num-str y) "\" text-anchor=\"middle\" style=\"fill:"
    (label-fill today?) ";font-size:" size "px;font-weight:" weight "\">" (esc s) "</text>"))

(defn bar-chart-markup
  "Markup of the Studied chart.
   Pre : data is a seq of {:date :label :count :today}.
   Post: {:view-box string, :markup string of svg children}; the markup is \"\" for no data."
  [data]
  (let [w 300 top 16 plot-h 100 base (+ top plot-h)
        n (max 1 (count data))
        slot (/ w n)
        bw (* slot 0.62)
        maxc (max 1 (reduce max 0 (map :count data)))]
    {:view-box (str "0 0 " w " " (+ base 16))
     :markup
     (apply str
       (map-indexed
         (fn [i d]
           (let [c (:count d)
                 today? (:today d)
                 bh (if (zero? c) 2 (* plot-h (/ c maxc)))
                 x (+ (* i slot) (/ (- slot bw) 2))
                 y (- base bh)]
             (str "<g><title>" (esc (bar-title c (:date d))) "</title>"
               "<rect x=\"" (num-str x) "\" y=\"" (num-str y) "\" width=\"" (num-str bw)
               "\" height=\"" (num-str bh) "\" rx=\"2\" style=\"fill:"
               (if today? "var(--color-success)" "var(--color-primary-text)")
               ";opacity:" (if (zero? c) "0.4" "1") "\"/>"
               (when (pos? c)
                 (text-markup (+ x (/ bw 2)) (- y 3) 8 (if today? "700" "500") today? c))
               (text-markup (+ x (/ bw 2)) (+ base 12) 9 (if today? "700" "400") today? (:label d))
               "</g>")))
         data))}))

(defn future-due-chart-markup
  "Markup of the Future due chart: a backlog bar, one bar per day, a running-total line and the total.
   Pre : future-due is {:backlog n :days [{:date :count :today}]}.
   Post: {:view-box string, :markup string of svg children}."
  [future-due]
  (let [raw (into [{:count (:backlog future-due) :backlog true :date "overdue"}]
              (:days future-due))
        n (max 1 (count raw))
        w 340 top 16 plot-h 100 base (+ top plot-h)
        slot (/ w n) bw (* slot 0.62)
        maxc (max 1 (reduce max 0 (map :count raw)))
        total (max 1 (reduce + 0 (map :count raw)))
        cums (vec (reductions + (map :count raw)))
        bars (map-indexed
               (fn [i d]
                 (let [c (:count d)
                       bh (if (zero? c) 2 (* plot-h (/ c maxc)))
                       x (+ (* i slot) (/ (- slot bw) 2))]
                   (assoc d :x x :bh bh :y (- base bh) :cx (+ x (/ bw 2))
                     :cy (- base (* plot-h (/ (nth cums i) total)))
                     :offset (- i 1))))
               raw)
        line-pts (str/join " " (map (fn [b] (str (num-str (:cx b)) "," (num-str (:cy b)))) bars))]
    {:view-box (str "0 0 " w " " (+ base 16))
     :markup
     (str
       (apply str
         (for [bar bars
               :let [today? (:today bar)]]
           (str "<g><title>"
             (esc (if (:backlog bar)
                    (str (:count bar) " overdue (backlog)")
                    (bar-title (:count bar) (:date bar))))
             "</title>"
             "<rect x=\"" (num-str (:x bar)) "\" y=\"" (num-str (:y bar)) "\" width=\"" (num-str bw)
             "\" height=\"" (num-str (:bh bar)) "\" rx=\"2\" style=\"fill:"
             (cond (:backlog bar) "var(--color-warning, #d97706)"
                   today? "var(--color-success)"
                   :else "var(--color-primary-text)")
             ";opacity:" (if (zero? (:count bar)) "0.35" "1") "\"/>"
             (when (or (:backlog bar) (zero? (mod (:offset bar) 5)))
               (text-markup (:cx bar) (+ base 12) 9 (if today? "700" "400") today?
                 (if (:backlog bar) "‹" (:offset bar))))
             "</g>")))
       "<polyline points=\"" line-pts "\" fill=\"none\" style=\"stroke:var(--color-text-secondary);"
       "stroke-width:1.5;opacity:0.7\"/>"
       "<text x=\"" w "\" y=\"" (+ top 2) "\" text-anchor=\"end\" style=\"fill:var(--color-text-secondary);"
       "font-size:9px\">" (esc (str "Σ " total)) "</text>")}))

(defn set-svg-markup!
  "Write `markup` as the children of the svg `node`. Post: nil."
  [node markup]
  #?(:cljs (set! (.-innerHTML node) markup)
     :clj nil)
  nil)

(e/defn Chart-svg [{:keys [view-box markup]}]
  (e/client
    (svg/svg
      (dom/props {:viewBox view-box :width "100%" :style {:display "block"}})
      (set-svg-markup! dom/node markup))))

(e/defn Bar-chart [data]
  (e/client (Chart-svg (bar-chart-markup data))))

(e/defn Chart-card [title data]
  (e/client
    (dom/div (dom/props {:class "dash-card"})
      (dom/div (dom/props {:class "dash-cap"}) (dom/text title))
      (Bar-chart data))))

(e/defn Future-due-chart [future-due]
  (e/client (Chart-svg (future-due-chart-markup future-due))))

(e/defn Kpi-tile [icon value label]
  (e/client
    (dom/div (dom/props {:class "kpi-tile"})
      (dom/div (dom/props {:class "kpi-value"})
        (when icon (dom/span (dom/props {:class "kpi-icon"}) (dom/text icon)))
        (dom/text value))
      (dom/div (dom/props {:class "kpi-label"}) (dom/text label)))))

(e/defn Legend-item [cls label n]
  (e/client
    (dom/span (dom/props {:class "legend-item"})
      (dom/span (dom/props {:class (str "legend-dot " cls)}))
      (dom/text (str label " " n)))))

(e/defn Status-bar [status]
  (e/client
    (let [{:keys [active done]} status
          total (max 1 (+ active done))
          pct (fn [x] (str (* 100.0 (/ x total)) "%"))]
      (dom/div (dom/props {:class "dash-card"})
        (dom/div (dom/props {:class "dash-cap"}) (dom/text "Topics"))
        (dom/div (dom/props {:class "stat-bar"})
          (dom/div (dom/props {:class "stat-seg seg-active" :style {:width (pct active)}}))
          (dom/div (dom/props {:class "stat-seg seg-done" :style {:width (pct done)}})))
        (dom/div (dom/props {:class "stat-legend"})
          (Legend-item "seg-active" "Active" active)
          (Legend-item "seg-done" "Done" done))))))

(e/defn Teaser-card [title promise]
  (e/client
    (dom/div (dom/props {:class "dash-card teaser-card"})
      (dom/div (dom/props {:class "teaser-head"})
        (dom/span (dom/props {:class "teaser-title"}) (dom/text title))
        (dom/span (dom/props {:class "soon-badge"}) (dom/text "Soon")))
      (dom/div (dom/props {:class "teaser-promise"}) (dom/text promise)))))

(e/defn KpiStrip [kpis]
  (e/client
    (dom/div (dom/props {:class "kpi-strip"})
      (Kpi-tile nil (str (:due-today kpis)) "due today")
      (Kpi-tile nil (str (:studied-today kpis)) "studied today")
      (Kpi-tile nil (str (:due-week kpis)) "due over 7 days")
      (Kpi-tile nil (str (:streak kpis)) "day streak")
      (Kpi-tile nil (str (:this-week (:reviews kpis))) "reviews this week")
      (Kpi-tile nil (str (:all-time (:reviews kpis))) "reviews all-time"))))

(e/defn LearnKpiSkeleton []
  (e/client
    (dom/div (dom/props {:class "kpi-strip" :aria-hidden "true"})
      (e/for [i (e/diff-by identity (range 6))]
        (dom/div (dom/props {:class "kpi-tile learn-kpi-skeleton" :key i})
          (dom/div (dom/props {:class "skeleton learn-kpi-skeleton-value"}))
          (dom/div (dom/props {:class "skeleton learn-kpi-skeleton-label"})))))))

(e/defn LearnChartSkeleton []
  (e/client
    (dom/div
      (dom/props {:class "dash-card learn-chart-skeleton" :aria-hidden "true"})
      (dom/div (dom/props {:class "skeleton learn-chart-skeleton-title"}))
      (dom/div (dom/props {:class "learn-chart-skeleton-plot"})
        (dom/div (dom/props {:class "learn-chart-skeleton-bars"})
          (e/for [[i height]
                  (e/diff-by first
                    (map-indexed vector ["18%" "55%" "30%" "72%" "42%" "64%" "24%" "48%"]))]
            (dom/span
              (dom/props {:class "skeleton learn-chart-skeleton-bar"
                          :style {:height height}
                          :key i}))))))))

(e/defn LearnStatusSkeleton []
  (e/client
    (dom/div
      (dom/props {:class "dash-card learn-status-skeleton" :aria-hidden "true"})
      (dom/div (dom/props {:class "skeleton learn-status-skeleton-title"}))
      (dom/div (dom/props {:class "skeleton learn-status-skeleton-bar"}))
      (dom/div (dom/props {:class "learn-status-skeleton-legend"})
        (e/for [i (e/diff-by identity (range 2))]
          (dom/div (dom/props {:class "learn-status-skeleton-item" :key i})
            (dom/span (dom/props {:class "skeleton learn-status-skeleton-dot"}))
            (dom/span (dom/props {:class "skeleton learn-status-skeleton-label"}))))))))

(e/defn LearnQueueSkeleton []
  (e/client
    (dom/div
      (dom/props {:class "learn-queue-loading" :aria-hidden "true"})
      (e/for [i (e/diff-by identity (range 6))]
        (dom/div
          (dom/props {:class "learn-queue-skeleton-row"
                      :style {:--skeleton-title-width
                              (nth ["58%" "72%" "46%" "64%" "52%" "69%"] i)}
                      :key i})
          (dom/div (dom/props {:class "learn-queue-skeleton-document"})
            (dom/span (dom/props {:class "skeleton learn-queue-skeleton-badge"}))
            (dom/span (dom/props {:class "skeleton learn-queue-skeleton-title"})))
          (dom/span (dom/props {:class "skeleton learn-queue-skeleton-due"}))
          (dom/span (dom/props {:class "skeleton learn-queue-skeleton-date"})))))))

(e/defn DashboardRegionFailure [error height]
  (e/client
    (dom/div
      (dom/props {:class "dash-card progressive-region-failed"
                  :style {:min-height height}
                  :role "status"})
      (dom/text (str "Could not load this section. " error)))))

(e/defn LearnDashboard [revision refresh user-id]
  (e/client
    (dom/div (dom/props {:class "learn-dashboard"})
      (loading/WithLatestRegion [revision user-id :kpis]
        (e/fn []
          (e/server
            (e/Offload #(assoc (learn-kpis-result* refresh user-id)
                          :request-key [refresh user-id :kpis]))))
        (e/fn [kpis phase error]
          (dom/div
            (dom/props {:class (when (= phase :refreshing) "progressive-region-refreshing")})
            (KpiStrip kpis)
            (loading/RegionNotice phase error)))
        (e/fn [_phase] (LearnKpiSkeleton))
        (e/fn [error] (DashboardRegionFailure error "77px")))

      (dom/div (dom/props {:class "dash-charts"})
        (loading/WithLatestRegion [revision user-id :studied]
          (e/fn []
            (e/server
              (e/Offload #(assoc (studied-series-result* refresh user-id)
                            :request-key [refresh user-id :studied]))))
          (e/fn [studied phase error]
            (dom/div
              (dom/props {:class (str "learn-chart-region"
                                  (when (= phase :refreshing)
                                    " progressive-region-refreshing"))})
              (Chart-card "Studied: last 14 days" studied)
              (loading/RegionNotice phase error)))
          (e/fn [_phase] (LearnChartSkeleton))
          (e/fn [error] (DashboardRegionFailure error "184px")))
        (loading/WithLatestRegion [revision user-id :future-due]
          (e/fn []
            (e/server
              (e/Offload #(assoc (future-due-result* refresh user-id)
                            :request-key [refresh user-id :future-due]))))
          (e/fn [future-due phase error]
            (dom/div
              (dom/props {:class (str "learn-chart-region"
                                  (when (= phase :refreshing)
                                    " progressive-region-refreshing"))})
              (dom/div (dom/props {:class "dash-card"})
                (dom/div (dom/props {:class "dash-cap"})
                  (dom/text "Future due: backlog + 30 days"))
                (Future-due-chart future-due))
              (loading/RegionNotice phase error)))
          (e/fn [_phase] (LearnChartSkeleton))
          (e/fn [error] (DashboardRegionFailure error "184px"))))

      (loading/WithLatestRegion [revision user-id :status]
        (e/fn []
          (e/server
            (e/Offload #(assoc (status-breakdown-result* refresh user-id)
                          :request-key [refresh user-id :status]))))
        (e/fn [status phase error]
          (dom/div
            (dom/props {:class (when (= phase :refreshing) "progressive-region-refreshing")})
            (Status-bar status)
            (loading/RegionNotice phase error)))
        (e/fn [_phase] (LearnStatusSkeleton))
        (e/fn [error] (DashboardRegionFailure error "94px")))

      (dom/div (dom/props {:class "dash-teasers"})
        (Teaser-card "Total study time" "See how long you actually study.")
        (Teaser-card "Expected study time" "Know how long your queue will take.")))))

(e/defn StartLearningRegion [revision refresh user-id navigate! viewer-nav]
  (e/client
    (dom/div (dom/props {:class "learn-start-region"})
      (when-let [checkpoint (resume/offer user-id (e/watch resume/!revision))]
        (dom/button
          (dom/props {:class "btn btn-primary learn-start-button"
                      :style {:margin-bottom "var(--sp-2)"}})
          (dom/text (resume/label checkpoint))
          (dom/On "click" (fn [_] (resume/resume! checkpoint navigate!)) nil)))
      (loading/WithLatestRegion [revision user-id :queue-summary]
        (e/fn []
          (e/server
            (e/Offload #(assoc (queue-summary-result* refresh user-id)
                          :request-key [refresh user-id :queue-summary]))))
        (e/fn [summary phase error]
          (let [due-today (:due-today summary)
                session-active? (= :learn-session (:type viewer-nav))]
            (when (pos? (or (:chapters summary) 0))
              (dom/p (dom/text "The whole PDF can also appear for review alongside its chapters.")))
            (when (pos? due-today)
              (dom/button
                (dom/props {:class "btn btn-primary learn-start-button"})
                (dom/props {:data-tour "learn-start"})
                (dom/text (if session-active? "Resume Learning" "Start Learning"))
                (dom/On "click"
                  (fn [_]
                    (if session-active?
                      (navigate! :viewer)
                      (resume/start! navigate!)))
                  nil)))
            (loading/RegionNotice phase error)))
        (e/fn [_phase] (loading/SkeletonBlock "44px"))
        (e/fn [error]
          (dom/div
            (dom/props {:class "progressive-region-failed" :role "status"})
            (dom/text (str "Could not load the learning summary. " error))))))))

(defn ready-after-paint!
  "Set `!ready` to true after the next frame paints, so the work that waits for
   it starts in a task of its own. Post: :ready."
  [!ready]
  #?(:cljs (js/requestAnimationFrame (fn [_] (js/setTimeout #(reset! !ready true) 0)))
     :clj (reset! !ready true))
  :ready)

(defn queue-shown!
  "The queue's rows are in the DOM: mark Learn's first useful and let the
   dashboard start after the next paint. One plain call, because Electric may
   skip a form whose value is unused, so both effects cannot sit in a `do`.
   Post: :marked."
  [!ready]
  (ready-after-paint! !ready)
  (route-timing/mark-first-useful! :learn :queue))

(e/defn QueueRow [item i navigate!]
  (e/client
    (let [item-status (or (:status item) "active")
          inactive? (not= item-status "active")
          kind (:kind item)
          due-label (:due-label item)
          due-date (:due-date item)
          display-title (or (:display-title item) "")
          id (:id item)
          source-document (:source-document item)
          source-container (:source-container item)
          [badge-text badge-color] (bibform/topic-badge kind source-container)
          open! (fn [_] (navigate! :viewer (nav/nav-topic id :learn (:page item))))
          ;; Context menu (plans/custom-context-menu.md 4.2.1). Rename starts
          ;; from the title, not from the preview a non-root row displays.
          target (menu-surface/topic-row-target
                   {:topic-id id :title (or (:title item) display-title) :topic-kind kind
                    :root? (boolean (:root? item))
                    :status item-status :deletable? (not= "page" kind)}
                   :learn)]
      (dom/tr
        (dom/props {:class (when (even? i) "row-alt")
                    :role "row"
                    :style {:opacity (if inactive? "0.6" "1")
                            :--order i}})
        (when-not (:chapter item) (menu-surface/RowMenu target))
        (dom/On "click" open! nil)
        (dom/td
          (dom/props {:role "cell" :class "learn-queue-document"})
          (a11y/KeyActivate {:label (str "Open " display-title)} open!)
          (dom/span
            (dom/props {:class "type-badge" :style {:background badge-color :flex-shrink "0"}})
            (dom/text badge-text))
          ;; Line 1 names the Source Document, line 2 is the title (one line
          ;; on a desktop, two on a phone). A Source Document's row has no
          ;; line 1, so its title sits centered in the row. The span stays
          ;; mounted and empty there, because the Tape recycles rows.
          (dom/span
            (dom/props {:class "learn-queue-text"})
            (dom/span
              (dom/props {:class (if source-document
                                   "learn-queue-source"
                                   "learn-queue-source learn-queue-source--none")})
              (dom/text (or source-document "")))
            (dom/span (dom/props {:class "learn-queue-title"}) (dom/text display-title))))
        (dom/td
          (dom/props {:role "cell"
                      :class "learn-queue-due"
                      :style {:color (case due-label
                                       "done" "var(--color-success-dark)"
                                       "var(--color-text-secondary)")}})
          (dom/text due-label))
        (dom/td
          (dom/props {:role "cell" :class "learn-queue-date"})
          (dom/text (or due-date "—")))))))

(defn queue-row-height
  "The height in px of one Learn queue row. Post: 64 on a phone (the Source
   Document line and a title of two lines), else 48 (two lines)."
  [phone?]
  (if phone? 64 48))

(defn queue-grid-cols
  "The column template of the Learn queue. A phone has no Date column."
  [phone?]
  (if phone? "1fr 76px" "1fr 90px 120px"))

(e/defn QueueTable [revision refresh user-id navigate! !queue-ready]
  (e/client
    (let [;; A row holds the Source Document line and the title
          ;; (plans/learn-queue-source-lines.md). A phone drops the Date column
          ;; and gives the title two lines, so its row is taller.
          phone? (e/watch viewport/!phone?)
          grid-cols (queue-grid-cols phone?)
          row-height (queue-row-height phone?)
          visible-rows (if phone? 8 12)]
      (dom/div
        (dom/props {:class "table-frame"
                    :role "table" :aria-label "Due topics"})
        (dom/table
          (dom/props {:role "presentation" :class "learn-queue-header"
                      :style {:--grid-cols grid-cols}})
          (dom/thead
            (dom/props {:role "rowgroup"})
            (dom/tr (dom/props {:role "row"})
              (dom/th (dom/props {:role "columnheader"}) (dom/text "Document"))
              (dom/th (dom/props {:role "columnheader"}) (dom/text "Due"))
              (dom/th (dom/props {:role "columnheader"}) (dom/text "Date")))))
        (loading/WithLatestServerRegion [revision user-id :queue]
          (e/fn []
            (e/server
              (e/Offload #(assoc (queue-result* refresh user-id)
                            :request-key [refresh user-id :queue]))))
          (e/fn [queue phase error]
            (let [ids-vec (e/server (:rows queue))
                  item-count (e/server (count ids-vec))]
              (case (e/snapshot (queue-shown! !queue-ready))
                (dom/div
                  (dom/props {:role "rowgroup"
                              :class (str "learn-queue-scroll"
                                       (when (= phase :refreshing)
                                         " progressive-region-refreshing"))
                              :style {:max-height (str (* row-height visible-rows) "px")
                                      :overflow-y "auto"
                                      :min-height (if (zero? item-count) "72px" "0")
                                      :position "relative" :scrollbar-gutter "stable"}})
                  (let [[offset limit] (Scroll-window row-height item-count dom/node
                                         {:overquery-factor 2 :reset-key user-id})
                        ;; Batched lookups for the window, as a plain
                        ;; call and not an `e/Offload`. An Offload read goes
                        ;; empty while its next thunk runs, so every row would
                        ;; unmount at each scroll step (docs/electric-patterns.md,
                        ;; "An Empty e/Offload Empties Everything Downstream").
                        ;; A client `(peek (e/as-vec …))` would turn that into
                        ;; nil, which still shows no row until the answer
                        ;; arrives. The read is a primary-key lookup of about
                        ;; 25 rows, so it blocks this session's server thread
                        ;; for milliseconds. If the database stalls, this
                        ;; session waits for the pool timeout, and then
                        ;; `get-queue-display-rows` returns an error and the
                        ;; window is `{}`. It never throws, so the socket stays
                        ;; open. `(:refresh queue)` makes a refresh refetch the
                        ;; window when the ids are equal.
                        window (e/server (queue-window-rows (:refresh queue) user-id ids-vec offset limit))]
                    (dom/props {:class "tape-scroll"
                                :style {:--count item-count
                                        :--grid-cols grid-cols
                                        :--row-height (str row-height "px")}})
                    (dom/table
                      (dom/props {:role "presentation"})
                      (e/for [i (Tape offset limit)]
                        (when-let [item (e/server (get window i))]
                          (QueueRow item i navigate!)))))
                  (when (zero? item-count)
                    (dom/div
                      (dom/props {:class "learn-queue-empty" :role "status"})
                      (dom/text "Nothing is due.")))
                  (loading/RegionNotice phase error)))))
          (e/fn [_phase] (LearnQueueSkeleton))
          (e/fn [error]
            ;; A failed queue must not hold the dashboard back.
            (case (e/snapshot (ready-after-paint! !queue-ready))
              (dom/div
                (dom/props {:class "learn-queue-failed" :role "status"})
                (dom/text (str "The queue could not load. This does not mean that you are caught up. "
                            error))))))))))

(defn held-revision
  "The revision a kept Learn page reads: `live` while shown, else the last value
   it read. A plain function, so a flip of `shown?` that keeps the value equal
   emits nothing downstream.
   Pre : live is a number; held is nil before the first read.
   Post: live when shown? or when nothing is held yet, else held."
  [shown? held live]
  (if (or shown? (nil? held)) live held))

(e/defn LearnOverview
  "The Learn tab. Main keeps it mounted after the first visit and hides it while
   another tab shows (plans/low-end-tablet-performance/issues/14-electric-mount-cost.md).

   `shown?` is false while the page is kept but hidden. Then `refresh` holds its
   last value, so a Learn session's review steps do not query the six regions
   again behind the session. When the page shows again, `refresh` catches up and
   each region refreshes in place, keeping its last value meanwhile.

   Only the server-sited `refresh` reads `shown?`. Never close a region's e/fn
   over it: an e/fn over a value is a new e/fn when the value changes, and the
   region then remounts its whole loaded body on every hide and show (measured
   on the tablet: the 24 queue rows rebuilt 4 times per toggle)."
  [user-id navigate! viewer-nav shown?]
  (e/client
    (let [!revision (atom ::pending)
          !queue-ready (atom false)
          revision (e/watch !revision)
          ;; Starts at nil, not at `live`: e/with-cycle makes its atom from the
          ;; initial value, so a reactive initial value would reset it. The
          ;; choice is a plain call, not an Electric `if`: an `if` switches
          ;; branch frames when `shown?` flips and emits `refresh` again with an
          ;; equal value, and every region then queried again on each hide.
          refresh (e/server
                    (let [live (+ (e/watch (us/get-atom user-id :refresh))
                                 (e/watch (us/get-atom user-id :queue-mutations)))]
                      (e/with-cycle [held nil]
                        (held-revision shown? held live))))]
      ;; The client sentinel mounts the shell. The server revision arrives as a
      ;; sibling update and changes only each data region's request key.
      (when (not= refresh revision)
        (case refresh (reset! !revision refresh)))
      ;; The full-width outer div scrolls, so the scrollbar sits at the pane
      ;; edge and not at the edge of the 960px column.
      (dom/div
        (dom/props {:class "learn-page"})
        (dom/div
          (dom/props {:class "page-container"})
          (StartLearningRegion revision refresh user-id navigate! viewer-nav)
          (QueueTable revision refresh user-id navigate! !queue-ready)
          ;; The dashboard mounts after the queue shows its rows, so the queue
          ;; is not behind the charts and no one task builds both.
          (when (e/watch !queue-ready)
            (LearnDashboard revision refresh user-id)))))))

(e/defn LearnPage
  "`shown?` is false while Main keeps the page mounted behind another tab."
  [user-id navigate! viewer-nav shown?]
  (LearnOverview user-id navigate! viewer-nav shown?))
