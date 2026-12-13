(ns freememo.chapter-dialog
  "Shared PDF chapter preview and reconnectable confirmation."
  (:require [clojure.string :as str]
            #?(:cljs [cljs.reader :as reader])
            #?(:clj [freememo.undo :as undo])
            #?(:clj [freememo.activity :as activity])
            #?(:clj [missionary.core :as m])
            [hyperfiddle.electric3 :as e]
            [hyperfiddle.electric-dom3 :as dom]
            [hyperfiddle.electric-forms5 :as forms]
            [freememo.forms-ext :as fields]
            [freememo.chapter-preview :as chapter]
            [freememo.schedule-forecast :as fc]
            #?(:clj [freememo.schedule :as schedule])
            #?(:cljs [freememo.chapter-outline :as outline])
            #?(:cljs [freememo.chapter-pages :as pages])
            #?(:cljs [freememo.vendor-libs :as vendor])
            [freememo.command-bus :as bus]
            [freememo.context-menu-surface :as menu]
            [freememo.command-palette :as palette]
            [freememo.util :as util]
            [freememo.modal-shell :as modal]
            [freememo.pdf-viewer :as viewer]
            #?(:clj [freememo.chapter-store :as store])))

(defn inventory [user-id root]
  #?(:clj
     (try
       (schedule/chapter-inventory user-id root)
       (catch Exception _
         {:error "The page list or schedules are unavailable. Refresh the preview to try again."}))
     :cljs nil))

(defn detect! [doc book !state]
  #?(:cljs
     (let [active? (atom true)]
       (when doc
         (swap! !state assoc :loading? true)
         (-> (outline/read! doc book)
           (.then #(when @active? (swap! !state chapter/detected %)))
           (.catch #(when @active? (swap! !state chapter/detected {:failed? true})))))
       #(reset! active? false))
     :clj (fn [] nil)))

(defn level-options [levels]
  (into [["" "Enter page numbers"]]
    (map (fn [{:keys [depth usable entries]}]
           [(str depth) (str "Level " depth " · " usable " usable starts · "
                          (str/join ", " (map :title (take 3 entries))))]))
    levels))

(e/defn OutlineControls [!state state !attempt doc]
  (let [{:keys [outline failed? input pending]} state
        levels (:levels outline)]
    (when (and (or failed? (:unresolved? outline)) (not (:loading? state)))
      (e/for [[t _] (forms/Button! ::retry :label "Retry" :class "btn btn-secondary")]
        (e/on-unmount #(swap! !attempt inc))
        (t)))
    (when (and failed? (seq levels))
      (dom/p (dom/props {:role "alert"})
        (dom/text "Could not refresh bookmarks. Your earlier outline and edits are still available.")))
    (cond
      (nil? doc) nil
      (:loading? state)
      (dom/p (dom/text "Reading bookmarks…"))
      (and failed? (empty? levels))
      (dom/p (dom/props {:role "alert"})
        (dom/text "Could not read the bookmarks. Enter page numbers or try again."))
      (empty? levels)
      (dom/p (dom/text "No bookmarks found. Enter page numbers below."))
      :else
      (dom/div
        (dom/label
          (dom/text "Bookmark level")
          (e/for [[t change] (fields/Select! :depth (:depth (or pending input)) (level-options levels)
                               :aria-label "Bookmark level" :class "input")]
            (case (swap! !state chapter/change-input change) (t))))
        (dom/p (dom/props {:class "hint"})
          (dom/text (if-let [depth (:suggested outline)]
                      (str "Suggested level " depth ". You can also enter page numbers below.")
                      "No level has two distinct starts. Enter page numbers or choose a level to repair.")))))))

(defn physical-count [doc fallback]
  #?(:cljs (if doc (.-numPages ^js doc) fallback)
     :clj fallback))

(defn- span-text [[a b]]
  (if (= a b) (str a) (str a "–" b)))

(defn- page-label [labels page]
  (when (and page (<= 1 page (count labels)))
    (get labels (dec page))))

(e/defn Action [label accessible disabled? run!]
  (e/for [[t _] (forms/Button! ::action :class "btn btn-sm btn-secondary"
                  :label label :aria-label accessible :disabled disabled?)]
    (e/on-unmount run!)
    (t)))

(defn open-document! [key digest !document]
  #?(:cljs
     (pages/open! key @viewer/!loaded-doc-id @viewer/!pdf-doc digest
       #(-> (vendor/ensure! :pdf-js) (.then (fn [_] (.-pdfjsLib js/window))))
       #(reset! !document {:doc %})
       (fn [_] (reset! !document {:failed? true})))
     :clj (fn [] nil)))

(defn paint! [node doc page zoom !status]
  #?(:cljs (pages/render! doc node page zoom
             #(reset! !status :ready) (fn [_] (reset! !status :failed)))
     :clj (fn [] nil)))

(defn open-inspection-menu! [event subject inspect!]
  ;; A draft has no schedule ID. Keep the browser's text-editing commands
  ;; in the fields and never offer Viewer mutations on the preview canvas.
  #?(:cljs (when-not (.closest (.-target event) "input,textarea")
             (menu/open-menu! event {:kind :chapter-preview :subjects [subject]
                                     :surface {:inspect! inspect!}})))
  nil)

(e/defn PageImage [doc page zoom inspect!]
  (let [!attempt (atom 0)]
    ;; A new request gets a fresh canvas. Unmount cancels the old PDF.js task
    ;; before any late result can become visible in the new frame.
    (e/for-by identity [request [[doc page zoom (e/watch !attempt)]]]
      (let [[pdf n scale] request
            !status (atom :loading)
            status (e/watch !status)]
        (dom/div
          (dom/props {:class "chapter-sheet" :tabindex 0
                      :role "region" :aria-label (str "Preview of PDF page " n)})
          (dom/On "contextmenu" #(open-inspection-menu! % {:page n} inspect!) nil)
          (dom/element "canvas"
            (dom/props {:role "img" :aria-label (str "PDF page " n)
                        :hidden (not= status :ready)
                        :style {:width (str scale "%")}})
            (let [dispose (paint! dom/node pdf n scale !status)]
              (e/on-unmount dispose)))
          (when (= status :loading)
            (dom/p (dom/text "Rendering page…")))
          (when (= status :failed)
            (dom/p (dom/props {:role "alert"})
              (dom/text "Could not show this page. Continue by page number or retry."))
            (Action "Retry" (str "Retry PDF page " n) false #(swap! !attempt inc))))))))

(e/defn Inspection [doc book rows current labels]
  (let [{:keys [start end]} current
        !page (atom start)
        page (e/watch !page)
        !zoom (atom 100)
        zoom (e/watch !zoom)
        at-cut? (= page start)]
    (dom/div
      (dom/props {:class "chapter-inspection"})
      (dom/div
        (dom/props {:class "chapter-actions"})
        (Action "Previous page" "Previous page" (= 1 page) #(swap! !page dec))
        (Action "Next page" "Next page" (= (:total book) page) #(swap! !page inc))
        (Action "Chapter end" "Chapter end" (= end page) #(reset! !page end))
        (Action "Back to divider" "Back to divider" at-cut? #(reset! !page start))
        (Action "−" "Zoom out of preview" (= zoom 50) #(swap! !zoom - 25))
        (dom/span (dom/text (str zoom "%")))
        (Action "+" "Zoom in on preview" (= zoom 300) #(swap! !zoom + 25)))
      (dom/div
        (dom/props {:class (if at-cut? "chapter-pair" "chapter-single")})
        (e/for-by first [[n caption] (chapter/inspection rows current page)]
          (dom/div
            (dom/props {:class "chapter-side"})
            (when (and at-cut? (= n start))
              (dom/strong (dom/props {:class "chapter-cut"}) (dom/text "Divider")))
            (dom/div (dom/props {:dir "auto" :aria-live "polite"})
              (dom/text (str (when n (str "PDF " n
                                        (when-let [label (page-label labels n)] (str " (" label ")"))
                                        " · ")) caption)))
            (when n (PageImage doc n zoom #(reset! !page start)))))))))

(defn schedule-days []
  ;; Wake at local midnight, including on short and long daylight-saving days.
  #?(:clj
     (let [zone (java.time.ZoneId/systemDefault)
           today (java.time.LocalDate/now zone)]
       (->> (m/ap
              (loop [day today]
                (let [midnight (-> (.plusDays day 1) (.atStartOfDay zone) .toInstant .toEpochMilli)]
                  (m/? (m/sleep (max 1 (- midnight (System/currentTimeMillis)))))
                  (let [next-day (java.time.LocalDate/now zone)]
                    (m/amb (str next-day) (recur next-day))))))
         (m/reductions (fn [_ day] day) (str today))
         (m/relieve {})))
     :cljs nil))

(e/defn ChapterDates [!state book n plan]
  (let [{:keys [id deadline override suggested first-learn shared? date-error]} plan]
    (dom/div
      (dom/props {:class "chapter-actions chapter-dates"})
      (dom/label
        (dom/text "Deadline")
        (e/for [[t edit] (forms/Input! :override (or override deadline "") :type "date"
                           :aria-label (str "Deadline for row " n) :class "input")]
          (case (swap! !state chapter/correct book id {:override (not-empty (:override edit))}) (t))))
      (dom/label
        (dom/text "Reviews/day")
        (e/for [[t edit] (forms/Input! :capacity (:capacity plan) :class "input" :size 5
                           :inputmode "numeric" :aria-label (str "Daily review capacity for row " n))]
          (case (swap! !state chapter/correct book id edit) (t))))
      (when-let [error (:capacity-error plan)]
        (dom/span (dom/props {:role "alert"}) (dom/text error)))
      (when override
        (Action (str "Use " suggested) (str "Use automatic deadline for row " n) false
          #(swap! !state chapter/correct book id {:override nil})))
      (when shared? (dom/strong (dom/text "Shared deadline")))
      (when first-learn (dom/span (dom/text (str "First Learn date " first-learn))))
      (when date-error (dom/span (dom/props {:role "alert"}) (dom/text date-error))))))

(e/defn ChapterRow [!state book i row labels repairing? current? plan]
  (let [{:keys [id title included? from to start end length error parent]} row
        n (inc i)
        first-label (page-label labels start)
        last-label (page-label labels end)]
    (dom/div
      (dom/props {:class (str "chapter-row" (when current? " chapter-current"))})
      (dom/On "contextmenu"
        #(open-inspection-menu! % {:row id} (fn [] (swap! !state chapter/inspect id))) nil)
      (let [edits (e/amb
                    (forms/Checkbox! :included? included? :aria-label (str "Include " title))
                    (forms/Input! :title title :as :textarea :rows 1 :class "input" :dir "auto"
                      :aria-label (str "Name of row " n))
                    (forms/Input! :from from :class "input" :inputmode "numeric"
                      :aria-label (str "Start of row " n))
                    (forms/Input! :to to :class "input" :inputmode "numeric"
                      :aria-label (str "End of row " n)))]
        (e/for [[token edit] (e/diff-by first (e/as-vec edits))]
          (case (swap! !state chapter/correct book id edit) (token))))
      (dom/span (dom/text (str "Row " n (when length (str " · " length (if (= 1 length) " page" " pages"))))))
      (when (seq parent)
        (dom/small (dom/props {:dir "auto"}) (dom/text parent)))
      (when (or first-label last-label)
        (dom/small (dom/text (str "Page labels " first-label " – " last-label))))
      (dom/div
        (dom/props {:class "chapter-actions"})
        (e/for [[t _] (forms/Button! ::inspect :class "btn btn-sm btn-secondary"
                        :aria-pressed (str current?) :aria-label (str "Inspect " title)
                        :label (if current? "Inspecting" "Inspect"))]
          (case (swap! !state chapter/inspect id) (t)))
        (if repairing?
          (when (not= :front id)
            (when-let [duplicate (:duplicate-of row)]
              (let [other (:id duplicate)
                    prior (:title duplicate)]
                (Action (str "Merge, keep “" prior "”") (str "Merge row " n " and keep " prior) false
                  #(swap! !state chapter/restructure book other [:merge-start id]))
                (Action (str "Merge, keep “" title "”") (str "Merge row " n " and keep " title) false
                  #(swap! !state chapter/restructure book id [:merge-start other]))))
            (Action "Omit start" (str "Omit start for " title) false
              #(swap! !state chapter/correct book id {:omit? true})))
          (Action "Remove" (str "Remove " title " and leave a gap") false
            #(swap! !state chapter/restructure book id :remove))))
      (when plan (ChapterDates !state book n plan))
      (when error
        (dom/div (dom/props {:role "alert"})
          (dom/text (str "Row " n ". " error)))))))

(e/defn Divider [!state book row previous following valid?]
  (let [{:keys [id title from start end]} row
        !split (atom "")
        split (e/watch !split)
        page (when (re-matches #"[0-9]+" split) (parse-long split))
        inside? (and valid? page (< start page (inc end)))]
    (dom/div
      (dom/props {:class "chapter-divider"})
      (dom/strong (dom/props {:dir "auto"})
        (dom/text (str "Inspecting " title (when valid? (str " · PDF " (span-text [start end]))))))
      (dom/div
        (dom/props {:class "chapter-actions"})
        (Action "One page earlier" "One page earlier" (not (and valid? (chapter/can-step? previous row -1)))
          #(swap! !state chapter/step book id -1))
        (dom/label (dom/text "Divider page")
          (e/for [[t change] (forms/Input! :from from :class "input" :inputmode "numeric"
                               :aria-label "Divider page")]
            (case (swap! !state chapter/correct book id change) (t))))
        (Action "One page later" "One page later" (not (and valid? (chapter/can-step? previous row 1)))
          #(swap! !state chapter/step book id 1)))
      (when (:error row)
        (dom/p (dom/props {:role "alert"}) (dom/text (:error row))))
      (when valid?
        (dom/div
          (dom/props {:class "chapter-actions"})
          (when (< start end)
            (dom/label (dom/text "New divider")
              (e/for [[t change] (forms/Input! :split split :class "input" :inputmode "numeric"
                                   :aria-label "New divider")]
                (case (reset! !split (:split change)) (t))))
            (Action "Split here" (str "Split here in " title) (not inside?)
              (fn [] (reset! !split "") (swap! !state chapter/restructure book id [:split page])))
            (when (and (seq split) (not inside?))
              (dom/small (dom/props {:role "alert"})
                (dom/text (str "Enter a page from " (inc start) " to " end ".")))))
          (when (= (inc end) (:start following))
            (Action "Merge with next" (str "Merge with next chapter, " (:title following)) false
              #(swap! !state chapter/restructure book id :merge))))))))

(e/defn Strip [rows total current skipped]
  (dom/div
    (dom/props {:class "chapter-strip" :aria-hidden "true"})
    (e/for-by :id [row rows]
      (dom/div
        (dom/props {:class (str (when (and (:included? row) (not (contains? skipped row))) "chapter-included")
                             (when (= current (:id row)) " chapter-marked"))
                    :style {:left (str (* 100 (/ (dec (:start row)) total)) "%")
                            :width (str (* 100 (/ (:length row) total)) "%")}})))))

(defn- chapter-names [rows]
  (str/join ", " (map #(str (:title %) " (" (span-text [(:start %) (:end %)]) ")") rows)))

(e/defn Overlaps [!state book result]
  (let [{:keys [intersections skipped kept archived unresolved]} result]
    (when (seq intersections)
      (dom/div
        (dom/h4 (dom/text "Existing schedules"))
        (dom/p (dom/text "Keep preserves the schedule and any repetitions. Archive pauses any repetitions. A replacement starts with fresh Learn history."))
        (dom/div
          (e/for-by :id [plan intersections]
            (let [{:keys [id title start end deadline choice affected exact? repetitions?]} plan
                  label (str (or title "PDF pages") " " (span-text [start end])
                          (when (:open-ended? plan) " (to the end)") " · Due " deadline)]
              (dom/div
                (e/for [[t edit] (fields/RadioGroup! :choice (some-> choice name)
                                   [["keep" "Keep"] ["archive" "Archive"]]
                                   (str "chapter-plan-" id) label)]
                  (case (swap! !state chapter/choose book id (keyword (:choice edit))) (t)))
                (dom/p
                  (dom/text (str (chapter-names affected) ". "
                              (if exact?
                                "Exact match. Keep skips the proposed chapter. "
                                "Keep may count shared pages twice. ")
                              (when-not repetitions? "No Learn item for this ordinary schedule. ")))
                  (dom/a
                    (dom/props {:href (str "/schedule/" id) :target "_blank" :rel "noopener"})
                    (dom/text (str "Edit existing schedule " id))))))))
        (dom/div
          (dom/props {:role "status"})
          (dom/p (dom/text (str "New schedules (" (count (:new result)) ")"
                              (when (seq (:new result)) (str " · " (chapter-names (:new result)))))))
          (dom/p (dom/text (str "Skipped matches (" (count skipped) ")"
                              (when (seq skipped) (str " · " (chapter-names skipped))))))
          (dom/p (dom/text (str "Kept " (count kept) " · Archived " (count archived)
                              (when (seq unresolved)
                                (str " · Choose Keep or Archive for " (count unresolved) " remaining.")))))
          (dom/div
            (e/for-by :id [plan (filter :choice intersections)]
              (dom/p (dom/text (str (if (= :keep (:choice plan)) "Keep " "Archive ")
                                 (or (:title plan) "PDF pages") " "
                                 (span-text [(:start plan) (:end plan)]) " · Due " (:deadline plan))))))
          (when (empty? (:new result))
            (dom/p (dom/text "No new chapters remain."))))))))

(defn estimate-reviews [user-id root plans]
  #?(:clj
     (try
       (schedule/chapter-reviews user-id root plans)
       (catch InterruptedException ex (throw ex))
       (catch Exception _ {}))
     :cljs nil))

(defn- approximate [x]
  (if (< 0 x 0.5) "under 1" (str "≈" (Math/round (double x)))))

(defn- review-label [status load]
  (case status
    :ok (if (some? load)
          (str "peak " (approximate (fc/peak-daily-load load)) " reviews/day")
          "review estimate unavailable")
    :no-config "no cached Anki configuration"
    :no-cards "no pushed cards"
    :incomplete "missing Anki card data"
    :stale "stale Anki data from before today or missing a timestamp"
    :limited "projection limit reached"
    "review estimate unavailable"))

(e/defn ReviewWork [user-id root result dates today]
  (let [plans (:chapters dates)
        request (mapv #(select-keys % [:id :start :end :daily-capacity :deadline]) plans)]
    ;; Replace the forecast frame on edits, so a late reply cannot describe
    ;; another proposal. Keep the editable rows outside that frame.
    (e/for-by identity [[_day ranges] [[today request]]]
      (let [estimates (peek (e/as-vec (e/server (e/Offload #(estimate-reviews user-id root ranges)))))]
        (dom/div
          (dom/props {:role "status"})
          (if (nil? estimates)
            (dom/text "Estimating reviews…")
            (let [{:keys [statuses peak daily-load partial?]} (chapter/review-work result estimates)]
              (dom/p
                (dom/text
                  (if (some? peak)
                    (str (if partial? "Partial estimate for reliable chapters only" "Combined estimate for new chapters")
                      " · " (approximate (get daily-load 0 0)) " reviews today · peak "
                      (approximate peak) " reviews/day")
                    "Combined review estimate unavailable. You can still plan pages.")))
              (dom/ul
                (e/for-by :id [plan plans]
                  (let [{:keys [id title daily-capacity]} plan
                        status (get statuses id)
                        estimate (get estimates id)]
                    (dom/li
                      (dom/text (str title " · " daily-capacity " reviews/day · "
                                  (when (= :overlap status) "overlap with an existing schedule · ")
                                  (review-label (:status estimate) (:daily-load estimate))
                                  (when (not= :ok status) " · excluded from estimate"))))))))))))))

;; Keep the approved request outside the route and Electric frame. Only a
;; pending write is mirrored to this tab's storage, never an open preview.
(defonce ^:private !dialogs (atom {}))

(defn storage-key [uid] (str "freememo.chapter-confirmation." uid))

(defn dialog-atom [uid]
  #?(:cljs
     (or (get @!dialogs uid)
       (let [pending (try
                       (some-> (.getItem js/sessionStorage (storage-key uid)) reader/read-string)
                       (catch :default _ nil))
             !dialog (atom pending)]
         (swap! !dialogs assoc uid !dialog)
         !dialog))
     :clj nil))

(defn save-pending! [uid pending]
  #?(:cljs
     (do
       (try
         (.setItem js/sessionStorage (storage-key uid) (pr-str pending))
         (catch :default _ nil)) ; Private browsing can disable storage. The atom survives reconnects.
       (reset! (dialog-atom uid) pending))
     :clj nil))

(defn submit! [uid state proposal]
  #?(:cljs (save-pending! uid (chapter/submit @(dialog-atom uid) state proposal))
     :clj nil))

(defn pending-request [{:keys [phase receipt request]}]
  (case phase
    :saving request
    :undoing {:undo-id (:undo-id receipt)}
    nil))

(defn settle! [uid request result]
  #?(:cljs
     (let [!dialog (dialog-atom uid)]
       (when (= request (pending-request @!dialog))
         (try (.removeItem js/sessionStorage (storage-key uid))
              (catch :default _ nil))
         (let [session (dissoc @!dialog :hidden?)]
           (reset! !dialog
             (if (:undo-id request)
               (assoc session :phase (if (:ok? result) :undone :created) :error (:error result))
               (chapter/settle session result))))))
     :clj nil))

(defn confirm! [uid request]
  #?(:clj
     (let [run (try
                 (activity/start! uid "split-chapters" (:confirmation-id request)
                   {:phase "Creating chapter schedules"})
                 (catch Exception _ nil))
           result (schedule/create-chapters! uid request)]
       (when run
         (try
           (activity/terminate! uid run (if (:ok result) "success" "failure")
             {:error (:error result)})
           (catch Exception _ nil)))
       result)
     :cljs nil))

(e/defn Confirmation [user-id state book review]
  (let [{:keys [result dates draft proposal]} review
        {:keys [selected gaps unassigned new]} result
        n (count new)
        label (str "Create " n (if (= n 1) " schedule" " schedules"))]
    (when (some? selected)
      (dom/p
        (dom/props {:role "status" :tabindex 0})
        (dom/text (str selected " of " (:total book) " pages selected. "
                    unassigned " unassigned"
                    (when (seq gaps) (str " (" (str/join ", " (map span-text gaps)) ")"))
                    ". Pages outside this split may already be scheduled elsewhere. "
                    n (if (= n 1) " schedule" " schedules") " and " n
                    (if (= n 1) " independent Learn item." " independent Learn items."))))
      (when (:valid? dates)
        (dom/ul
          (e/for-by :id [row (:chapters dates)]
            (dom/li
              (dom/text (str (chapter-names [row]) " · Due " (:deadline row)
                          " · First Learn date " (:first-learn row)
                          " · " (:daily-capacity row) " reviews/day")))))))
    (dom/p (dom/text "The original PDF stays unchanged. The whole PDF can still appear in Learn, so you may study these pages twice."))
    (e/for [[t _] (forms/Button! ::create :label label :class "btn btn-primary" :disabled (nil? proposal))]
      ;; Pin even unedited ranges while a fresh inventory or outline loads on retry.
      (e/on-unmount #(submit! user-id (assoc state :custom draft :touched? true) proposal))
      (t))))

(e/defn Corrections [user-id !state state book review today doc]
  (let [{:keys [result dates]} review
        {:keys [rows selected holes]} result
        finish (or (:finish state) "")
        by-id (into {} (map (juxt :id identity) (:chapters dates)))
        unused (:unused-days dates)
        total (:total book)
        valid? (some? selected)
        current (chapter/current-row state rows)
        i (first (keep-indexed #(when (= current %2) %1) rows))
        repairing? (boolean (some :boundary-error rows))]
    (dom/div
      (dom/On "focusout" (fn [_] (swap! !state dissoc :field) nil) nil)
      (dom/div
        (dom/props {:class "chapter-actions"})
        (Action "Undo correction" "Undo correction" (nil? (:undo state))
          #(swap! !state chapter/undo))
        (when (seq (:levels (:outline state)))
          (Action "Reset to outline" "Reset to outline" false
            #(swap! !state chapter/reset-outline)))
        (dom/div
          (dom/props {:style {:display "contents"}})
          (e/for-by identity [[a b] holes]
            (let [label (str "Add chapter " (span-text [a b]))]
              (Action label label false #(swap! !state chapter/restructure book nil [:add a b]))))))
      (dom/div
        (dom/props {:class "chapter-dates"})
        (dom/label
          (dom/text "Finish date")
          (e/for [[t edit] (forms/Input! :finish finish :type "date" :min today
                             :aria-label "Finish date" :class "input")]
            (case (swap! !state merge edit) (t))))
        (dom/p (dom/props {:class "hint"})
          (dom/text (str "Starting " today ", chapters with more pages left to finish get more time. "
                      "Learn dates show when repetitions begin. Each forecast uses current progress.")))
        (when (seq (:chapters dates))
          (dom/p (dom/props {:class "hint"})
            (dom/text "Each daily capacity estimates one plan’s share of the same study time. Adjust reviews/day beside each deadline. Estimates use today’s cached Anki data through each deadline.")))
        (when (and (seq finish) (:finish-error dates))
          (dom/p (dom/props {:role "alert"}) (dom/text (:finish-error dates))))
        (when (and unused (pos? unused))
          (dom/p (dom/props {:role "status"})
            (dom/text (str unused (if (= 1 unused) " unused day" " unused days")
                        " after the last deadline.")))))
      (when valid?
        (Strip rows total (:id current) (set (:skipped result)))
        (dom/small (dom/text "The outline marks the chapter you’re inspecting. Stripes show pages left out.")))
      (dom/div
        (e/for-by :id [row (when current [current])]
          (Divider !state book row (get rows (dec i)) (get rows (inc i)) valid?)))
      (dom/div
        (dom/props {:class "chapter-panes"})
        (dom/div
          (dom/props {:style {:display "contents"}})
          (e/for-by (juxt :id :start :end) [row (when (and valid? current doc) [current])]
            (Inspection doc book rows row (:labels (:outline state)))))
        (dom/div
          (dom/props {:class "chapter-list" :style {:grid-column (when-not (and valid? current doc) "1 / -1")}})
          (dom/p (dom/text "Include · Name · First PDF page · Last PDF page"))
          (dom/div
            (e/for [[index row] (e/diff-by (comp :id second) (map-indexed vector rows))]
              (ChapterRow !state book index row (:labels (:outline state)) repairing? (= current row) (get by-id (:id row)))))))
      (when valid?
        (Overlaps !state book result)
        (when (:valid? dates)
          (ReviewWork user-id (:root book) result dates today)))
      (Confirmation user-id state book review))))

(e/defn ChapterPreview [user-id book doc initial]
  (let [!state (atom initial)
        !attempt (atom 0)
        state (e/watch !state)
        {:keys [input pending]} state
        {:keys [mode text]} (or pending input)
        starts? (= mode "starts")
        today (e/server (e/input (schedule-days)))
        opened-on (e/snapshot today)
        review (chapter/review book state today)
        {:keys [draft result]} review]
    (e/for-by identity [_request [[doc (e/watch !attempt)]]]
      (let [cleanup (detect! doc book !state)]
        (e/on-unmount cleanup)))
    (when-not (:error result)
      (OutlineControls !state state !attempt doc))
    (if (:error result)
      (dom/p (dom/props {:role "alert"}) (dom/text (:error result)))
      (dom/div
        (dom/props {:class "chapter-entry"})
        (dom/label
          (dom/text "Input mode")
          (e/for [[t edit] (fields/Select! :mode mode [["starts" "Chapter starts"] ["ranges" "Page ranges"]]
                             :aria-label "Input mode" :class "input")]
            (case (swap! !state chapter/change-input edit) (t))))
        (dom/label
          (dom/text (if starts? "Chapter starts" "Page ranges"))
          (e/for [[t edit] (forms/Input! :text text :class "input"
                             :aria-label (if starts? "Chapter starts" "Page ranges"))]
            (case (swap! !state chapter/change-input edit) (t))))))
    (when-not (:error result)
      (dom/p (dom/props {:class "hint"})
        (dom/text (if starts?
                    "Example 7, 25, 60. Count physical PDF pages from 1."
                    "Example 7–24, 30–59, 65–100. Count from 1 and include both ends."))))
    (when pending
      (dom/div
        (dom/p (dom/text "Replace your edited rows with the new input?"))
        (e/for [[t _] (forms/Button! ::keep :class "btn btn-secondary" :label "Keep edits")]
          (e/on-unmount #(swap! !state chapter/keep-edits))
          (t))
        (e/for [[t _] (forms/Button! ::replace :class "btn btn-secondary" :label "Replace edited rows")]
          (e/on-unmount #(swap! !state chapter/replace-rows))
          (t))))
    (when (and (:finish state) (not= opened-on today))
      (dom/p (dom/props {:role "alert"})
        (dom/text "A new day has started. Check the updated deadlines and first Learn dates before confirming.")))
    (when (and (or (some? draft) (:undo state)) (not (:error result)))
      (Corrections user-id !state state book review today doc))))

(e/defn DocumentPreview [user-id source key initial]
  (let [!document (atom nil)
        !attempt (atom 0)
        {:keys [doc failed?]} (e/watch !document)
        total (physical-count doc (:total source))]
    (e/for-by identity [_attempt [(e/watch !attempt)]]
      (let [dispose (open-document! key (:pdf-digest source) !document)]
        (e/on-unmount dispose)))
    (dom/h4 (dom/text (str (:title source) " · " total (if (= total 1) " page" " pages"))))
    (when (and (nil? doc) (not failed?))
      (dom/p (dom/text "Waiting for the PDF. You can enter page numbers now.")))
    (when failed?
      (dom/p (dom/props {:role "alert"})
        (dom/text "Could not load the PDF. You can still edit page numbers."))
      (Action "Retry" "Retry loading PDF" false
        (fn [] (reset! !document nil) (swap! !attempt inc))))
    (ChapterPreview user-id (assoc source :total total) doc initial)))

(defn run-request! [uid request]
  #?(:clj (if-let [id (:undo-id request)]
            (undo/undo-entry! uid id)
            (confirm! uid request))
     :cljs nil))

(e/defn Receipt [user-id session]
  (let [receipt (:receipt session)
        skipped (set (map :start (:skipped receipt)))
        created (remove #(skipped (:start %)) (:chapters (:request session)))]
    (dom/p
      (dom/props {:role "status" :tabindex -1})
      (e/snapshot (modal/focus-on-mount! dom/node))
      (dom/text (str "Created " (count created) (if (= 1 (count created)) " schedule." " schedules.")
                  " Each chapter repeats independently in Learn.")))
    (dom/ul
      (e/for-by first [[id chapter] (mapv vector (:created receipt) created)]
        (dom/li
          (dom/a
            (dom/props {:href (str "/schedule/" id) :target "_blank" :rel "noopener"})
            (dom/text (str "Open " (chapter-names [chapter])))))))
    (when (:undo-id receipt)
      (dom/p (dom/text "Undo archives these chapters and restores any schedules this split archived. Your reviews and page edits stay saved."))
      (when-let [error (:error session)]
        (dom/p (dom/props {:role "alert"}) (dom/text error)))
      (e/for [[t _] (forms/Button! ::undo-split :label "Undo split" :class "btn btn-secondary")]
        (e/on-unmount #(save-pending! user-id (assoc session :phase :undoing :error nil)))
        (t)))))

(e/defn ChapterDialog [user-id session close!]
  (let [{:keys [root version phase error request]} session]
    (dom/div
      (dom/props {:class "modal-backdrop"})
      (modal/ModalEscape close! "Split into chapters")
      (dom/div
        (dom/props {:class "modal-content chapter-preview"})
        (dom/h3 (dom/text "Split into chapters"))
        (case phase
          :created (Receipt user-id session)
          :undoing (dom/p (dom/props {:role "status"}) (dom/text "Undoing split…"))
          :undone (dom/p
                    (dom/props {:role "status" :tabindex -1})
                    (e/snapshot (modal/focus-on-mount! dom/node))
                    (dom/text "Split undone. Chapter reviews and page edits are preserved."))
          :saving (dom/p
                    (dom/props {:role "status" :tabindex -1})
                    (e/snapshot (modal/focus-on-mount! dom/node))
                    (dom/text "Creating chapter schedules… You can follow progress in Activity."))
          (do
            (when error
              (dom/p
                (dom/props {:role "alert" :tabindex -1})
                (e/snapshot (modal/focus-on-mount! dom/node))
                (dom/text (str error " Review the refreshed preview before confirming again."))))
            (let [!attempt (atom 0)]
              (e/for-by identity [_attempt [(e/watch !attempt)]]
                (let [source (peek (e/as-vec (e/server (e/Offload #(inventory user-id root)))))]
                  (cond
                    (nil? source) (dom/p (dom/text "Checking pages…"))
                    (:error source)
                    (do
                      (dom/p (dom/props {:role "alert"}) (dom/text (:error source)))
                      (Action "Refresh preview" "Refresh preview" false #(swap! !attempt inc)))
                    :else
                    (let [changed? (and request (not= (:source-version request) (:source-version source)))
                          key (str root "?v=" (if changed? (:source-version source) (or version (:version source) 0)))]
                      (DocumentPreview user-id source key (chapter/resume source session)))))))
            (dom/p (dom/props {:class "hint"})
              (dom/text "Cancel leaves Schedule and Learn unchanged."))))
        (e/for [[t _] (forms/Button! ::close :label (case phase :created "Close" :undone "Close" :saving "Hide" :undoing "Hide" "Cancel")
                        :class "btn btn-secondary")]
          (e/on-unmount close!)
          (t))))))

(defn close-dialog! [!dialog]
  (swap! !dialog #(when (pending-request %) (assoc % :hidden? true))))

(e/defn ConfirmationOwner [user-id]
  (e/client
    (let [!dialog (dialog-atom user-id)
          session (e/watch !dialog)
          request (pending-request session)]
      (when (and session (not (:hidden? session)))
        (ChapterDialog user-id session #(close-dialog! !dialog)))
      ;; Hiding the dialog and navigating leave this frame intact. A new
      ;; connection mounts it again with the very same approved request.
      (let [[t ?error] (e/Token request)]
        (when t
          (let [result (e/server (e/Offload #(run-request! user-id request)))]
            (when result
              (e/on-unmount #(settle! user-id request result))
              (t))))))))

;; Quill remembers its range across blur. PDF.js uses the live DOM selection,
;; which clicking a button or typing in the palette can collapse.
(defn remember-selection! [!range]
  #?(:cljs (reset! !range
             (when-let [[selection] (util/selection-root ".pdfViewer")]
               (.cloneRange (.getRangeAt selection 0))))
     :clj nil))

(defn watch-opener! [!range]
  #?(:cljs
     (let [capture (fn [event]
                     (let [target (.-target event)]
                       (when (or (.closest target ".toolbar-overflow-trigger")
                               (and (.closest target ".chapter-opener")
                                 (not (.closest target ".toolbar-overflow-panel"))))
                         (remember-selection! !range))))]
       (.addEventListener js/document "pointerdown" capture true)
       (fn [] (.removeEventListener js/document "pointerdown" capture true)))
     :clj (fn [] nil)))

(defn restore-selection! [!range]
  #?(:cljs
     (when-let [r @!range]
       (reset! !range nil)
       (when (and (.. r -commonAncestorContainer -isConnected) (not (.-collapsed r)))
         (let [selection (.getSelection js/window)]
           (.removeAllRanges selection)
           (.addRange selection r))))
     :clj nil))

(defn launch! [!dialog root version]
  (swap! !dialog #(if (pending-request %)
                    (dissoc % :hidden?)
                    {:root root :version version :phase :review})))

(defn open-preview! [!open root version]
  ;; Let the palette restore its opener before ModalEscape captures focus.
  #?(:cljs (js/requestAnimationFrame #(launch! !open root version))
     :clj nil))

(e/defn ChapterOwner [user-id root version]
  (e/client
    (let [!open (dialog-atom user-id)
          !range (atom nil)
          cleanup (watch-opener! !range)]
      (e/on-unmount cleanup)
      (when (e/watch palette/!open?)
        (remember-selection! !range))
      (bus/publish-invoker! :split-chapters #(open-preview! !open root version))
      (e/on-unmount #(bus/retract-invoker! :split-chapters))
      (when (= root (:root (e/watch !open)))
        (e/on-unmount #(restore-selection! !range))))))

(e/defn ChapterLauncher [launch!]
  (e/client
    (e/for [[t _] (forms/Button! ::open :class "btn btn-sm btn-secondary chapter-opener"
                    :label "Split into chapters…")]
      (case (launch!) (t)))))

(e/defn ChapterButton []
  (ChapterLauncher #(bus/dispatch! :split-chapters)))

(defn schedule-source [user-id root]
  #?(:clj
     (try
       (store/source-status user-id root)
       (catch Exception _ :unavailable))
     :cljs nil))

(e/defn ScheduleChapterButton [user-id selected]
  (e/client
    ;; Eligibility belongs to this selection. The confirmed request outlives it.
    (e/for-by identity [root (when selected [selected])]
      (let [!dialog (dialog-atom user-id)
            status (peek (e/as-vec (e/server (e/Offload #(schedule-source user-id root)))))]
        (case status
          :empty (dom/p (dom/text "This PDF has no schedulable pages."))
          :unavailable (dom/p (dom/text "This PDF is unavailable for splitting."))
          :available (ChapterLauncher #(launch! !dialog root nil))
          nil)))))
