(ns freememo.chapter-dialog
  "Read-only PDF chapter preview. All edits live in the dialog's client frame."
  (:require [clojure.string :as str]
            [hyperfiddle.electric3 :as e]
            [hyperfiddle.electric-dom3 :as dom]
            [hyperfiddle.electric-forms5 :as forms]
            [freememo.forms-ext :as fields]
            [freememo.chapter-preview :as chapter]
            #?(:cljs [freememo.chapter-outline :as outline])
            [freememo.command-bus :as bus]
            [freememo.command-palette :as palette]
            [freememo.util :as util]
            [freememo.modal-shell :as modal]
            [freememo.pdf-viewer :as viewer]
            #?(:clj [freememo.db :as db])))

(defn inventory [user-id root]
  #?(:clj
     (try
       (let [topic (db/get-topic-for-user user-id root)]
         (if (and (= "pdf" (:topics/kind topic)) (nil? (:topics/parent_id topic))
               (db/topic-file-exists? root))
           (let [pages (into #{} (comp (map :page-number) (filter pos-int?))
                         (db/get-schedule-pages user-id root nil nil))]
             {:title (or (:topics/title topic) "Untitled PDF")
              :total (reduce max 0 pages) :pages pages})
           {:error "This PDF is unavailable."}))
       (catch Exception _
         {:error "The page list is unavailable. Close the preview and try again."}))
     :cljs nil))

(defn detect! [doc book !state _attempt]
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
    (cond
      (or (nil? doc) (:loading? state))
      (dom/p (dom/text (if doc "Reading bookmarks…" "Waiting for the PDF. You can enter page numbers now.")))
      failed?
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

(e/defn ChapterRow [!state i row labels outline?]
  (let [{:keys [id title included? from to start end length error parent]} row
        n (inc i)
        first-label (page-label labels start)
        last-label (page-label labels end)]
    (dom/div
      (dom/props {:class "chapter-row"})
      (let [edits (e/amb
                    (forms/Checkbox! :included? included? :aria-label (str "Include " title))
                    (forms/Input! :title title :class "input" :dir "auto"
                      :aria-label (str "Name of row " n))
                    (forms/Input! :from from :class "input" :inputmode "numeric"
                      :aria-label (str "Start of row " n))
                    (forms/Input! :to to :class "input" :inputmode "numeric"
                      :aria-label (str "End of row " n)))]
        (e/for [[token edit] (e/diff-by first (e/as-vec edits))]
          (case (swap! !state update-in [:edits id] merge edit) (token))))
      (dom/span (dom/text (str "Row " n (when length (str " · " length (if (= 1 length) " page" " pages"))))))
      (when (seq parent)
        (dom/small (dom/props {:dir "auto"}) (dom/text parent)))
      (when (and outline? (not= :front id))
        (dom/small
          (e/for [[t _] (forms/Button! ::omit :label "Omit start" :class "btn btn-sm btn-secondary"
                          :aria-label (str "Omit start for " title))]
            (e/on-unmount #(swap! !state assoc-in [:edits id :omit?] true))
            (t))))
      (when (or first-label last-label)
        (dom/small (dom/text (str "Page labels " first-label " – " last-label))))
      (when error
        (dom/div (dom/props {:role "alert"})
          (dom/text (str "Row " n ". " error)))))))

(e/defn ChapterPreview [book doc]
  (let [!state (atom chapter/initial-state)
        !attempt (atom 0)
        cleanup (detect! doc book !state (e/watch !attempt))
        state (e/watch !state)
        {:keys [input pending outline]} state
        {:keys [mode text]} (or pending input)
        total (:total book)
        starts? (= mode "starts")
        draft (chapter/draft book state)
        result (chapter/preview book draft)]
    (e/on-unmount cleanup)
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
          (e/on-unmount #(swap! !state dissoc :pending))
          (t))
        (e/for [[t _] (forms/Button! ::replace :class "btn btn-secondary" :label "Replace edited rows")]
          (e/on-unmount #(swap! !state chapter/replace-rows))
          (t))))
    (when (seq (:rows result))
      (dom/div
        (dom/props {:class "chapter-list"})
        (dom/p (dom/text "Include · Name · First PDF page · Last PDF page"))
        (e/for [[i row] (e/diff-by (comp :id second) (map-indexed vector (:rows result)))]
          (ChapterRow !state i row (:labels outline) (seq (:depth input)))))
      (when-some [selected (:selected result)]
        (dom/p
          (dom/props {:role "status"})
          (dom/text (str selected " of " total " pages selected. "
                      (:unassigned result) " unassigned"
                      (when (seq (:gaps result))
                        (str " (" (str/join ", " (map span-text (:gaps result))) ")")) ".")))))))

(e/defn ChapterDialog [user-id root version close!]
  (e/client
    (dom/div
      (dom/props {:class "modal-backdrop"})
      (modal/ModalEscape close! "Split into chapters")
      (dom/div
        (dom/props {:class "modal-content chapter-preview"})
        (dom/h3 (dom/text "Split into chapters"))
        (let [source (e/server (e/Offload #(inventory user-id root)))
              doc (when (= (str root "?v=" version) (e/watch viewer/!loaded-doc-id))
                    (e/watch viewer/!pdf-doc))]
          (if source
            (let [total (physical-count doc (:total source))]
              (when (:title source)
                (dom/h4 (dom/text (str (:title source) " · " total " pages"))))
              (if (:error source)
                (dom/p (dom/props {:role "alert"}) (dom/text (:error source)))
                (ChapterPreview (assoc source :total total) doc)))
            (dom/p (dom/text "Checking pages…"))))
        (dom/p (dom/props {:class "hint"})
          (dom/text "Preview only. Your PDF, Schedule and Learn stay unchanged."))
        (e/for [[t _] (forms/Button! ::cancel :label "Cancel" :class "btn btn-secondary")]
          (e/on-unmount close!)
          (t))))))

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

(defn open-preview! [!open root version]
  ;; Let the palette restore its opener before ModalEscape captures focus.
  #?(:cljs (js/requestAnimationFrame #(reset! !open [root version]))
     :clj nil))

(e/defn ChapterOwner [user-id root version]
  (e/client
    (let [!open (atom nil)
          !range (atom nil)
          cleanup (watch-opener! !range)]
      (e/on-unmount cleanup)
      (when (e/watch palette/!open?)
        (remember-selection! !range))
      (bus/publish-invoker! :split-chapters #(open-preview! !open root version))
      (e/on-unmount #(bus/retract-invoker! :split-chapters))
      (when (= [root version] (e/watch !open))
        (e/on-unmount #(restore-selection! !range))
        (ChapterDialog user-id root version #(reset! !open nil))))))

(e/defn ChapterButton []
  (e/client
    (e/for [[t _] (forms/Button! ::open :class "btn btn-sm btn-secondary chapter-opener"
                    :label "Split into chapters…")]
      (case (bus/dispatch! :split-chapters) (t)))))
