(ns freememo.chapter-dialog
  "Read-only PDF chapter preview. All edits live in the dialog's client frame."
  (:require [clojure.string :as str]
            [hyperfiddle.electric3 :as e]
            [hyperfiddle.electric-dom3 :as dom]
            [hyperfiddle.electric-forms5 :as forms]
            [freememo.forms-ext :as fields]
            [freememo.chapter-preview :as chapter]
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

(defn read-labels! [doc !labels]
  #?(:cljs (when doc
             (-> (.getPageLabels ^js doc)
               (.then #(reset! !labels (vec %)))
               (.catch (fn [_] nil))))
     :clj nil))

(defn physical-count [doc fallback]
  #?(:cljs (if doc (.-numPages ^js doc) fallback)
     :clj fallback))

(defn- span-text [[a b]]
  (if (= a b) (str a) (str a "–" b)))

(defn- page-label [labels page]
  (when (and page (<= 1 page (count labels)))
    (get labels (dec page))))

(e/defn ChapterRow [!draft proposed i row labels]
  (let [{:keys [title included? from to start end length error]} row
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
          (case (swap! !draft #(update (or % proposed) i merge edit)) (token))))
      (dom/span (dom/text (str "Row " n (when length (str " · " length (if (= 1 length) " page" " pages"))))))
      (when (or first-label last-label)
        (dom/small (dom/text (str "Page labels " first-label " – " last-label))))
      (when error
        (dom/div (dom/props {:role "alert"})
          (dom/text (str "Row " n ". " error)))))))

(e/defn ManualPreview [book labels]
  (let [!input (atom {:mode "starts" :text ""})
        {:keys [mode text]} (e/watch !input)
        total (:total book)
        starts? (= mode "starts")
        !draft (atom nil)
        edited (e/watch !draft)
        proposed (when (seq text) (chapter/rows (keyword mode) text total))
        draft (or edited proposed)
        result (chapter/preview book draft)]
    (if (:error result)
      (dom/p (dom/props {:role "alert"}) (dom/text (:error result)))
      (dom/div
        (dom/props {:class "chapter-entry"})
        (dom/label
          (dom/text "Input mode")
          (e/for [[t edit] (fields/Select! :mode mode [["starts" "Chapter starts"] ["ranges" "Page ranges"]]
                             :aria-label "Input mode" :class "input" :disabled (some? edited))]
            (case (swap! !input merge edit) (t))))
        (dom/label
          (dom/text (if starts? "Chapter starts" "Page ranges"))
          (e/for [[t edit] (forms/Input! :text text :class "input" :disabled (some? edited)
                             :aria-label (if starts? "Chapter starts" "Page ranges"))]
            (case (swap! !input merge edit) (t))))))
    (when-not (:error result)
      (dom/p (dom/props {:class "hint"})
        (dom/text (if starts?
                    "Example 7, 25, 60. Count physical PDF pages from 1."
                    "Example 7–24, 30–59, 65–100. Count from 1 and include both ends."))))
    (when edited
      (e/for [[t _] (forms/Button! ::reset :class "btn btn-secondary"
                      :label "Discard row edits and use the list above")]
        (e/on-unmount #(reset! !draft nil))
        (t)))
    (when (seq draft)
      (dom/div
        (dom/props {:class "chapter-list"})
        (dom/p (dom/text "Include · Name · First PDF page · Last PDF page"))
        (e/for [i (e/diff-by identity (range (count draft)))]
          (ChapterRow !draft proposed i (get (:rows result) i) labels)))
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
                    (e/watch viewer/!pdf-doc))
              !labels (atom nil)]
          (read-labels! doc !labels)
          (if source
            (let [total (physical-count doc (:total source))]
              (when (:title source)
                (dom/h4 (dom/text (str (:title source) " · " total " pages"))))
              (if (:error source)
                (dom/p (dom/props {:role "alert"}) (dom/text (:error source)))
                (ManualPreview (assoc source :total total) (e/watch !labels))))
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
