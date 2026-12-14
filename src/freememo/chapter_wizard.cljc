(ns freememo.chapter-wizard
  "The Split into chapters wizard: a modal with the steps How to split,
   Chapters and Confirm, then a done step. The part model is pure and lives in
   `freememo.chapter-wizard-model`. The server split is `freememo.pdf-split`.
   Step 2 is the page sheet: every page as a lazy PDF.js thumbnail in one band
   per part, and a preview pane beside it. Context menu decision: the wizard
   has no right-click target. Every action on a thumbnail or the preview is a
   visible button, so the browser's menu stays."
  (:require [hyperfiddle.electric3 :as e]
            [hyperfiddle.electric-dom3 :as dom]
            [hyperfiddle.electric-forms5 :as forms]
            [freememo.command-bus :as bus]
            [freememo.command-palette :as palette]
            [freememo.chapter-wizard-model :as w]
            [freememo.inline-error :as inline-error]
            [freememo.modal-shell :as modal]
            [freememo.tooltip :as tooltip]
            #?(:cljs [freememo.chapter-outline :as outline])
            #?(:cljs [freememo.chapter-pages :as pages])
            #?(:cljs [freememo.vendor-libs :as vendor])
            #?(:cljs [freememo.pdf-viewer :as viewer])
            [freememo.undo-history-modal :as history]
            #?(:clj [freememo.undo :as undo])
            [freememo.logging :as log]
            #?(:clj [freememo.pdf-split :as split])))

(defn source*
  "What the wizard opens on, or {:error msg}. Server only."
  [user-id root]
  #?(:clj (try (split/source user-id root)
               (catch Exception e
                 (log/log-error (str "Chapter wizard could not read PDF " root ": " (.getMessage e)))
                 {:error "This PDF is unavailable."}))
     :cljs nil))

(defn split*
  "Run the split. Server only. Returns the receipt or the error map."
  [user-id request]
  #?(:clj (split/split! user-id request)
     :cljs nil))

(defn read-outline!
  "Open the PDF in PDF.js, read its outline into the wizard state, and return
   a function that cancels the work. A PDF that fails to read has no outline."
  [root book !st]
  #?(:cljs
     (let [live? (atom true)
           key (let [loaded @viewer/!loaded-doc-id]
                 (if (and (string? loaded) (.startsWith loaded (str root "?v=")))
                   loaded
                   (str root "?v=" (:source-version book))))
           none #(when @live? (swap! !st assoc :outline {:failed? true}))
           close (pages/open! key @viewer/!loaded-doc-id @viewer/!pdf-doc (:digest book)
                   #(-> (vendor/ensure! :pdf-js) (.then (fn [_] (.-pdfjsLib js/window))))
                   (fn [doc]
                     (-> (outline/read! doc book)
                       (.then #(when @live? (swap! !st assoc :outline %)))
                       (.catch (fn [_] (none)))))
                   (fn [_] (none)))]
       (fn [] (reset! live? false) (close)))
     :clj (fn [] nil)))

(defn undo*
  "Undo the split. Server only. Returns {:ok? bool :error str? :deleted-topic-ids ids}."
  [user-id entry-id]
  #?(:clj (select-keys (undo/undo-entry! user-id entry-id) [:ok? :error :deleted-topic-ids])
     :cljs nil))

(def steps [[1 "How to split"] [2 "Chapters"] [3 "Confirm"]])

(defn finish!
  "Settle a request. A receipt moves to the done step. An error stays beside
   the primary button, with the wizard on the step that made the request."
  [!st !req result]
  (if (:ok result)
    (swap! !st assoc :step 4 :receipt result :error nil)
    (swap! !st assoc :error (or (:error result) "Could not split the PDF.")))
  (reset! !req nil))

(e/defn Btn [label kind disabled? f]
  (e/client
    (dom/button
      (dom/props {:type "button" :disabled disabled?
                  :class (case kind :primary "btn btn-primary" :quiet "wz-link" "btn btn-secondary")})
      (dom/text label)
      (dom/On "click" (fn [_] (f)) nil))))

(e/defn IconBtn
  "A secondary button whose visible text is a symbol. `name` is its accessible name."
  [label name disabled? f]
  (e/client
    (dom/button
      (dom/props {:type "button" :disabled disabled? :class "btn btn-secondary" :aria-label name})
      (dom/text label)
      (dom/On "click" (fn [_] (f)) nil))))

(e/defn Header [!st st n chosen busy? close!]
  (e/client
    (dom/header
      (dom/props {:class "wz-top"})
      (dom/div
        (dom/props {:class "wz-crumbs"})
        (e/for-by first [[k label] steps]
          (dom/span (dom/props {:class (if (= k (:step st)) "wz-now" "")}) (dom/text label))))
      (dom/div
        (dom/props {:class "wz-actions"})
        (when-let [error (:error st)]
          (dom/span (dom/props {:class "wz-error" :role "alert"}) (dom/text error)))
        (when (#{2 3} (:step st))
          (Btn "Back" :secondary busy? #(swap! !st (fn [s] (-> s (update :step dec) (assoc :error nil))))))
        (case (:step st)
          1 (Btn "Next" :primary (< n 2) #(swap! !st w/to-chapters (:total (:book st))))
          2 (Btn (str "Next: " (w/plural-pdfs (count chosen))) :primary (empty? chosen)
              #(swap! !st assoc :step 3 :error nil))
          3 (Btn (if busy? "Splitting…" (str "Split into " (w/plural-pdfs (count chosen))))
              :primary busy? (:split! st))
          nil)
        (when (< (:step st) 4) (Btn "Cancel" :quiet busy? close!))))))

(def choice-labels {:outline "the book's chapters" :pages "these pages" :every "every N pages"})

(e/defn HowToSplit [!st st book]
  (e/client
    (let [total (:total book)
          choice (w/choice st total)
          levels (w/usable-levels (:outline st) total)]
      (dom/div
        (dom/p
          (dom/props {:class "wz-sentence"})
          (dom/text (str "Split " (:title book) " at "))
          (dom/select
            (dom/props {:class "input" :aria-label "Split at"})
            (e/for-by identity [k (w/choices st total)]
              (dom/option
                (dom/props {:value (name k) :selected (= k choice)})
                (dom/text (choice-labels k))))
            (dom/On "change" (fn [e] (swap! !st w/choose :method (keyword (.. e -target -value)))) nil))
          (case choice
            :outline
            (when (> (count levels) 1)
              (dom/select
                (dom/props {:class "input" :aria-label "Outline level"})
                (e/for-by :depth [{:keys [depth]} levels]
                  (dom/option
                    (dom/props {:value (str depth) :selected (= depth (w/depth st total))})
                    (dom/text (w/level-label (:outline st) depth total))))
                (dom/On "change" (fn [e] (swap! !st w/choose :depth (parse-long (.. e -target -value)))) nil)))
            :pages
            (dom/input
              (dom/props {:class "input wz-text" :value (:starts st) :aria-label "Pages where chapters start"
                          :placeholder "7, 25, 60"})
              (dom/On "input" (fn [e] (swap! !st w/choose :starts (.. e -target -value))) nil))
            :every
            (dom/input
              (dom/props {:class "input wz-text" :value (:every st) :aria-label "Pages in each part"
                          :inputmode "numeric"})
              (dom/On "input" (fn [e] (swap! !st w/choose :every (.. e -target -value))) nil))
            nil))
        (when (nil? (:outline st))
          (dom/p (dom/props {:class "wz-muted"}) (dom/text "Reading the outline…")))
        (when-let [line (w/parts-line st book)]
          (dom/p (dom/props {:class "wz-muted"}) (dom/text line)))))))

(defn open-pdf!
  "Load the PDF for thumbnails. Returns the cleanup fn. A failure leaves :failed."
  [root digest !doc]
  #?(:cljs (pages/open! (str root) @viewer/!loaded-doc-id @viewer/!pdf-doc digest
             #(-> (vendor/ensure! :pdf-js) (.then (fn [_] (.-pdfjsLib js/window))))
             #(reset! !doc %)
             (fn [_] (reset! !doc :failed)))
     :clj (fn [] nil)))

(defn lazy-paint!
  "Paint `page` into `node` once it nears the viewport. Returns the cleanup fn."
  [node doc page zoom]
  #?(:cljs (let [dispose (atom nil)
                 io (js/IntersectionObserver.
                      (fn [entries ^js obs]
                        (when (some #(.-isIntersecting %) entries)
                          (.disconnect obs)
                          (reset! dispose (pages/render! doc node page zoom (fn []) (fn [_] nil)))))
                      #js {:rootMargin "300px"})]
             (.observe io node)
             (fn [] (.disconnect io) (when-let [d @dispose] (d))))
     :clj (fn [] nil)))

(e/defn Page
  "One page as a canvas. It paints when scrolled into view, once per mount."
  [doc page zoom class]
  (e/client
    (dom/span
      (dom/props {:class (str "wz-page " class)})
      (e/for-by identity [[d p z] (if (and doc (not= doc :failed) page) [[doc page zoom]] [])]
        (dom/element "canvas"
          (dom/props {:aria-hidden true})
          (e/on-unmount (lazy-paint! dom/node d p z)))))))

(e/defn Band [!st st doc row]
  (e/client
    (let [folded? (w/folded? st (:id row))]
      (dom/section
        (dom/props {:class (str "wz-c-band" (when-not (:included? row) " wz-off") (when folded? " wz-folded"))
                    :aria-label (:name row)})
        (dom/div
          (dom/props {:class "wz-c-bandhead"})
          (dom/button
            (dom/props {:type "button" :class "wz-c-fold" :aria-expanded (not folded?)
                        :aria-label (str (if folded? "Show pages of " "Hide pages of ") (:name row))})
            (dom/text "›")
            (dom/On "click" (fn [_] (swap! !st w/toggle-fold (:id row))) nil))
          (dom/input
            (dom/props {:type "checkbox" :checked (:included? row) :aria-label (str "Include " (:name row))})
            (dom/On "change"
              (fn [e] (swap! !st w/set-field (:id row) :included? (.. e -target -checked))) nil))
          (dom/input
            (dom/props {:class "input wz-name" :value (:name row) :aria-label (str "Name of " (:name row))})
            (dom/On "change"
              (fn [e] (swap! !st w/set-field (:id row) :name (.. e -target -value))) nil))
          (dom/span (dom/props {:class "wz-muted"})
            (dom/text (str (w/span row) ", " (w/page-count-label row)))))
        (dom/div
          (dom/props {:class "wz-c-pages" :hidden folded?})
          (e/for-by identity [p (if folded? [] (vec (range (:from row) (inc (:to row)))))]
            (dom/div
              (dom/props {:class (if (= p (w/open-focus st)) "wz-c-cell wz-focus" "wz-c-cell")})
              (when (> p (:from row))
                (dom/button
                  (dom/props {:type "button" :class "wz-c-cut"})
                  (tooltip/Tooltip! (str "Start a new part at page " p) :aria? true)
                  (dom/text "✂")
                  (dom/On "click" (fn [_] (swap! !st w/toggle-break p)) nil)))
              (when (and (= p (:from row)) (pos? (:i row)))
                (dom/button
                  (dom/props {:type "button" :class "wz-c-cut wz-c-joined"})
                  (tooltip/Tooltip! (str "Join " (:name row) " with the part before") :aria? true)
                  (dom/text "×")
                  (dom/On "click" (fn [_] (swap! !st w/toggle-break p)) nil)))
              (dom/button
                (dom/props {:type "button" :class "wz-c-thumb"
                            :aria-pressed (= p (w/open-focus st))
                            :aria-label (str "Page " p (when (= p (:from row)) ", first page of this part"))})
                (Page doc p 14 (if (= p (:from row)) "wz-thumb wz-first" "wz-thumb"))
                (dom/small (dom/text p))
                (dom/On "click" (fn [_] (swap! !st assoc :focus p)) nil)))))))))

(e/defn Preview [!st st total doc rs]
  (e/client
    (let [p (w/open-focus st)
          row (w/part-of rs p)
          start? (= p (:from row))]
      (dom/aside
        (dom/props {:class "wz-c-preview" :aria-label "Page preview"})
        (dom/div
          (dom/props {:class "wz-c-prevnav"})
          (IconBtn "←" "Previous page" (= p 1) #(swap! !st w/step-focus -1 total))
          (dom/span (dom/props {:role "status"}) (dom/text (str "Page " p " of " total)))
          (IconBtn "→" "Next page" (= p total) #(swap! !st w/step-focus 1 total)))
        (Page doc p 46 (if start? "wz-first" ""))
        (when row
          (dom/p
            (dom/strong (dom/text (:name row)))
            (dom/br)
            (dom/span (dom/props {:class "wz-muted"})
              (dom/text (if start?
                          (str "First page of this part, " (w/page-count-label row))
                          (str "Page " (inc (- p (:from row))) " of " (w/page-count-label row)))))))
        (cond
          (= p 1) nil
          (w/joinable? rs p) (Btn "Join with the part before" :secondary false #(swap! !st w/toggle-break p))
          :else (Btn "Start a new part here" :primary false #(swap! !st w/toggle-break p)))))))

(e/defn Sheet [!st st total doc rs]
  (e/client
    (dom/div
      (dom/props {:class "wz-c-split"})
      (dom/div
        (dom/props {:class "wz-c-sheet"})
        (e/for-by :id [row rs] (Band !st st doc row)))
      (Preview !st st total doc rs))))

(e/defn Confirm [st book chosen]
  (e/client
    (dom/div
      (dom/p (dom/strong (dom/text (str "Create " (w/plural-pdfs (count chosen))))))
      (dom/ul
        (dom/props {:class "wz-plain"})
        (e/for-by :id [r chosen]
          (dom/li (dom/text (:name r))
            (dom/span (dom/props {:class "wz-muted"}) (dom/text (str " (" (w/page-count-label r) ")"))))))
      (when-let [note (w/work-note (w/work-on-original (:counts book) chosen))]
        (dom/p (dom/props {:role "note"}) (dom/text note)))
      (dom/p (dom/text (str (:title book) " moves to dismissed."))))))

(e/defn UndoSplit
  "Undo split on the done step. A refusal shows beside the button, and nothing
   changes. Success marks the step undone, so the links and the button go."
  [user-id !st undo-id]
  (e/client
    (let [[t ?error] (e/Token
                       (dom/button
                         (dom/props {:type "button" :class "btn btn-secondary"})
                         (dom/text "Undo split")
                         (dom/On "click" identity nil)))]
      (inline-error/InlineError ?error)
      (when t
        (let [r (e/server (e/Offload #(undo* user-id undo-id)))]
          (when (some? r)
            (if (:ok? r)
              (do (history/evict-cached-pdfs! (:deleted-topic-ids r))
                  (swap! !st assoc :undone? true)
                  (t))
              (t (:error r)))))))))

(e/defn Done [user-id !st st chosen close!]
  (e/client
    (let [ids (get-in st [:receipt :created])
          undo-id (get-in st [:receipt :undo-id])]
      (dom/div
        (dom/p
          (dom/props {:role "status" :tabindex -1})
          (e/snapshot (modal/focus-on-mount! dom/node))
          (dom/strong (dom/text (if (:undone? st)
                                  "Split undone. The chapter PDFs are deleted."
                                  (str "Created " (w/plural-pdfs (count ids)) ".")))))
        (when-not (:undone? st)
          (dom/ul
            (dom/props {:class "wz-plain"})
            (e/for-by first [[id r] (mapv vector ids chosen)]
              (dom/li
                (dom/a (dom/props {:href (str "/viewer/topic/" id) :target "_blank" :rel "noopener"})
                  (dom/text (:name r)))))))
        (dom/div
          (dom/props {:class "wz-actions"})
          (when (and undo-id (not (:undone? st)))
            (UndoSplit user-id !st undo-id))
          (Btn "Close" :primary false close!))))))

(e/defn Wizard [user-id root close!]
  (e/client
    (let [book (peek (e/as-vec (e/server (e/Offload #(source* user-id root)))))
          !st (atom w/initial)
          !doc (atom nil)
          doc (e/watch !doc)
          st (e/watch !st)
          !req (atom nil)
          req (e/watch !req)]
      (dom/div
        (dom/props {:class "modal-backdrop"})
        (modal/ModalEscape #(when-not @!req (close!)) "Split into chapters")
        (dom/div
          (dom/props {:class (str "modal-content wz wz-s" (:step st))})
          (cond
            (nil? book) (dom/p (dom/text "Reading the PDF…"))
            (:error book) (do (dom/p (dom/props {:role "alert"}) (dom/text (:error book)))
                              (Btn "Close" :primary false close!))
            :else
            (let [st (assoc st :book book)
                  total (:total book)
                  n (w/part-count st total)
                  chosen (w/selected-rows st book)
                  busy? (some? req)
                  st (assoc st :split!
                       #(reset! !req {:root root :source-version (:source-version book)
                                      :parts (w/request-parts st book)}))]
              (e/on-unmount (open-pdf! root (:digest book) !doc))
              (e/for-by identity [_k [root]]
                (e/on-unmount (read-outline! root book !st)))
              (dom/h3 (dom/text "Split into chapters"))
              (Header !st st n chosen busy? close!)
              (dom/div
                (dom/props {:class "wz-body"})
                (case (:step st)
                  1 (HowToSplit !st st book)
                  2 (Sheet !st st total doc (w/rows st book))
                  3 (Confirm st book chosen)
                  (Done user-id !st st chosen close!)))
              (let [[t _] (e/Token req)]
                (when t
                  (let [result (e/server (e/Offload #(split* user-id req)))]
                    (when result
                      (e/on-unmount #(finish! !st !req result))
                      (t))))))))))))

(defonce ^:private !open (atom nil))

(defn open! [root]
  #?(:cljs (js/requestAnimationFrame #(reset! !open root))
     :clj nil))

(e/defn WizardOwner
  "Mounted with the Viewer's card actions. Publishes the :split-chapters
   invoker, which the toolbar button and the command palette both call."
  [user-id root]
  (e/client
    (let [open-root (e/watch !open)]
      (bus/publish-invoker! :split-chapters #(open! root))
      (e/on-unmount #(bus/retract-invoker! :split-chapters))
      (when (= root open-root)
        (Wizard user-id root #(reset! !open nil))))))

(e/defn SplitChaptersButton
  "The Viewer toolbar button. It runs the same command as the palette."
  []
  (e/client
    (e/for [[t _] (forms/Button! ::open :class "btn btn-sm btn-secondary chapter-opener"
                    :label "Split into chapters…")]
      (case (bus/dispatch! :split-chapters) (t)))))
