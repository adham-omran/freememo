(ns freememo.question-pin-dom
  "The plain-DOM half of question pins on rendered Markdown and on code
   (plans/anchored-questions.md §6.2, §6.5; plans/commit-range-walkthrough.md
   §6.3.7).

   Electric owns the rendered pane's `div` but none of its children: the code
   pane writes them with `innerHTML`, and a block's index among them is half of
   every location the server reports (`quote-anchor/locate`). So nothing here
   ever adds a node inside the pane. Tints are CSS Custom Highlights, and the
   label badges, the virtual finger and the Ask button live in one layer
   appended to `document.body`, positioned from range rects.

   Three text models, one per surface:
     :blocks  rendered Markdown. A location is {:start [block offset]
              :end [block offset]}. `offset` counts the characters of the
              block's text nodes, as the server's Jsoup parse of the same HTML
              did.
     :source  code. Every text node under the container, in order, is the
              file's source exactly, so a location is {:offsets [start end]},
              character offsets into the whole source. A folded run keeps its
              text nodes, hidden, so folding moves no offset.
     :quill   the Quill document editor (plans/document-question-pins.md §3).
              A location is the :blocks shape over `.ql-editor`'s children,
              but the SERVER never computes one: it cannot see unsaved text.
              The layer finds each pin's quote in the live editor itself, with
              `freememo.quote-fold`, the fold the server uses, and finds them
              again after every edit. A merged view's page markers,
              `h6[id^=fm-page-]`, are no part of any quote.

   KaTeX rewrites a formula after the HTML lands, so a typeset
   `.katex` or `.katex-display` counts as its TeX plus its two delimiters — the
   text the server saw — and a range never starts or ends inside one.

   `install!` is the only entry point. It returns a handle; every other fn
   takes that handle. A plain defn, never an Electric body, owns the state
   (docs/electric-patterns.md, \"JS Library Init Side Effects in e/defn\")."
  (:require [clojure.string :as str]
            [freememo.line-bands :as line-bands]
            [freememo.page-merge :as page-merge]
            [freememo.icon-paths :as icon-paths]
            [freememo.question-map-view :as qmv]
            [freememo.quote-fold :as quote-fold]
            [freememo.selection-placement :as sel-place]))

;; ── Text model ─────────────────────────────────────────────────────

(defn- tex-of [^js el]
  (or (some-> (.querySelector el "annotation[encoding=\"application/x-tex\"]") .-textContent)
    ""))

(defn- formula?
  "A typeset formula counted as one unit. A `.katex` inside a `.katex-display`
   is reached as part of the display, never on its own."
  [^js el]
  (let [cl (.-classList el)]
    (or (.contains cl "katex-display")
      (and (.contains cl "katex")
        (not (some-> (.-parentElement el) (.closest ".katex-display")))))))

(defn- editor-ui?
  "Quill's own controls inside the text, such as a code block's language
   `select.ql-ui`. They are no part of the document's text."
  [^js el]
  (.contains (.-classList el) "ql-ui"))

(defn- marker?
  "A merged view's page marker, `<h6 id=\"fm-page-N\">Page N</h6>`. Its text
   is presentation, never part of a quote (plans/document-question-pins.md
   §2.3)."
  [^js el]
  (and (= 1 (.-nodeType el)) (str/starts-with? (str (.-id el)) page-merge/marker-id-prefix)))

(defn- segments
  "The text units of `block` in document order: {:text node :len n} for a text
   node, {:formula el :len n} for a typeset formula."
  [^js block]
  (let [out (array)]
    (letfn [(walk [^js n]
              (cond
                (= 3 (.-nodeType n)) (.push out {:text n :len (.-length n)})
                (and (= 1 (.-nodeType n)) (formula? n))
                (.push out {:formula n :len (+ 4 (count (tex-of n)))})
                (and (= 1 (.-nodeType n)) (editor-ui? n)) nil
                :else (doseq [c (array-seq (.-childNodes n))] (walk c))))]
      (walk block))
    (vec out)))

(defn- set-boundary!
  "Put one end of `rng` at character `offset` of `block`. A point inside a
   formula moves to the formula's edge: before it for a start, after it for an
   end. Post: true when the block was long enough."
  [^js rng ^js block offset start?]
  (loop [[seg & more] (segments block) acc 0]
    (if-not seg
      false
      (let [end (+ acc (:len seg))]
        (if (or (< offset end) (and (= offset end) (not start?)))
          (do (if-let [t (:text seg)]
                (if start? (.setStart rng t (- offset acc)) (.setEnd rng t (- offset acc)))
                (if start? (.setStartBefore rng (:formula seg)) (.setEndAfter rng (:formula seg))))
              true)
          (recur more end))))))

(declare block-range)

(defn- text-nodes
  "Every text node under `container`, in document order."
  [^js container]
  (let [walker (.createTreeWalker js/document container 4)
        out (array)]
    (loop []
      (when-let [n (.nextNode walker)]
        (.push out n)
        (recur)))
    (vec out)))

(defn- source-point
  "[node offset-in-node] for character `offset` of `container`'s source. An
   end exactly at a node boundary stays in the earlier node."
  [^js container offset end?]
  (loop [[n & more] (text-nodes container) acc 0]
    (when n
      (let [len (.-length n)]
        (if (or (< offset (+ acc len)) (and end? (= offset (+ acc len))))
          [n (- offset acc)]
          (recur more (+ acc len)))))))

(defn- source-range [^js container [s e]]
  (let [a (source-point container s false)
        b (source-point container e true)]
    (when (and a b)
      (doto (.createRange js/document)
        (.setStart (first a) (second a))
        (.setEnd (first b) (second b))))))

(defn range-for
  "A DOM Range over `location` in `container`, or nil when the content it
   names is not there (the pane re-rendered with other content)."
  [^js container location]
  (if-let [offsets (:offsets location)]
    (source-range container offsets)
    (block-range container location)))

(defn- block-range
  [^js container {[sb so] :start [eb eo] :end}]
  (let [blocks (.-children container)
        b1 (aget blocks sb)
        b2 (aget blocks eb)]
    (when (and b1 b2)
      (let [rng (.createRange js/document)]
        (when (and (set-boundary! rng b1 so true) (set-boundary! rng b2 eo false))
          rng)))))

;; ── Locating in the editor (:quill) ────────────────────────────────

(defn- formula-text
  "A typeset formula as the stored text names it: its TeX in the delimiters
   `formulas->tex!` writes. Its length is the formula's `segments` length."
  [^js el]
  (let [tex (tex-of el)]
    (if (.contains (.-classList el) "katex-display")
      (str "\\[" tex "\\]")
      (str "\\(" tex "\\)"))))

(defn- text-index
  "The folded text of `container`'s blocks and, per character, where it came
   from, the way `quote-anchor/block-positions` indexes stored HTML.
   Post: {:text s :positions #js [block offset …] :heading-at {id index}}, two
         entries of `positions` per character of `s`. `block` indexes the
         container's element children, page markers included, so a location
         is the :blocks shape `range-for` reads. `offset` counts `segments`
         units. A page marker's text is skipped, and its id is recorded in
         `heading-at`, so a pin made in the merged view prefers its page."
  [^js container]
  (let [parts (array)
        positions (array)
        heading-at (volatile! {})]
    (doseq [[b ^js block] (map-indexed vector (array-seq (.-children container)))]
      (when (and (re-matches #"H[1-6]" (.-tagName block)) (seq (.-id block)))
        (vswap! heading-at assoc (.-id block) (.-length parts)))
      (when-not (marker? block)
        (loop [[seg & more] (segments block) acc 0]
          (when seg
            (let [t (if-let [^js n (:text seg)] (.-data n) (formula-text (:formula seg)))]
              (dotimes [i (.-length t)]
                (when-let [c (quote-fold/fold-char (.charAt t i))]
                  (.push parts c)
                  (.push positions b)
                  (.push positions (+ acc i))))
              (recur more (+ acc (:len seg))))))))
    {:text (.join parts "") :positions positions :heading-at @heading-at}))

(defn- locate-in-index
  "Where `quote` sits in `index` (`text-index`), as `quote-anchor/locate`
   answers for stored HTML: an exact match in the folded space, the first at
   or after heading `anchor`, else the first in the document.
   Post: {:start [block offset] :end [block offset]}, `:end` exclusive, or nil."
  [{:keys [^js text ^js positions heading-at]} quote anchor]
  (let [needle (quote-fold/normalize quote)]
    (when (seq needle)
      (let [from (get heading-at anchor 0)
            j (.indexOf text needle from)
            i (if (neg? j) (.indexOf text needle 0) j)]
        (when-not (neg? i)
          (let [e (+ i (count needle) -1)]
            {:start [(aget positions (* 2 i)) (aget positions (inc (* 2 i)))]
             :end [(aget positions (* 2 e)) (inc (aget positions (inc (* 2 e))))]}))))))

(defn- relocate!
  "Find each pin's quote in the live editor, and decide where it shows
   (`question-map-view/document-pin-placement`). A painted pin gets its
   `:range`; any other gets none. Publishes {pin-id {:range :placement}} on
   the handle's `!located`, which the pin list reads, only when it changed."
  [{:keys [^js container !state !located]}]
  (let [{:keys [source-pins scope]} @!state
        index (when (seq source-pins) (text-index container))
        placed (mapv (fn [pin]
                       (let [loc (when index
                                   (locate-in-index index (:quote pin) (:heading_anchor pin)))
                             placement (qmv/document-pin-placement pin (some? loc) scope)]
                         (assoc pin :range (when (= :painted placement) loc)
                                    :placement placement)))
                 source-pins)
        located (into {} (map (juxt :id #(select-keys % [:range :placement]))) placed)]
    (swap! !state assoc :pins placed)
    (when (not= located @!located) (reset! !located located))))

(defn- resolve-location
  "`location` as a range location. A {:quote :anchor} location, which the
   server gives on a document (`question-map/locate-for-finger`), is found in
   the live editor here."
  [^js container location]
  (if-let [q (:quote location)]
    (locate-in-index (text-index container) q (:anchor location))
    location))

;; ── Capturing a selection ──────────────────────────────────────────

(defn- block-of [^js container ^js node]
  (loop [n (if (= 1 (.-nodeType node)) node (.-parentElement node))]
    (cond (nil? n) nil
          (identical? (.-parentElement n) container) n
          :else (recur (.-parentElement n)))))

(defn- heading-anchor
  "The id of the nearest heading at or above `block`, or nil."
  [^js block]
  (loop [el block]
    (cond (nil? el) nil
          (and (re-matches #"H[1-6]" (.-tagName el)) (seq (.-id el))) (.-id el)
          :else (recur (.-previousElementSibling el)))))

(defn- formulas->tex!
  "Each typeset formula under detached `holder` becomes its TeX text, with the
   delimiters the stored Markdown uses: `\\[…\\]` for display math, `\\(…\\)`
   inline. The server matches a quote against that stored text, so the
   delimiters have to agree. A formula cut by the selection edge has no
   annotation and is dropped."
  [^js holder]
  (doseq [el (js/Array.from (.querySelectorAll holder ".katex-display, .katex"))]
    (when (.contains holder el)
      (let [tex (some-> (.querySelector el "annotation[encoding=\"application/x-tex\"]")
                  .-textContent)
            display? (.contains (.-classList el) "katex-display")]
        (if tex
          (.replaceWith el (.createTextNode js/document
                             (if display? (str "\\[" tex "\\]") (str "\\(" tex "\\)"))))
          (.remove el))))))

(defn- live-range
  "The selection's Range when both ends are inside `container`, else nil."
  [^js container]
  (let [sel (.getSelection js/window)]
    (when (and sel (pos? (.-rangeCount sel)) (not (.-isCollapsed sel)))
      (let [rng (.getRangeAt sel 0)]
        (when (and (.contains container (.-startContainer rng))
                (.contains container (.-endContainer rng)))
          rng)))))

(defn- source-offsets [^js container ^js rng]
  (let [nodes (text-nodes container)
        index-of (fn [^js node offset]
                   (if (= 3 (.-nodeType node))
                     (loop [[n & more] nodes acc 0]
                       (cond (nil? n) nil
                             (identical? n node) (+ acc offset)
                             :else (recur more (+ acc (.-length n)))))
                     ;; An element point: count the text before its offset-th child.
                     (let [child (aget (.-childNodes node) offset)
                           before (.createRange js/document)]
                       (.setStart before container 0)
                       (if child (.setEndBefore before child) (.setEndAfter before node))
                       (count (.toString before)))))]
    [(index-of (.-startContainer rng) (.-startOffset rng))
     (index-of (.-endContainer rng) (.-endOffset rng))]))

(defn- capture-source
  "The passage selected in code `container`: its exact source text and its
   start offset, the hint that picks among repeated quotes (§6.3.7)."
  [^js container ^js rng]
  (let [[s e] (source-offsets container rng)
        text (apply str (map #(.-data %) (text-nodes container)))
        box (.getBoundingClientRect rng)]
    (when (and s e (< s e))
      {:quote (subs text s e) :offset s
       :rect {:top (.-top box) :bottom (.-bottom box) :left (.-left box)
              :right (.-right box)}})))

(declare capture-blocks)

(defn capture
  "The passage the reader selected in `container`, or nil.
   Post, :blocks: {:quote :anchor :rect}. `:quote` is the selected text with
         formulas as TeX and whitespace squeezed. `:anchor` is the id of the
         heading above the selection's start.
   Post, :source: {:quote :offset :rect}. `:quote` is the exact source text.
   `:rect` is the selection's bounding box."
  [^js container model]
  (when-let [rng (live-range container)]
    (if (= :source model)
      (capture-source container rng)
      (capture-blocks container rng))))

(defn- capture-blocks
  [^js container ^js rng]
  (do
    (let [holder (.createElement js/document "div")]
      (.appendChild holder (.cloneContents rng))
      (doseq [^js n (js/Array.from (.querySelectorAll holder
                                     (str "[id^=\"" page-merge/marker-id-prefix "\"], .ql-ui")))]
        (.remove n))
      (formulas->tex! holder)
      (let [quote (str/trim (str/replace (.-textContent holder) #"\s+" " "))
            box (.getBoundingClientRect rng)]
        (when (seq quote)
          {:quote quote
           :anchor (some-> (block-of container (.-startContainer rng)) heading-anchor)
           :rect {:top (.-top box) :bottom (.-bottom box) :left (.-left box)
                  :right (.-right box)}})))))

;; ── The layer ──────────────────────────────────────────────────────

(def ^:private highlight-name "question-pin")

(defonce ^:private !layers
  ;; container → handle, for the one layer installed on each container. The
  ;; format menu reads it to reach the layer of ITS editor, never another
  ;; one's (plans/document-question-pins.md §2.2).
  (js/WeakMap.))

(defn layer-for
  "The handle of the pin layer installed on `container`, or nil."
  [^js container]
  (when container (.get !layers container)))

(defn- el [tag cls]
  (doto (.createElement js/document tag) (.setAttribute "class" cls)))

(defn- clear! [^js node] (set! (.-innerHTML node) ""))

(defn- view-box
  "The part of `container` that shows: its box, cut by each ancestor that
   clips overflow. In the source view `container` is the `code` element, as
   tall as the file, and its `pre` is the box that scrolls.
   Post: {:top :bottom :left :right} in viewport pixels."
  [^js container]
  (let [^js c (.getBoundingClientRect container)]
    (loop [^js node (.-parentElement container)
           box {:top (.-top c) :bottom (.-bottom c) :left (.-left c) :right (.-right c)}]
      (if (or (nil? node) (identical? node (.-body js/document)))
        box
        (let [^js cs (js/getComputedStyle node)
              clips? (or (not= "visible" (.-overflowY cs)) (not= "visible" (.-overflowX cs)))
              ^js r (when clips? (.getBoundingClientRect node))]
          (recur (.-parentElement node)
            (if r
              {:top (max (:top box) (.-top r)) :bottom (min (:bottom box) (.-bottom r))
               :left (max (:left box) (.-left r)) :right (min (:right box) (.-right r))}
              box)))))))

(defn- visible-rects
  "The client rects of `rng` that show inside `container` (`view-box`)."
  [^js rng ^js container]
  (let [{:keys [top bottom]} (view-box container)]
    (filterv (fn [^js r] (and (pos? (.-width r)) (> (.-bottom r) top)
                           (< (.-top r) bottom)))
      (array-seq (.getClientRects rng)))))

(defn- paint-pins!
  "Tint every anchored open pin and put its label at the start of its range."
  [{:keys [^js container ^js badges !state]}]
  (let [{:keys [pins on-open-pin]} @!state
        ranges (keep (fn [pin] (when-let [r (some->> (:range pin) (range-for container))]
                                 [pin r]))
                 (filter #(= "open" (:status %)) pins))]
    (clear! badges)
    (when (exists? js/Highlight)
      (if (seq ranges)
        (.set (.-highlights js/CSS) highlight-name
          (let [h (js/Highlight.)] (doseq [[_ r] ranges] (.add h r)) h))
        (.delete (.-highlights js/CSS) highlight-name)))
    ;; Two pins can start at one point, and a badge drawn over another hides
    ;; it and takes its clicks. Each badge at a taken point moves right by the
    ;; width of the badges already there. The width is measured, because a
    ;; three-digit label makes a badge 28px wide where one digit makes it 18px
    ;; (plans/pin-numbering-reuse-and-tombstones.md §11).
    (let [next-x (volatile! {})]
     (doseq [[pin rng] ranges]
      (when-let [^js r (first (visible-rects rng container))]
        (let [b (el "button" "question-pin-badge")
              start [(js/Math.round (- (.-left r) 10)) (js/Math.round (.-top r))]
              x (get @next-x start (first start))]
          (set! (.-type b) "button")
          (set! (.-textContent b) (str (:label pin)))
          (.setAttribute b "aria-label" (str "Pin " (:label pin)
                                          (when (seq (:question pin)) (str ": " (:question pin)))))
          (set! (.. b -style -left) (str x "px"))
          (set! (.. b -style -top) (str (js/Math.round (- (.-top r) 10)) "px"))
          (.addEventListener b "mousedown" (fn [e] (.preventDefault e)))
          (.addEventListener b "click"
            (fn [_] (when on-open-pin
                      (on-open-pin pin {:top (.-top r) :bottom (.-bottom r)
                                        :left (.-left r) :right (.-right r)}))))
          (.appendChild badges b)
          ;; Appended first, so the badge has a width to read.
          (vswap! next-x assoc start (+ x (.-offsetWidth b) 2))))))))

(defn- finger-bands
  "One rect per visual line of `rects`, as maps. Outlining the raw rects draws
   a box around every inline fragment, and two nested ones around a `<code>`
   run (`freememo.line-bands`)."
  [rects]
  (line-bands/bands
    (map (fn [^js r] {:left (.-left r) :top (.-top r)
                      :right (.-right r) :bottom (.-bottom r)})
      rects)))

(defn- paint-finger!
  "Outline the finger's range where it is visible inside the pane, and point
   at it from the pane's edge when it is not (§6.5.1, §6.5.2)."
  [{:keys [^js container ^js finger !state]}]
  (clear! finger)
  (when-let [rng (some->> (:finger @!state) (range-for container))]
    (let [c (view-box container)
          ^js box (.getBoundingClientRect rng)
          rects (visible-rects rng container)]
      (if (seq rects)
        (doseq [{:keys [left top right bottom]} (finger-bands rects)]
          (let [o (el "div" "question-finger")]
            (set! (.. o -style -left) (str (- left 2) "px"))
            (set! (.. o -style -top) (str (- top 2) "px"))
            (set! (.. o -style -width) (str (+ (- right left) 4) "px"))
            (set! (.. o -style -height) (str (+ (- bottom top) 4) "px"))
            (.appendChild finger o)))
        (let [below? (>= (.-top box) (:bottom c))
              m (el "div" (str "question-finger-edge question-finger-edge--"
                            (if below? "below" "above")))]
          (set! (.-textContent m) (if below? "↓" "↑"))
          (set! (.. m -style -left) (str (+ (:left c) (/ (- (:right c) (:left c)) 2) -12) "px"))
          (set! (.. m -style -top) (str (if below? (- (:bottom c) 28) (+ (:top c) 4)) "px"))
          (.appendChild finger m))))))

(defn- hide-ask!
  "Hide the Ask button, or the card that holds it, and close the card's popup."
  [{:keys [^js ask menu]}]
  (set! (.. ask -style -display) "none")
  (when-let [close! (:close! menu)] (close!)))

(defn- place-ask!
  "Show the Ask button, or the card that holds it, beside the live selection,
   or hide it. A card placed above the selection gets `fmt-above`, which
   opens its popup upward (index.css)."
  [{:keys [^js container ^js ask menu] :as handle}]
  (if-let [rng (live-range container)]
    (let [^js box (.getBoundingClientRect rng)
          con (view-box container)]
      (set! (.. ask -style -display) "block")
      (if-let [p (sel-place/place
                   (cond-> {:selection {:top (.-top box) :bottom (.-bottom box)}
                            :focus-x (.-right box) :rtl? false
                            :container {:top (:top con) :bottom (:bottom con)}
                            :viewport {:width (.-innerWidth js/window) :height (.-innerHeight js/window)}
                            :menu {:width (.-offsetWidth ask) :height (.-offsetHeight ask)}}
                     ;; The card is as tall as the editor's format menu, so it
                     ;; places as that menu does: beside the selection, or
                     ;; over it when nothing clear fits. A selection that
                     ;; fills the pane then keeps its Ask.
                     menu (-> (assoc :allow-overlap? true)
                              (assoc-in [:selection :left] (.-left box))
                              (assoc-in [:selection :right] (.-right box))
                              (assoc-in [:container :left] (:left con))
                              (assoc-in [:container :right] (:right con)))))]
        (do (set! (.. ask -style -left) (str (js/Math.round (:left p)) "px"))
            (set! (.. ask -style -top) (str (js/Math.round (:top p)) "px"))
            (when menu
              (if (= :above (:side p))
                (.add (.-classList ask) "fmt-above")
                (.remove (.-classList ask) "fmt-above"))))
        (hide-ask! handle)))
    (hide-ask! handle)))

(defn- repaint! [handle]
  (paint-pins! handle)
  (paint-finger! handle))

(defn ask-current!
  "Open the popover for the live selection, as the Ask button does. Post: true
   when there was a selection to ask about."
  [{:keys [container !state] :as handle}]
  (if-let [c (capture container (:model @!state))]
    (do (hide-ask! handle)
        (when-let [f (:on-ask @!state)] (f c))
        true)
    false))

(defn- body-replaced?
  "Whether the mutation `records` replaced the whole body of `container`:
   it has children, and each of them was added in this batch. An edit
   rebuilds one line, so it never makes this true; a new document does."
  [^js container records]
  (let [added (js/Set.)]
    (doseq [^js r (array-seq records)]
      (when (identical? container (.-target r))
        (doseq [n (array-seq (.-addedNodes r))] (.add added n))))
    (and (pos? (.-size added))
         (pos? (.-childElementCount container))
         (every? #(.has added %) (array-seq (.-children container))))))

(defn install!
  "Attach pins, the finger and the Ask button to `container`.
   `callbacks`: {:on-ask (fn [capture]) :on-open-pin (fn [pin rect])
   :model :blocks|:source :cards-menu (fn [hide!] menu)}, `:model` being the
   container's text model. With `:cards-menu`, the Ask button sits in a card
   above the Cards section that `cards-menu` builds
   (`format-menu/selection-cards-menu`, plans/code-pane-generate-settings.md).
   `hide!` hides that card.
   Post: a handle for `set-pins!`, `set-finger!`, `ask-current!` and
         `teardown!`. The layer repaints itself on scroll, resize, and any
         change to the pane's DOM — a new document, or KaTeX typesetting."
  [^js container callbacks]
  (let [layer (el "div" "question-pin-layer")
        badges (el "div" "question-pin-layer__badges")
        finger (el "div" "question-pin-layer__finger")
        cards-menu (when-not (= :quill (:model callbacks)) (:cards-menu callbacks))
        ask-btn (if cards-menu
                  (el "button" "fmt-btn fmt-item question-pin-ask")
                  (el "button" "btn btn-sm btn-primary question-pin-ask"))
        ;; `ask` is the node that is placed beside the selection: the button
        ;; alone, or the card that holds it and the Cards section.
        ask (if cards-menu (el "div" "format-menu question-pin-menu") ask-btn)
        !float (atom nil)
        menu (when cards-menu (cards-menu (fn [] (some-> @!float hide-ask!))))
        !state (atom (merge callbacks {:pins [] :source-pins [] :finger nil}))
        ;; The editor's own format menu is its Ask (§2.1), so a :quill layer
        ;; shows no Ask button.
        quill? (= :quill (:model callbacks))
        handle {:container container :layer layer :badges badges :finger finger
                :ask ask :menu menu :!state !state :!located (atom {})}
        _ (reset! !float handle)
        !frame (atom nil)
        schedule! (fn []
                    (when-not @!frame
                      (reset! !frame (js/requestAnimationFrame
                                       (fn [] (reset! !frame nil)
                                         (repaint! handle)
                                         (when-not quill? (place-ask! handle)))))))
        ;; Quill rebuilds a line when it is edited, so a pin is found again
        ;; once the edits pause (§3.2.3). 300 ms is chosen, not measured.
        !relocate-timer (atom nil)
        relocate-soon! (fn []
                         (some-> @!relocate-timer js/clearTimeout)
                         (reset! !relocate-timer
                           (js/setTimeout (fn [] (reset! !relocate-timer nil)
                                            (relocate! handle) (schedule!))
                             300)))
        on-up (fn [_] (js/setTimeout #(place-ask! handle) 0))
        on-selection (fn [_] (when-not (live-range container)
                               (hide-ask! handle)))
        ;; A new body (a Learn Next keeps the editor) finds the pins again
        ;; and repaints at once, in the task that put the body in. With the
        ;; 300 ms wait, the previous topic's badges stayed on the next body
        ;; (plans/learn-next-speed/issues/04-pin-layers-keep-frames.md).
        observer (js/MutationObserver. (fn [records _]
                                         (if (and quill? (body-replaced? container records))
                                           (do (relocate! handle) (repaint! handle))
                                           (do (schedule!)
                                               (when quill? (relocate-soon!))))))]
    (set! (.-type ask-btn) "button")
    (if cards-menu
      (let [label (el "span" "fmt-item-label")]
        (set! (.-innerHTML ask-btn) (icon-paths/svg-markup :circle-help 18))
        (set! (.-textContent label) "Ask")
        (.appendChild ask-btn label)
        (.appendChild ask ask-btn)
        (.appendChild ask (:section menu)))
      (set! (.-textContent ask-btn) "Ask"))
    (.setAttribute ask-btn "aria-label" "Ask about the selected passage")
    (set! (.. ask -style -display) "none")
    ;; The mousedown default would move focus and collapse the selection before
    ;; the click reads it (§6.2.2, .claude/rules/modals-keyboard.md "Modal Focus Management").
    ;; On the card this covers every control, as `keep-selection!` does in the
    ;; format menu.
    (.addEventListener ask "mousedown" (fn [e] (.preventDefault e)))
    (.addEventListener ask-btn "click" (fn [_] (ask-current! handle)))
    (.appendChild layer badges)
    (.appendChild layer finger)
    (.appendChild layer ask)
    (.appendChild (.-body js/document) layer)
    (when-not quill?
      (.addEventListener container "mouseup" on-up)
      (.addEventListener container "keyup" on-up))
    ;; Capture on the document: a scroll does not bubble, and the element
    ;; that scrolls is often an ancestor of `container`. In the source view
    ;; `container` is the `code` element and its `pre` scrolls, so a listener
    ;; on `container` never fired and a badge stayed where it was drawn
    ;; (plans/code-pane-generate-settings.md). The rAF in `schedule!`
    ;; coalesces the extra events from other scrollers.
    (.addEventListener js/document "scroll" schedule! true)
    (.addEventListener js/window "resize" schedule!)
    (.addEventListener js/document "selectionchange" on-selection)
    (.observe observer container #js {:childList true :subtree true :characterData true})
    (let [;; Electric may mount a re-keyed layer before it unmounts the old
          ;; one, so a teardown removes the registry entry only when it is
          ;; still its own.
          token (js-obj)
          handle (assoc handle
                   :token token
                   :schedule! schedule!
                   :relocate! #(relocate! handle)
                   :teardown!
                   (fn []
                     (.disconnect observer)
                     (some-> @!relocate-timer js/clearTimeout)
                     (when (identical? token (:token (.get !layers container)))
                       (.delete !layers container))
                     (.removeEventListener container "mouseup" on-up)
                     (.removeEventListener container "keyup" on-up)
                     (.removeEventListener js/document "scroll" schedule! true)
                     (.removeEventListener js/window "resize" schedule!)
                     (.removeEventListener js/document "selectionchange" on-selection)
                     (when (exists? js/Highlight)
                       (.delete (.-highlights js/CSS) highlight-name))
                     (when-let [t (:teardown! menu)] (t))
                     (.remove layer)))]
      (.set !layers container handle)
      handle)))

(defn set-pins!
  "Show `pins` ([{:id :label :question :status :range}]) in the pane. On a
   :quill layer the server's `:range` is ignored: each pin is found in the
   live editor by its quote (`relocate!`)."
  [{:keys [!state schedule! relocate!]} pins]
  (if (= :quill (:model @!state))
    (do (swap! !state assoc :source-pins (vec pins))
        (relocate!))
    (swap! !state assoc :pins (vec pins)))
  (schedule!)
  nil)

(defn set-scope!
  "Give the layer the view `scope` that its placement rule reads, and find
   the pins again under it. A kept layer gets a new scope when the editor
   shows another topic (plans/learn-next-speed/issues/04-pin-layers-keep-frames.md).
   Post: no effect when `scope` is the scope the layer has. Only a :quill
         layer reads a scope, so only a :quill layer finds its pins again."
  [{:keys [!state schedule! relocate!]} scope]
  (when (not= scope (:scope @!state))
    (swap! !state assoc :scope scope)
    (when (= :quill (:model @!state)) (relocate!))
    (schedule!))
  nil)

(defn located
  "The atom of a :quill layer's {pin-id {:range :placement}}, which changes
   each time the pins are found again. Empty on other layers."
  [{:keys [!located]}]
  !located)

(defn set-finger!
  "Point at `location` in the pane, or stop pointing when it is nil. With
   `scroll?`, also scroll the pane so the passage is in view (§6.5.4)."
  [{:keys [container !state schedule!]} location scroll?]
  (let [location (some->> location (resolve-location container))]
    (swap! !state assoc :finger location)
    (when-let [^js rng (when (and scroll? location) (range-for container location))]
      (let [^js node (.-startContainer rng)
            ^js target (if (= 1 (.-nodeType node)) node (.-parentElement node))]
        (.scrollIntoView target #js {:behavior "smooth" :block "center"}))))
  (schedule!)
  nil)

(defn teardown! [{:keys [teardown!]}] (teardown!))
