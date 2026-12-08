(ns freememo.selected-passage
  "The passage a card action takes: what the reader selected, on whichever
   surface holds it (plans/editor-pane-toggle.md §5).

   Generate, Generate with Prompt, Compare models, Extract, Add new card and
   Add cloze card… all read it, so the order the surfaces are tried in is stated once, here:
   a read-only rendered surface (the code pane's Markdown view, or a Google
   Doc snapshot), then the code pane's source view, then the PDF text layer
   (for Add new card and Add cloze card… only, which pass `{:pdf? true}`),
   then the document
   editor. A read-only selection is the live DOM selection, so it wins over a
   Quill range the editor may still hold from earlier. Generate, Generate with
   Prompt, Compare models and Extract do not read the PDF text layer
   (plans/cmd-shift-a-with-selection-should-place-it-in-the.md, D2). With the
   editor pane hidden, the Quill fallback reads nothing, because hiding it
   calls `editor/release-selection!`.

   While a card shows over the topic body (`hide-body!`), no surface is read
   at all, and showing the card released the body's selection
   (plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md D3)."
  (:require
   [clojure.string :as str]
   [freememo.cloze-context :as cloze-context]
   [freememo.code-pane :as code-pane]
   [freememo.pdf-viewer :as pdf-viewer]
   [freememo.rich-text-editor :as editor]
   [freememo.util :as util]))

(defn pdf-passage-html
  "Post: `text`, a selection from the PDF text layer, as escaped plain text in
   one paragraph. The text layer breaks the text at each line of the page, so
   every run of white space, line breaks included, becomes one space, and the
   ends are trimmed."
  [text]
  (str "<p>"
    (-> (str/trim (or text ""))
      (str/replace #"\s+" " ")
      (str/escape {\& "&amp;" \< "&lt;" \> "&gt;"}))
    "</p>"))

(defn surface-order
  "The surfaces `current` tries, in order. The PDF text layer is tried only
   with {:pdf? true} in `opts`."
  [opts]
  (if (:pdf? opts)
    [:rendered :code-source :pdf :editor]
    [:rendered :code-source :editor]))

(defn passage
  "The Selected Passage, as a pure step over the surfaces.

   Pre : `body-hidden?` is true while a card shows over the topic body
         (`hide-body!`). `read` takes a surface of `surface-order` and gives
         its passage, or nil when it holds no selection.
   Post: nil while the body is hidden, and then `read` is never called: a
         DOM selection left in a hidden surface is out of reach
         (plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md D3).
         Otherwise the first passage `read` gives, trying the surfaces in
         `surface-order`, or nil."
  [body-hidden? opts read]
  (when-not body-hidden?
    (some read (surface-order opts))))

;; How many card layers cover the topic body now: one while a card shows over
;; it in the Viewer, a Learn Session or a Subset Review, else zero. A count,
;; not a flag, so the order in which one layer unmounts and the next mounts
;; does not matter.
(defonce !body-covers (atom 0))

(def ^:private body-surfaces
  "The surfaces of the topic body whose DOM selection `current` reads, besides
   the document editor."
  [(str "." code-pane/passage-surface-class) ".code-pane-source" ".pdfViewer"])

(defn hide-body!
  "A card now shows over the topic body. Its selection is released with the
   step that hiding the editor pane uses (`editor/release-selection!`), and a
   DOM selection that starts or ends in another surface of the body is
   dropped, so Back to topic shows the body with no selection. Until
   `show-body!`, `current` reads nothing. Returns nil."
  []
  (swap! !body-covers inc)
  #?(:cljs
     (do (editor/release-selection!)
         (when-let [sel (.getSelection js/window)]
           (let [in-body? (fn [n]
                            (let [el (when n (if (= 1 (.-nodeType n)) n (.-parentElement n)))]
                              (some #(some-> el (.closest %)) body-surfaces)))]
             (when (and (pos? (.-rangeCount sel))
                        (or (in-body? (.-anchorNode sel)) (in-body? (.-focusNode sel))))
               (.removeAllRanges sel))))))
  nil)

(defn show-body!
  "The card layer that `hide-body!` counted has gone. Returns nil."
  []
  (swap! !body-covers #(max 0 (dec %)))
  nil)

(defn body-hidden?
  "True while a card shows over the topic body."
  []
  (pos? @!body-covers))

(defn current
  "The reader's selection, from the first surface that holds one
   (`passage`, in `surface-order`).

   Pre : `opts` is {:pdf? true} to try the PDF text layer too, or absent.
         Client only; nil on the JVM.
   Post: nil while a card shows over the topic body (`body-hidden?`), or when
         no surface holds a selection. Otherwise
         {:html :text :surface}, where :html is non-empty and :surface is one
         of :rendered, :code-source, :pdf (only with :pdf?) or :editor.
         :index and :length are present iff :surface is :editor. :html keeps
         the form each surface gave before this namespace existed — rendered
         HTML, an escaped code block, or the editor's stored form. A :pdf
         passage is `pdf-passage-html`. :text can be blank (an image-only
         editor range), so each caller keeps its own rule for that."
  ([] (current nil))
  ([opts]
   #?(:clj nil
      :cljs
      (passage (body-hidden?) opts
        (fn [surface]
          (case surface
            :rendered
            (when-let [html (code-pane/rendered-selection-html)]
              {:html html :text (str (.getSelection js/window)) :surface :rendered})
            :code-source
            (when-let [text (code-pane/pane-selection-text)]
              {:html (code-pane/source-block-html text) :text text :surface :code-source})
            :pdf
            (when-let [text (pdf-viewer/selection-text)]
              {:html (pdf-passage-html text) :text text :surface :pdf})
            :editor
            (when-let [{:keys [html text index length]} (editor/get-selection-html!)]
              (when (seq html)
                {:html html :text text :surface :editor :index index :length length}))))))))

(def ^:private block-selector
  "The elements a rendered surface's Cloze Context is cut from: the nearest of
   them around the selection's start is its block."
  "p, li, h1, h2, h3, h4, h5, h6, td, th, dt, dd, blockquote, pre, figcaption, caption")

(defn- range-offsets
  "Post: [start end], the offsets of the live range `rng` in `range-text` of
   `block`'s contents. A range that ends outside `block` ends at the end of
   that text. `range-text` takes a Range and gives its text."
  [block rng range-text]
  #?(:clj nil
     :cljs
     (let [offset-to (fn [node offset]
                       (let [r (.createRange js/document)]
                         (.setStart r block 0)
                         (.setEnd r node offset)
                         (count (range-text r))))
           start (offset-to (.-startContainer rng) (.-startOffset rng))]
       [start (if (.contains block (.-endContainer rng))
                (offset-to (.-endContainer rng) (.-endOffset rng))
                (offset-to block (.. block -childNodes -length)))])))

(defn- block-text
  "Post: `range-text` of all of `block`'s contents."
  [block range-text]
  #?(:clj nil
     :cljs (let [r (.createRange js/document)]
             (.selectNodeContents r block)
             (range-text r))))

(defn- live-cloze-html
  "The Cloze text from the live selection under the element `selector`
   names. `block-of` gives the block for the root and the range's start
   element, or nil when it finds none. `range-text` gives a Range's text, as
   the block's text counts it. `build` is a `freememo.cloze-context` builder.
   Post: nil when there is no such selection or no block."
  [selector block-of range-text build]
  #?(:clj nil
     :cljs
     (when-let [[sel root] (util/selection-root selector)]
       (let [rng (.getRangeAt sel 0)
             start (.-startContainer rng)
             start-el (if (= 1 (.-nodeType start)) start (.-parentElement start))]
         (when-let [block (block-of root start-el)]
           (let [[s e] (range-offsets block rng range-text)]
             (build (block-text block range-text) s e)))))))

(defn- dom-text
  "A Range's text as the DOM gives it: the text of its text nodes."
  [rng]
  #?(:clj nil :cljs (.toString rng)))

#?(:cljs
   (defn- layer-parts
     "Post: the text nodes under `node` in document order, and :br for each
      `<br>`, as `cloze-context/text-layer-text` takes them."
     [node]
     (case (.-nodeType node)
       3 [(.-data node)]
       1 (if (= "BR" (.-tagName node))
           [:br]
           (mapcat layer-parts (array-seq (.-childNodes node))))
       11 (mapcat layer-parts (array-seq (.-childNodes node)))
       [])))

(defn- text-layer-range-text
  "A Range's text in a PDF text layer: each `<br>` that ends a line of the
   page is a newline, which `Range.toString` would drop."
  [rng]
  #?(:clj nil
     :cljs (cloze-context/text-layer-text (layer-parts (.cloneContents rng)))))

(defn cloze-html
  "The Cloze text that Add cloze card… makes from `passage`: the Cloze Context
   with the passage as `{{c1::…}}`, in one `<p>`. It is escaped plain text,
   except from the editor, which keeps its stored form
   (plans/cmd-shift-a-with-selection-should-place-it-in-the.md, D17, D23).

   Pre : `passage` came from `current`, in the same turn, so the selection
         it read is still the live one. A :pdf passage needs `current` called
         with {:pdf? true}, as Add cloze card… calls it. Client only;
         nil on the JVM.
   Post: nil when `passage` is nil or its text is blank. Otherwise:
         :rendered    the sentences of the nearest block element around the
                      selection's start (`block-selector`), or of the surface
                      itself when no such element holds it. A selection that
                      leaves the block is cut at the block's end.
         :code-source the lines that hold the selection, line breaks kept.
         :editor      the sentences that hold the selection, in the
                      editor's stored form, so bold, italic, links and
                      formulas survive (`editor/selection-cloze-html!`).
         :pdf         the sentences that hold the selection, in the text
                      layer of the page where it starts, line ends as spaces
                      (`cloze-context/text-layer-text`). A selection that
                      leaves the page is cut at the page's end. A selection
                      that starts outside every text layer is c1 alone."
  [passage]
  #?(:clj nil
     :cljs
     (when-not (str/blank? (:text passage))
       (case (:surface passage)
         :rendered
         (live-cloze-html (str "." code-pane/passage-surface-class)
           (fn [root el]
             (let [block (some-> el (.closest block-selector))]
               (if (and block (.contains root block)) block root)))
           dom-text cloze-context/cloze-html)
         :code-source
         ;; Every text node under the `code` element is the source
         ;; (code-pane/SourceView); a pin layer may add nodes beside it.
         (live-cloze-html ".code-pane-source"
           (fn [root _] (or (.querySelector root "code") root))
           dom-text cloze-context/cloze-lines-html)
         :pdf
         ;; A span of the text layer is often part of a line, and no element
         ;; groups a line, so the block is the page's whole text layer
         ;; (`cloze-context/text-layer-text`, D2, D23).
         (or (live-cloze-html ".pdfViewer"
               (fn [root el]
                 (let [layer (some-> el (.closest ".textLayer"))]
                   (when (and layer (.contains root layer)) layer)))
               text-layer-range-text cloze-context/cloze-html)
           (cloze-context/cloze-html (:text passage) 0 (count (:text passage))))
         :editor
         (editor/selection-cloze-html!)
         nil))))

(defn mark!
  "Highlight `passage` where it was taken from.

   Pre : `passage` came from `current`, or is nil.
   Post: an :editor passage is highlighted with `opts`, as
         `editor/highlight-range!` takes them. Any other passage (:rendered,
         :code-source, :pdf), or nil, is left alone: those surfaces are
         read-only and have nothing to mark.
         Returns nil."
  [passage & opts]
  #?(:clj nil
     :cljs (when (= :editor (:surface passage))
             (apply editor/highlight-range! (:index passage) (:length passage) opts)))
  nil)

(defn flash!
  "Flash `passage` once where it was taken from, so the reader sees it become
   an item.
   Pre : `passage` came from `current`, or is nil.
   Post: an :editor passage flashes, and its document is not changed. Any
         other passage, or nil, is left alone. Returns nil."
  [passage]
  #?(:clj nil
     :cljs (when (= :editor (:surface passage))
             (editor/flash-range! (:index passage) (:length passage))))
  nil)
