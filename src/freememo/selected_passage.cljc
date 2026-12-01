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
   calls `editor/release-selection!`."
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

(defn current
  "The reader's selection, from the first surface that holds one.

   Pre : `opts` is {:pdf? true} to try the PDF text layer too, or absent.
         Client only; nil on the JVM.
   Post: nil when no surface holds a selection. Otherwise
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
      (if-let [html (code-pane/rendered-selection-html)]
        {:html html :text (str (.getSelection js/window)) :surface :rendered}
        (if-let [text (code-pane/pane-selection-text)]
          {:html (code-pane/source-block-html text) :text text :surface :code-source}
          (if-let [text (when (:pdf? opts) (pdf-viewer/selection-text))]
            {:html (pdf-passage-html text) :text text :surface :pdf}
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
