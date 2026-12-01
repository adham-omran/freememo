(ns freememo.selected-passage
  "The passage a card action takes: what the reader selected, on whichever
   surface holds it (plans/editor-pane-toggle.md §5).

   Generate, Generate with Prompt, Compare models, Extract and Add new card
   all read it, so the order the surfaces are tried in is stated once, here:
   a read-only rendered surface (the code pane's Markdown view, or a Google
   Doc snapshot), then the code pane's source view, then the PDF text layer
   (for Add new card only, which passes `{:pdf? true}`), then the document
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
  "Post: [start end], the offsets of the live range `rng` in the text of
   `block`. A range that ends outside `block` ends at the end of its text."
  [block rng]
  #?(:clj nil
     :cljs
     (let [offset-to (fn [node offset]
                       (let [r (.createRange js/document)]
                         (.setStart r block 0)
                         (.setEnd r node offset)
                         (count (.toString r))))
           start (offset-to (.-startContainer rng) (.-startOffset rng))]
       [start (if (.contains block (.-endContainer rng))
                (offset-to (.-endContainer rng) (.-endOffset rng))
                (count (.-textContent block)))])))

(defn- live-cloze-html
  "The Cloze text from the live selection under the element `selector`
   names. `block-of` gives the block for the root and the range's start
   element. `build` is a `freememo.cloze-context` builder."
  [selector block-of build]
  #?(:clj nil
     :cljs
     (when-let [[sel root] (util/selection-root selector)]
       (let [rng (.getRangeAt sel 0)
             start (.-startContainer rng)
             start-el (if (= 1 (.-nodeType start)) start (.-parentElement start))
             block (block-of root start-el)
             [s e] (range-offsets block rng)]
         (build (.-textContent block) s e)))))

(defn cloze-html
  "The Cloze text that Add cloze card… makes from `passage`: the Cloze Context
   with the passage as `{{c1::…}}`, as escaped plain text in one `<p>`
   (plans/cmd-shift-a-with-selection-should-place-it-in-the.md, D17, D23).

   Pre : `passage` came from `current`, called with no options, in the same
         turn, so the selection it read is still the live one. Client only;
         nil on the JVM.
   Post: nil when `passage` is nil or its text is blank. Otherwise:
         :rendered    the sentences of the nearest block element around the
                      selection's start (`block-selector`), or of the surface
                      itself when no such element holds it. A selection that
                      leaves the block is cut at the block's end.
         :code-source the lines that hold the selection, line breaks kept.
         :editor      the sentences of the line that holds the selection's
                      start, as plain text. Ticket 05 makes it keep the
                      editor's formatting.
         The PDF text layer is ticket 06."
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
           cloze-context/cloze-html)
         :code-source
         ;; Every text node under the `code` element is the source
         ;; (code-pane/SourceView); a pin layer may add nodes beside it.
         (live-cloze-html ".code-pane-source"
           (fn [root _] (or (.querySelector root "code") root))
           cloze-context/cloze-lines-html)
         :editor
         (when-let [{:keys [text start end]} (editor/selection-line!)]
           (cloze-context/cloze-html text start end))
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
