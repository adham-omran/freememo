(ns freememo.selected-passage
  "The passage a card action takes: what the reader selected, on whichever
   surface holds it (plans/editor-pane-toggle.md §5).

   Generate, Generate with Prompt, Compare models, Extract and Add new card
   all read it, so the order the surfaces are tried in is stated once, here:
   a read-only rendered surface (the code pane's Markdown view, or a Google
   Doc snapshot), then the code pane's source view, then — for Add new card
   only, which passes `{:pdf? true}` — the PDF text layer, then the document
   editor. A read-only selection is the live DOM selection, so it wins over a
   Quill range the editor may still hold from earlier. Generate, Generate with
   Prompt, Compare models and Extract do not read the PDF text layer
   (plans/cmd-shift-a-with-selection-should-place-it-in-the.md, D2). With the
   editor pane hidden, the Quill fallback reads nothing, because hiding it
   calls `editor/release-selection!`."
  (:require
   [clojure.string :as str]
   [freememo.code-pane :as code-pane]
   [freememo.pdf-viewer :as pdf-viewer]
   [freememo.rich-text-editor :as editor]))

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
         HTML, an escaped code block, or the editor's stored form; a :pdf
         passage is `pdf-passage-html`. :text can be blank (an image-only
         editor range), so each caller keeps its own rule for that."
  ([] (current nil))
  ([{:keys [pdf?]}]
   #?(:clj (do pdf? nil)
      :cljs
      (if-let [html (code-pane/rendered-selection-html)]
        {:html html :text (str (.getSelection js/window)) :surface :rendered}
        (if-let [text (code-pane/pane-selection-text)]
          {:html (code-pane/source-block-html text) :text text :surface :code-source}
          (if-let [text (when pdf? (pdf-viewer/selection-text))]
            {:html (pdf-passage-html text) :text text :surface :pdf}
            (when-let [{:keys [html text index length]} (editor/get-selection-html!)]
              (when (seq html)
                {:html html :text text :surface :editor :index index :length length}))))))))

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
