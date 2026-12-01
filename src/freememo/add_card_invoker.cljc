(ns freememo.add-card-invoker
  "The owner of :add-new and :add-cloze. Each opens AddCardModal.
   :add-new places the reader's selection by card kind when there is one: the
   answer of a Basic card, the Cloze text of a Cloze card, the list items of an
   Overlapping card (card-modals/seat-passage, docs/adr/0004). The Question
   stays empty. :add-cloze opens a Cloze card whose Cloze text is the Cloze
   Context, with the passage as c1 (docs/adr/0005).
   It renders no control. The right-click menu, the compact toolbar pair, the
   palette and ⌘⇧A all reach it through the command bus (plans/toolbar-card-actions-fold.md §2)."
  (:require
   [clojure.string :as str]
   [hyperfiddle.electric3 :as e]
   [freememo.selected-passage :as selected-passage]
   [freememo.card-modals :refer [AddCardModal]]
   [freememo.command-bus :as bus]))

(defn- prefill-from-selection!
  "The modal's prefill map for the reader's current selection. Add new card and
   Add cloze card… are the actions that read a PDF text-layer selection too
   (D2, D23).
   Post: {:passage html} when a surface holds non-blank text, and that passage
         is marked gold. Otherwise {} and nothing is marked. Gold is Generate's
         mark: \"a card was made from this passage\". The modal decides which
         field the passage fills, by the kind it mounts with."
  []
  #?(:clj {}
     :cljs (let [passage (selected-passage/current {:pdf? true})
                 taken? (not (str/blank? (:text passage)))]
             (when taken?
               (selected-passage/mark! passage :color "var(--color-highlight-gold)"))
             (if taken? {:passage (:html passage)} {}))))

(defn- cloze-prefill-from-selection!
  "The modal's prefill map for Add cloze card… (docs/adr/0005).
   Post: {:primary cloze-html :caret :end} when a surface holds non-blank
         text, where cloze-html is the Cloze Context with the passage as c1
         (`selected-passage/cloze-html`). An editor passage is marked gold,
         and only the passage, not its context (D22). Otherwise {}: the
         Cloze text field still takes the focus, as it does on any Cloze card.
         A PDF text-layer selection counts, as for Add new card (D2, D23)."
  []
  #?(:clj {}
     :cljs (let [passage (selected-passage/current {:pdf? true})
                 html (selected-passage/cloze-html passage)]
             (if html
               (do (selected-passage/mark! passage :color "var(--color-highlight-gold)")
                   {:primary html :caret :end})
               {}))))

(e/defn AddCardInvoker
  "Pre : mounted once per viewed topic, by CardActionsHost.
   Post: while mounted, :add-new and :add-cloze are available. Each :add-new
         opens one AddCardModal seeded with the current selection, by the
         reader's card kind. Each :add-cloze opens one as a Cloze card, with the
         Cloze Context of the selection, and leaves the reader's kind as it
         was (D21)."
  [user-id topic-id root-topic-id card-type]
  (e/client
    (let [!show-add (atom false)
          show-add (e/watch !show-add)
          !card-kind (atom card-type)
          ;; Only :passage is ever set here. Create copy… fills the
          ;; modal's own keys (:primary, :answer, :ol).
          !prefill (atom {})
          ;; Add cloze card… has a modal of its own, so its kind atom never
          ;; touches !card-kind. A kind switch inside it writes !cloze-kind,
          ;; so each invocation sets it back to cloze.
          !show-cloze (atom false)
          show-cloze (e/watch !show-cloze)
          !cloze-kind (atom "cloze")
          !cloze-prefill (atom {})]
      (bus/publish-invoker! :add-new
        (fn []
          (reset! !prefill (prefill-from-selection!))
          (reset! !show-add true)))
      (bus/publish-invoker! :add-cloze
        (fn []
          (reset! !cloze-kind "cloze")
          (reset! !cloze-prefill (cloze-prefill-from-selection!))
          (reset! !show-cloze true)))
      (e/on-unmount (fn []
                      (bus/retract-invoker! :add-new)
                      (bus/retract-invoker! :add-cloze)))
      (when show-add
        (AddCardModal (fn [] (reset! !show-add false))
          !card-kind !prefill topic-id root-topic-id user-id nil))
      (when show-cloze
        (AddCardModal (fn [] (reset! !show-cloze false))
          !cloze-kind !cloze-prefill topic-id root-topic-id user-id nil)))))
