(ns freememo.library-page
  "Library tab — documents tree or all-cards view, toggled via URL sub-route.
   /library/documents = knowledge tree, /library/cards = LibraryCardsView.
   Bare /library is a legacy alias for the documents tree."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [hyperfiddle.router5 :as r]
   [freememo.knowledge-tree :refer [DocumentTreeView document-kind-options]]
   [freememo.library-cards :refer [LibraryCardsView LibraryViewToggle]]
   [freememo.held-counter :as held-counter]
   [freememo.math :as math]))

(e/defn LibraryPage
  "`live-sub` is the sub-view segment of the route, and `shown?` is false while
   Main keeps the page mounted behind another tab. A hidden page keeps the
   sub-view it last showed, and its server watches hold their last revision
   (plans/low-end-tablet-performance/issues/17-keep-library-alive.md)."
  [user-id navigate! live-sub shown?]
  (e/client
    (let [sub (e/with-cycle [held ::held-counter/none]
                (held-counter/held-value shown? held live-sub))
          cards-view? (= 'cards sub)]
     (binding [held-counter/shown? shown?]
      (dom/div
        (dom/props {:class "page-container"
                    :style {:height "100%" :display "flex" :flex-direction "column"}})
        ;; Warm KaTeX for the card editors a row click opens. This is the one
        ;; editor-bearing route with nothing else to start the load, so without it
        ;; the whole 275 KB fetch sits inside the mount's katex-wait-ms race.
        ;; A sibling form, not a form inside the `if` branch: a non-final form
        ;; there would be an unused expression Electric may drop (docs/electric-patterns.md,
        ;; 'Every Expression in a `let` Body Must Be Used'). Toggling sub-routes
        ;; re-runs it for free — `ensure!` memoizes per group.
        (when cards-view? (e/snapshot (math/prefetch-katex!)))
        (if cards-view?
          (let [refresh (held-counter/HeldCounter user-id :refresh)]
            (LibraryCardsView user-id navigate! refresh))
          (let [!filter-text (atom "")
                filter-text (e/watch !filter-text)
                !kind-filter (atom "all")
                kind-filter (e/watch !kind-filter)
                !status-filter (atom "all")
                status-filter (e/watch !status-filter)
                !sort-col (atom :added)
                sort-col (e/watch !sort-col)
                !sort-dir (atom :desc)
                sort-dir (e/watch !sort-dir)
                !tree-expanded (atom false)
                tree-expanded (e/watch !tree-expanded)
                ;; Sort command from column header clicks — [col default-dir]
                !sort-cmd (atom nil)
                sort-cmd (e/watch !sort-cmd)
                ;; React to header sort clicks — must be referenced to avoid Electric optimizing it away
                sort-applied (when (some? sort-cmd)
                               (let [[col default-dir] sort-cmd]
                                 (if (= col sort-col)
                                   (reset! !sort-dir (if (= sort-dir :asc) :desc :asc))
                                   (do (reset! !sort-col col)
                                     (reset! !sort-dir default-dir)))
                                 (reset! !sort-cmd nil)
                                 true))]

            ;; Reference sort-applied so Electric evaluates the binding
            (when sort-applied nil)

            ;; Header row: view toggle + search + filters + expand toggle
            (dom/div
              (dom/props {:class "library-controls"
                          :style {:display "flex" :align-items "center" :gap "12px"
                                  :margin-bottom "12px" :flex-wrap "wrap"}})

              (LibraryViewToggle navigate! false)

              (dom/input
                (dom/props {:type "text" :placeholder "Filter documents and extracts..."
                            :class "input library-document-search"
                            :aria-label "Filter documents"
                            :style {:flex "1" :min-width "140px"}})
                (dom/On "input" (fn [e] (reset! !filter-text (-> e .-target .-value))) nil))

              (dom/select
                (dom/props {:class "input library-document-filter" :aria-label "Filter by document type"})
                (e/for [[value label] (e/diff-by first document-kind-options)]
                  (dom/option (dom/props {:value value}) (dom/text label)))
                (dom/On "change" (fn [e] (reset! !kind-filter (-> e .-target .-value))) nil))

              (dom/select
                (dom/props {:class "input library-document-filter" :aria-label "Filter by reading status"})
                (dom/option (dom/props {:value "all"}) (dom/text "Any status"))
                (dom/option (dom/props {:value "not-started"}) (dom/text "Not started"))
                (dom/option (dom/props {:value "in-progress"}) (dom/text "In progress"))
                (dom/option (dom/props {:value "complete"}) (dom/text "Complete"))
                (dom/option (dom/props {:value "unsynced"}) (dom/text "Unsynced"))
                (dom/On "change" (fn [e] (reset! !status-filter (-> e .-target .-value))) nil))

              (dom/button
                (dom/props {:class "input library-expand-toggle"
                            :aria-pressed (if tree-expanded "true" "false")
                            :style {:flex-shrink "0" :cursor "pointer"}})
                (dom/text (if tree-expanded "Collapse all" "Expand all"))
                (dom/On "click" (fn [_] (swap! !tree-expanded not)) nil)))

            ;; Tree view
            (DocumentTreeView user-id navigate! filter-text
              sort-col sort-dir kind-filter status-filter tree-expanded !sort-cmd))))))))
