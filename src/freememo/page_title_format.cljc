(ns freememo.page-title-format
  "The words and the format of the browser tab title
   (plans/reactive-page-title.md §1).

   NO requires. Both peers read the same plain literals, and a CLJ test loads
   this namespace with PostgreSQL stopped.")

(def brand "FreeMemo")

(def tab-labels
  "Tab keyword → the word its tab title uses.

   `:knowledge` reads \"Knowledge\", not the nav text \"Facts\". A keyword absent
   here is a tab `Main` does not know, and its title reads Not found."
  {:home "Home"
   :viewer "Viewer"
   :library "Library"
   :learn "Learn"
   :schedule "Schedule"
   :curriculum "Curriculum"
   :quiz "Quiz"
   :comprehension "Comprehension"
   :search "Search"
   :knowledge "Knowledge"
   :graph "Graph"
   :import "Import"
   :help "Help"
   :settings "Settings"
   :credits "Credits"})

(defn known-tab?
  "True when `tab` is a key of `tab-labels`, the tabs `Main` mounts a page for.
   False for any other value, nil and a non-keyword included. `Main` mounts the
   Not Found Page for a tab that is not known
   (plans/do-not-resolve-what-does-not-exist.md D4)."
  [tab]
  (contains? tab-labels tab))

(def self-titled-tabs
  "Tabs whose page writes its own title, because a route under them names an
   item. `Main` writes the tab label for every other tab, so exactly one writer
   owns the title on any route."
  #{:viewer :schedule :curriculum :knowledge})

(defn walkthrough-name
  "The tab name of the walkthrough named `display-name`, of the repository
   titled `repo-title` (plans/repository-home.md §4.3.5), or nil when there
   is no such walkthrough."
  [display-name repo-title]
  (when (and display-name repo-title) (str display-name " (" repo-title ")")))

(defn card-name
  "The tab name of a card's Card Page (plans/supermemo-like-view-of-cards.md
   D3): its one-line label (freememo.card-row-label), then its kind label in
   parentheses, or nil when there is no such card."
  [label kind-label]
  (when (and label kind-label) (str label " (" kind-label " card)")))

(def local-mark "Local")

(defn page-title
  "Pre: item-name is a page's name as a string, or nil when the page's item
   does not exist. `local?` is true in a Local Install.
   Post: `<item-name> | FreeMemo`, or `<item-name> | FreeMemo Local` when
   `local?`. A name with no visible character reads Untitled, and nil reads
   Not found."
  ([item-name] (page-title item-name false))
  ([item-name local?]
   (str (cond
          (nil? item-name) "Not found"
          (re-find #"\S" item-name) item-name
          :else "Untitled")
     " | " brand (when local? (str " " local-mark)))))
