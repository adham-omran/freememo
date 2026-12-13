(ns freememo.knowledge-tree
  "Contents tab — knowledge tree with flatten + virtual scroll."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.scroll :refer [Scroll-window]]
   [contrib.data :refer [clamp-left]]
   [clojure.string :as str]
   [freememo.navigation :as nav]
   [freememo.held-counter :as held-counter]
   [freememo.loading :as loading]
   [freememo.read-region :as read-region]
   [freememo.route-timing :as route-timing]
   [freememo.row-motion :as row-motion]
   [freememo.a11y :as a11y]
   [freememo.bibliography-form :as bibform]
   [freememo.viewport :as viewport]
   [freememo.tree-dnd :as tree-dnd]
   [freememo.context-menu-surface :as menu-surface]
   [freememo.neoreader-kinds :as nrkinds]
   [freememo.tooltip :as tooltip]
   [freememo.tape-table :as tape]
   [freememo.command-bus :as bus]
   [freememo.command-targets :as targets]
   [freememo.commands :as commands]
   [freememo.client-state :as cs]
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.topic-move :as topic-move])
   #?(:clj [freememo.user-state :as us])))

;; Server wrapper — _refresh param creates Electric reactive dependency
(defn get-tree-items* [_refresh user-id]
  #?(:clj (vec (db/get-knowledge-tree user-id))
     :cljs nil))

(defn get-tree-items-result* [_refresh user-id expansion]
  #?(:clj
     (read-region/measured-result :library-tree
       #(vec (db/get-library-tree-items user-id expansion)))
     :cljs (loading/region-success [])))

(defn search-query
  "The trimmed filter text, or nil when it is blank. A non-nil value puts the
   Library tree in search mode."
  [filter-text]
  (when-not (str/blank? filter-text)
    (str/trim filter-text)))

(defn toggle-id [ids id]
  (if (contains? ids id) (disj ids id) (conj ids id)))

(defn search-collapsed-ids
  "The rows the user collapsed in the search for q. The state records the
   query it belongs to, so a new search text opens every path again with no
   reset effect."
  [{state-q :q ids :ids} q]
  (if (= state-q q) ids #{}))

(defn open-for-query
  "The search state for q: unchanged when it already belongs to q, else every
   path open. The tree calls it on each query change, so a text the user
   returns to opens every path again too."
  [state q]
  (if (= (:q state) q) state {:q q :ids #{}}))

(defn toggle-search-collapsed [state q id]
  {:q q :ids (toggle-id (search-collapsed-ids state q) id)})

(defn tree-expansion
  "The expansion that the Library tree request carries. A search opens every
   path to a match, and its ids are the rows the user collapsed.

   A plain call, not an `if` in the e/defn body: an `if` would unmount the
   browse expansion during a search, and its remount re-runs the Expand all
   reset, which drops the rows the user opened before the search."
  [query search-collapsed browse-expansion]
  (if query
    {:mode :all :ids search-collapsed}
    browse-expansion))

(defn get-search-items-result* [_refresh user-id query]
  #?(:clj
     (read-region/measured-result :library-tree
       #(vec (db/get-library-search-items user-id query)))
     :cljs (loading/region-success [])))

#?(:clj
   (defn extract-roots [items]
     (filterv #(nil? (:topics/parent_id %)) items)))

#?(:clj
   (defn filter-root-topics [topics filter-text]
     (if (or (nil? filter-text) (str/blank? filter-text))
       topics
       (let [q (str/lower-case (str/trim filter-text))]
         (filterv #(str/includes? (str/lower-case (or (:topics/title %) "")) q) topics)))))

#?(:clj
   (defn sort-root-topics [topics sort-col sort-dir]
     (let [key-fn (case sort-col
                    :document #(str/lower-case (or (:topics/title %) ""))
                    :done #(if (pos? (:total-items %))
                             (/ (double (:done-items %)) (:total-items %))
                             2.0)
                    :synced #(if (pos? (:total-cards %))
                               (/ (double (:synced-cards %)) (:total-cards %))
                               2.0)
                    :added :topics/created_at
                    :topics/created_at)
           cmp (if (= sort-dir :asc) compare (fn [a b] (compare b a)))]
       (vec (sort-by key-fn cmp topics)))))

;; Root progress stats — reuses db/get-document-status for card counts
(defn get-root-stats* [_refresh user-id]
  #?(:clj (into {}
            (map (fn [row]
                   [(:topics/id row)
                    {:total-items (or (:total_items row) 0)
                     :done-items (or (:done_items row) 0)
                     :total-cards (or (:total_cards row) 0)
                     :synced-cards (or (:synced_cards row) 0)}]))
            (db/get-document-status user-id))
     :cljs {}))

(defn get-root-stats-result* [_refresh user-id]
  #?(:clj
     (read-region/measured-result :library-progress
       #(get-root-stats* _refresh user-id))
     :cljs (loading/region-success {})))

#?(:clj
   (defn attach-stats [roots stats-map]
     (mapv (fn [root]
             (merge root (get stats-map (:topics/id root)
                           {:total-items 0 :done-items 0 :total-cards 0 :synced-cards 0})))
       roots)))

#?(:clj
   (defn completion-status [{:keys [done-items total-items total-cards]}]
     (cond
       (and (pos? total-items) (= done-items total-items)) :complete
       (or (pos? done-items) (pos? total-cards)) :in-progress
       :else :not-started)))

#?(:clj
   (defn filter-by-kind [roots kind-filter]
     (if (= kind-filter "all")
       roots
       (filterv #(= (:topics/kind %) kind-filter) roots))))

(def document-kind-options
  [["all" "All types"]
   ["basic" "Topic"]
   ["pdf" "PDF"]
   ["epub" "EPUB"]
   ["web" "Web"]
   ["wikipedia" "Wikipedia"]
   ["markdown" "Markdown"]
   ["audio" "Audio"]
   ["score" "Score"]
   ["video" "Video"]
   ["video-playlist" "Video playlist"]
   ["youtube" "YouTube"]
   ["code" "Code"]
   ["supermemo" "SuperMemo"]
   ["poem" "Poem"]])

#?(:clj
   (defn filter-by-status [roots status-filter]
     (case status-filter
       "all" roots
       "unsynced" (filterv #(and (pos? (:total-cards %)) (< (:synced-cards %) (:total-cards %))) roots)
       (filterv #(= (completion-status %) (keyword status-filter)) roots))))

;; Flatten tree into a linear list respecting expand state.
;; `expanded?` is a predicate over topic-id (a set works).
;; Returns [{:depth N :topic <map> :has-children bool :is-root bool :expanded? bool}]
(defn flatten-tree [roots children-map expanded?]
  (loop [stack (mapv (fn [r] {:depth 0 :topic r :is-root true}) (reverse roots))
         result []]
    (if (empty? stack)
      result
      (let [{:keys [depth topic is-root]} (peek stack)
            rest-stack (pop stack)
            id (:topics/id topic)
            kind (:topics/kind topic)
            raw-children (get children-map id)
            ;; For PDFs/EPUBs/web, flatten through page nodes to show extracts directly
            ;; No `poem` (poem-reader-spec row 2.4.2), for the reason
            ;; `hierarchy-side-panel/build-rows` records: a poem has no children
            ;; to flatten.
            children (if (and is-root (#{"pdf" "epub" "web" "wikipedia"} kind))
                       (vec (mapcat (fn [c]
                                      (if (= "page" (:topics/kind c))
                                        (get children-map (:topics/id c))
                                        [c]))
                              raw-children))
                       raw-children)
            has-children (boolean (or (:has_children topic) (seq children)))
            is-expanded (boolean (expanded? id))
            new-stack (if (and is-expanded has-children)
                        (into rest-stack
                          (mapv (fn [c] {:depth (inc depth) :topic c :is-root false})
                            (reverse children)))
                        rest-stack)]
        (recur new-stack
          (conj result {:depth depth :topic topic
                        :has-children has-children :is-root is-root
                        :expanded? is-expanded}))))))

;; Search mode: the items are the matches at any depth plus their ancestors
;; (db/get-library-search-items), so every root in them matches or holds a
;; match. Expansion is {:mode :all :ids <collapsed>}, so each path to a match
;; is open. An arrow shows only over the rows that the search kept, so a
;; matching row whose children do not match is a leaf. :subtree? keeps the
;; real fact for the context menu.
#?(:clj
   (defn search-items [items]
     (mapv #(assoc % :has_children false :subtree? (boolean (:has_children %))) items)))

#?(:clj
   (defn mark-context-rows
     "Mark each row whose title does not contain q as :context?. Such a row is
      an ancestor that the search shows only to place a match."
     [rows q]
     (let [q (str/lower-case q)]
       (mapv (fn [row]
               (assoc row :context?
                 (not (str/includes? (str/lower-case (or (get-in row [:topic :topics/title]) "")) q))))
         rows))))

;; Server-side tree pipeline — query → stats → filter → sort → flatten.
;; The full collection never crosses the wire: the client receives
;; row-count and the virtual-scroll window rows only (B1).
;; `expansion` is client state {:mode :all|:set :ids #{id}} — in :all mode
;; ids are collapsed exceptions, in :set mode ids are the expanded nodes —
;; so Expand All never enumerates ids client-side (bounded payload at scale).
(defn build-tree-rows
  "Combine the Library structure and maintained root summaries.

   Pre : all-items and stats-map belong to the same user and request key.
   Post: returns filtered, exactly sorted, flattened rows.
   Invariant: progress filters and sorts use the maintained summary values."
  [all-items stats-map filter-text kind-filter status-filter sort-col sort-dir expansion]
  #?(:clj
     (let [q (search-query filter-text)
           all-items (if q (search-items all-items) all-items)
           ;; In search mode the items already hold only matching paths, so a
           ;; root that holds a match stays even when its own title does not.
           roots (-> (extract-roots all-items)
                   (attach-stats stats-map)
                   (cond-> (not q) (filter-root-topics filter-text))
                   (filter-by-kind kind-filter)
                   (filter-by-status status-filter)
                   (sort-root-topics sort-col sort-dir))
           children-map (group-by :topics/parent_id all-items)
           ids (set (:ids expansion))
           expanded? (if (= :all (:mode expansion)) (complement ids) ids)
           rows (flatten-tree roots children-map expanded?)]
       (if q (mark-context-rows rows q) rows))
     :cljs []))

(defn tree-row-dto
  "Project one flattened Library row to the fields that its DOM row uses."
  [row]
  (when row
    (let [topic (:topic row)]
      {:depth (:depth row)
       :has-children (:has-children row)
       :subtree? (boolean (or (:subtree? topic) (:has-children row)))
       :context? (boolean (:context? row))
       :is-root (:is-root row)
       :expanded? (:expanded? row)
       :id (:topics/id topic)
       :title (:topics/title topic)
       :kind (:topics/kind topic)
       :source-container (:sources/container_title topic)
       :status (:topics/status topic)
       :dismissed? (:topics/dismissed topic)
       :total-items (:total-items topic)
       :done-items (:done-items topic)
       :total-cards (:total-cards topic)
       :synced-cards (:synced-cards topic)
       :priority (:topics/priority topic)
       :formatted-date (:formatted_date topic)})))

(defn tree-window
  "The DTOs of the flattened rows at display orders [offset, offset + limit).
   Post: each DTO carries its display order as :pos, and :fresh? when its
         topic id is in `arrived`."
  [flat-rows offset limit arrived]
  (let [end (min (count flat-rows) (+ offset limit))]
    (mapv (fn [i]
            (let [dto (tree-row-dto (nth flat-rows i))]
              (assoc dto :pos i :fresh? (contains? arrived (:id dto)))))
      (range (min offset end) end))))

(defn tree-row-ids
  "The topic ids of the flattened rows, as a set."
  [flat-rows]
  (into #{} (map (comp :topics/id :topic)) flat-rows))

(defn tree-row-subject
  "The context-menu subject for one Library row (plans/custom-context-menu.md
   4.2). Every fact the row's commands test is stated, never left absent.

   Delete and NeoReader sync are root-only here, as the ⋯ menu offered them
   before (4.2.3.2): a nested topic is an extract or a page, which its
   document's viewer deletes."
  [{:keys [id title kind is-root subtree? dismissed? status priority]}]
  (let [root? (boolean is-root)]
    {:topic-id id
     :title (or title "")
     :topic-kind (or kind "basic")
     :root? root?
     :has-children? (boolean subtree?)
     :dismissed? (boolean dismissed?)
     :status (or status "active")
     :priority priority
     :deletable? root?
     :neoreader-syncable? (boolean (and root? (nrkinds/syncable-kind? kind)))}))

(defn selectable?
  "True when the row of `subject` (a `tree-row-subject`) gets a checkbox.
   A PDF page row does not: its place is fixed by its PDF, so it is not
   draggable either (plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D6)."
  [subject]
  (not= "page" (:topic-kind subject)))

(defn shown-selection-counts
  "How many of the selected topic ids the flattened rows show, and how many
   they do not (a filter or a collapsed parent hides them). Runs on the
   server over the whole list, so only two numbers cross on a filter
   keystroke, and the id set crosses only when the Row Selection changes.
   Post: {:shown n :hidden m}, n + m = (count selected-ids)."
  [flat-rows selected-ids]
  (let [shown (if (seq selected-ids)
                (let [ids (tree-row-ids flat-rows)]
                  (count (filter #(contains? ids %) selected-ids)))
                0)]
    {:shown shown :hidden (- (count selected-ids) shown)}))

(defn select-all-subjects
  "The subjects the header checkbox adds to the Row Selection: one
   `tree-row-subject` per flattened row the list shows, in shown order,
   skipping page rows (D6). Runs on the server inside the click token only,
   so no subject crosses on a filter keystroke (D9)."
  [flat-rows]
  (into [] (comp (map (comp tree-row-subject tree-row-dto))
                 (filter selectable?))
    flat-rows))

(defn shown-list-counts
  "`shown-selection-counts` plus :selectable, the number of shown rows that
   have a checkbox. The header is checked when :shown equals :selectable and
   mixed when it is between 0 and :selectable. Page rows are never selected,
   so they count in neither. Post: {:shown n :hidden m :selectable k}."
  [flat-rows selected-ids]
  (assoc (shown-selection-counts flat-rows selected-ids)
    :selectable (count (remove #(= "page" (get-in % [:topic :topics/kind])) flat-rows))))

(defn add-subjects!
  "Add every subject of `subjects` to the Row Selection in `!selection`.
   Returns nil."
  [!selection subjects]
  (swap! !selection into (map (juxt :topic-id identity)) subjects)
  nil)

(defn remove-subjects!
  "Remove the rows of `subjects` from the Row Selection in `!selection`,
   leaving every other selected row, shown or not (D9). Returns nil."
  [!selection subjects]
  (swap! !selection #(apply dissoc % (map :topic-id subjects)))
  nil)

(defn toggle-subject!
  "Add the row of `subject` to the Row Selection in `!selection` (a map from
   topic id to subject), or remove it if it is there. Returns nil."
  [!selection subject]
  (let [id (:topic-id subject)]
    (swap! !selection #(if (contains? % id) (dissoc % id) (assoc % id subject))))
  nil)

(defn range-subjects
  "The subjects a Shift+click ticks: one `tree-row-subject` per flattened row
   from display order `anchor-pos` to `clicked-pos`, either way round, in
   shown order, skipping page rows (D6, D15). An `anchor-pos` that is nil or
   outside the list gives the clicked row only, and a `clicked-pos` outside
   the list gives nothing. Runs on the server inside the click token, the way
   `tree-dnd/drag-range` finds a drag range, so no id list crosses until the
   click."
  [flat-rows anchor-pos clicked-pos]
  (let [n (count flat-rows)
        in-list? #(and (int? %) (< -1 % n))]
    (if-not (in-list? clicked-pos)
      []
      (let [a (if (in-list? anchor-pos) anchor-pos clicked-pos)]
        (select-all-subjects (subvec (vec flat-rows) (min a clicked-pos)
                               (inc (max a clicked-pos))))))))

(defn shift-click-subjects
  "`range-subjects` between the rows of topic ids `anchor-id` and
   `clicked-id`, found where the list shows them now: a filter, a sort or a
   collapse since the anchor's tick moves its display order. An anchor the
   list no longer shows makes the Shift+click a plain click (the clicked row
   only)."
  [flat-rows anchor-id clicked-id]
  (let [pos-of (fn [id] (first (keep-indexed
                                 (fn [i row] (when (= id (:topics/id (:topic row))) i))
                                 flat-rows)))]
    (range-subjects flat-rows (pos-of anchor-id) (pos-of clicked-id))))

(defn shift-click-request
  "What a checkbox click asks the server, or nil for a plain click: a
   Shift+click on row `clicked-id` while the anchor `anchor-id` is a ticked
   row other than it. `at` is the event's time stamp, so two equal requests
   still differ. Post: {:anchor :clicked :at} or nil."
  [selection anchor-id clicked-id shift? at]
  (when (and shift? (some? anchor-id) (not= anchor-id clicked-id)
             (contains? selection anchor-id))
    {:anchor anchor-id :clicked clicked-id :at at}))

(defn plain-click!
  "A plain click on the checkbox of `subject`'s row: toggle it in the Row
   Selection, and when that ticks it, make it the anchor of the next
   Shift+click (D15). Returns nil."
  [!selection !anchor subject]
  (let [id (:topic-id subject)
        tick? (not (contains? @!selection id))]
    (toggle-subject! !selection subject)
    (when tick? (reset! !anchor id))
    nil))

(defn apply-range!
  "Tick every subject of `subjects`, the server's range for a Shift+click on
   `subject`'s row, and make that row the next anchor. Ticked rows stay
   ticked. No subjects (the list no longer shows the clicked row) leaves the
   click a plain one. Returns nil."
  [!selection !anchor subject subjects]
  (if (seq subjects)
    (do (add-subjects! !selection subjects)
        (reset! !anchor (:topic-id subject)))
    (plain-click! !selection !anchor subject))
  nil)

(defn on-check-click!
  "The click handler of a Documents View row's checkbox. It stops the click
   from opening the row. A Shift+click with a ticked anchor returns its
   `shift-click-request` and cancels the browser's own toggle, since the
   range comes from the server and sets the box; any other click is a
   `plain-click!` and returns nil."
  [!selection !anchor subject e]
  #?(:cljs (do (.stopPropagation e)
               (if-let [req (shift-click-request @!selection @!anchor (:topic-id subject)
                              (.-shiftKey e) (.-timeStamp e))]
                 (do (.preventDefault e) req)
                 (plain-click! !selection !anchor subject)))
     :clj [!selection !anchor subject e]))

;; Badge helper — delegated to bibliography-form/topic-badge so wiki sources
;; render as "Wikipedia" via container-title even when topic.kind='web'.

(defn refresh-subject!
  "Replace the subject the Row Selection holds for a row with the row's
   current one, when the row is selected and its facts changed since the tick
   (a Mark done turns :status to \"done\"). The Batch Bar labels its buttons
   from these subjects, so a shown row keeps them true. Returns nil."
  [!selection subject]
  (let [id (:topic-id subject)]
    (swap! !selection #(if (and (contains? % id) (not= subject (get % id)))
                         (assoc % id subject)
                         %)))
  nil)

(defn selection-subjects
  "The subjects a selected row's menu targets: every subject of the Row
   Selection `selection` (topic id → subject), built once per view, or nil
   when it holds one row or none. The Cards view's rule
   (library-cards/selection-subjects)."
  [selection]
  (when (> (count selection) 1)
    (vec (vals selection))))

(defn row-subjects
  "The subjects of a row's menu target, for a right-click, the ⋯ button and
   the focus target (palette, Shift+F10). A row in the Row Selection, while
   it holds more than one row, gets `shared` (`selection-subjects`); any
   other row gets its own `subject`, and the Row Selection stays
   (plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D11, D14)."
  [subject selection shared]
  (if (and shared (contains? selection (:topic-id subject)))
    shared
    [subject]))

(defn escape-ends-selection?
  "True when a keydown inside the Documents View's table ends the Row
   Selection: Escape, while rows are selected, unless something took it
   first. The context menu stops its own Escape and a modal handles its own,
   but focus can sit in the table while a non-blocking modal or the menu is
   open, so both are checked too (D14, story 14). Every other key is left
   alone, so Ctrl+A and Cmd+A keep selecting text (story 34).
   Pre: `selected` is the number of selected rows."
  [{:keys [key default-prevented? menu-open? modal-open? selected]}]
  (and (= "Escape" key)
       (not default-prevented?)
       (not menu-open?)
       (not modal-open?)
       (pos? selected)))

(defn on-table-keydown!
  "The Documents View table's keydown handler: Escape empties the Row
   Selection in `!selection` when `escape-ends-selection?` says so, and then
   claims the key. Returns nil."
  [!selection e]
  #?(:cljs (when (escape-ends-selection?
                   {:key (.-key e)
                    :default-prevented? (.-defaultPrevented e)
                    :menu-open? (menu-surface/menu-open?)
                    :modal-open? (some? (.querySelector js/document "[aria-modal=\"true\"]"))
                    :selected (count @!selection)})
             (.preventDefault e)
             (reset! !selection {}))
     :clj [!selection e])
  nil)

(def batch-command-ids
  "The registry commands the Documents View's Batch Bar offers, in order.
   No Generate cards: one click would start paid AI work on every selected
   topic (plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D2)."
  [:dismiss :undismiss :mark-topic-done :set-topic-priority :delete-topic])

(defn batch-subjects
  "The selected subjects Batch Bar command `id` reaches now: those that
   qualify, read from the Row Selection when it runs."
  [!selection id]
  (:subjects (first (targets/batch-actions commands/registry [id] (vec (vals @!selection))))))

(defn dispatch-batch!
  "Run Batch Bar command `id` on the selected subjects that qualify, through
   the command bus, so the server path is the context menu's. Reads the Row
   Selection when it runs, never a value captured at render. The selection
   stays after the action. A command with a :menu-input (Set priority…)
   asks once, in the context menu's field anchored to `anchor-el`, the
   clicked button; Cancel or Escape there writes nothing. Returns the
   dispatch result, or nil when no subject qualifies."
  [!selection id anchor-el]
  (let [row (first (targets/batch-actions commands/registry [id] (vec (vals @!selection))))]
    (when (:show? row)
      (bus/dispatch! id {:kind :topic :subjects (:subjects row)
                         :surface {:origin :library :anchor-el anchor-el}}
        :button))))

(defn dispatch-batch-delete!
  "Ask once to Delete `subjects`, the Source Documents of the Row Selection,
   which hold `cards` cards in all (D12): the context menu's confirmation,
   anchored to `anchor-el`, with a prompt that states both counts. Confirm
   queues one :delete-topic for all of them. Returns the dispatch result, or
   nil for no subjects."
  [subjects cards anchor-el]
  (when (seq subjects)
    (bus/dispatch! :delete-topic
      {:kind :topic :subjects (vec subjects)
       :surface {:origin :library :anchor-el anchor-el
                 :prompt (targets/delete-prompt (count subjects) cards)}}
      :button)))

(defn apply-topic-ack
  "The Row Selection `selection` (topic id → subject) after the acked topic
   command `ack` ({:type :ids :input}, or nil). A Delete drops its rows, so
   the count stays true (story 27), and the Batch Bar closes when nothing
   remains. Dismiss, Undismiss, Mark done and Set priority write their new
   fact into each selected subject they named, so the Batch Bar's labels stay
   true for rows the scroll window does not mount (a mounted row also
   refreshes its own, `refresh-subject!`). Ids not in the selection, and any
   other command, leave it as it is."
  [selection {:keys [type ids input]}]
  (let [ids (filter #(contains? selection %) ids)
        set-fact (fn [k v] (reduce #(assoc-in %1 [%2 k] v) selection ids))]
    (case type
      :delete-topic (apply dissoc selection ids)
      :dismiss (set-fact :dismissed? true)
      :undismiss (set-fact :dismissed? false)
      :mark-topic-done (set-fact :status "done")
      :set-topic-priority (set-fact :priority input)
      selection)))

(defn publish-shown-rows!
  "Hold `flat-rows`, the rows the list shows now, in the server atom
   `!shown-rows` for the select-all and Shift+click tokens. Returns nil, so
   the Electric form that calls it sends nothing to the client."
  [!shown-rows flat-rows]
  (reset! !shown-rows flat-rows)
  nil)

(defn follow-topic-ack!
  "Apply the last acked topic command (`ack`, see `apply-topic-ack`) to the
   Row Selection in `!selection`. Idempotent, so a repeated ack changes
   nothing. Returns nil."
  [!selection ack]
  (when ack (swap! !selection apply-topic-ack ack))
  nil)

(e/defn DocumentSelectCell
  "A Documents View row's first cell: a checkbox with `tape/SelectCell`'s
   look and recycling rule, or an empty cell for a PDF page row (D6). Not
   `tape/SelectCell` itself: a Shift+click needs the event, and that widget's
   toggle takes none. A plain click toggles the row and a tick makes it the
   anchor; a Shift+click ticks every shown row from the anchor to this one
   (D15). The range is found on the server in `!shown-rows`, the shown flat
   rows, inside the click token, so only two ids cross, and only at the click.
   `req` is snapshotted: a later plain click turns it nil while the token
   runs. Its own e/defn: DocumentRow is near the bytecode limit."
  [subject selected? !selection !anchor !shown-rows]
  (e/client
    (if (selectable? subject)
      (do (dom/td
            (dom/props {:class "tape-cell-check"})
            (dom/input
              (dom/props {:type "checkbox" :aria-label (str "Select " (:title subject))})
              ;; Imperative: rows are recycled as the window moves, so the
              ;; box follows `selected?`, never its own last click.
              (tape/set-check-state! dom/node selected? false)
              (let [req (dom/On "click" (fn [e] (on-check-click! !selection !anchor subject e)) nil)
                    [t _] (e/Token req)]
                (when t
                  (let [{:keys [anchor clicked]} (e/snapshot req)
                        subjects (e/server (shift-click-subjects @!shown-rows anchor clicked))]
                    (case (apply-range! !selection !anchor subject subjects)
                      (t)))))))
          ;; Last, so its value is the body's (docs/electric-patterns.md,
          ;; "Every Expression in a `let` Body Must Be Used").
          (when selected? (refresh-subject! !selection subject)))
      (dom/td (dom/props {:class "tape-cell-check" :role "cell"})))))

(e/defn DocumentSelectHead
  "The header's first cell: the select-all checkbox, the shape of
   `tape/SelectAllHeader`. A click selects every row the list shows, after
   the filters and the expansion, not only the scroll window; a second click
   clears exactly those rows, and selected rows the list does not show stay
   (D9). It is mixed while some of them are selected.

   The Row Selection maps an id to a subject, so the click needs subjects,
   not ids. They are built on the server from `!shown-rows`, a server atom of
   the shown flat rows, and cross only inside the click token, so a filter
   keystroke sends no id or subject list (story 39). `e/snapshot` is
   load-bearing: the swap changes `selected-shown`, which feeds this frame's
   own test, and a live read would re-run the other branch and undo the click.
   Its own e/defn: DocumentTreeView is near the bytecode limit.
   Pre: `selectable` and `selected-shown` are the server counts of
        `shown-list-counts`."
  [selectable selected-shown !selection !shown-rows]
  (e/client
    (dom/th
      (dom/props {:role "columnheader" :class "library-th-check"})
      (dom/input
        (dom/props {:type "checkbox" :disabled (zero? selectable)
                    :aria-label "Select every row the list shows"})
        (let [all? (and (pos? selectable) (= selectable selected-shown))]
          (tape/set-check-state! dom/node all? (and (pos? selected-shown) (not all?)))
          (let [[t _] (e/Token (dom/On "click" identity nil))]
            (when t
              (let [select-all? (not (e/snapshot all?))
                    subjects (e/server (select-all-subjects @!shown-rows))]
                (case (if select-all?
                        (add-subjects! !selection subjects)
                        (remove-subjects! !selection subjects))
                  (t))))))))))

(e/defn DocumentBatchDelete
  "The Batch Bar's Delete… button. Its click token reads the reached Source
   Documents from the Row Selection, counts their cards on the server, and
   only then asks once with both counts (D12), so no card count is read on a
   keystroke. Its own e/defn: DocumentBatchBar is near the bytecode limit."
  [user-id !selection label]
  (e/client
    (dom/button
      (let [[t _error] (e/Token (dom/On "click" identity nil))]
        (dom/props {:type "button" :class "btn btn-sm btn-secondary"
                    :aria-busy (some? t)})
        (dom/text label)
        (when t
          (let [anchor dom/node
                subjects (batch-subjects !selection :delete-topic)
                ids (mapv :topic-id subjects)
                cards (e/server (e/Offload #(db/subtrees-card-count user-id ids)))]
            (case (dispatch-batch-delete! subjects cards anchor)
              (t))))))))

(e/defn DocumentBatchBar
  "The Batch Bar over the Documents View's header row: \"N selected\", the
   commands of `batch-command-ids` that reach at least one selected topic, and
   Cancel. `hidden` is the server's count of selected topics the list does not
   show now. Its own e/defn: DocumentTreeView is near the bytecode limit.
   Pre: `!selection` holds a map from topic id to row subject, `selection`
        is its watched value."
  [user-id !selection selection hidden]
  (e/client
    (tape/BatchBar (count selection) hidden (fn [] (reset! !selection {}))
      (e/fn []
        (dom/span
          (dom/props {:class "library-batch-actions"})
          (e/for [row (e/diff-by :id (targets/batch-actions commands/registry batch-command-ids
                                       (vec (vals selection))))]
            ;; tape/BatchAction's look, but the click hands its button to
            ;; dispatch-batch!, where Set priority…'s field anchors.
            (when (:show? row)
              (if (= :delete-topic (:id row))
                (DocumentBatchDelete user-id !selection (:label row))
                (dom/button
                  (dom/props {:type "button" :class "btn btn-sm btn-secondary"})
                  (dom/text (:label row))
                  (dom/On "click" (fn [e] (dispatch-batch! !selection (:id row) (.-currentTarget e)))
                    nil))))))))
    ;; Last, so its value is the body's: the deleted rows leave the selection,
    ;; and the other acked commands refresh the facts the labels count.
    (follow-topic-ack! !selection (e/watch (cs/get-atom :topic-acks)))))

;; ---------------------------------------------------------------------------
;; DocumentRow — extracted from DocumentTreeView so Electric's macroexpander
;; doesn't blow the stack on the giant inlined row. Atoms passed positionally
;; per docs/electric-patterns.md "Never Put Atoms in Maps Passed to e/defn".
;; ---------------------------------------------------------------------------

(e/defn DocumentRow [user-id navigate! row-dto i row-height
                     toggle-row! !drag-src drag-src forbidden-range !drop-cmd
                     selection shared !selection !anchor !shown-rows]
  (e/client
    ;; The caller projects one bounded DTO on the server. Reading it here makes
    ;; one row payload cross instead of one reactive transfer per field.
    (let [{:keys [depth has-children is-root expanded? id title kind
                  source-container status dismissed? total-items done-items
                  total-cards synced-cards formatted-date fresh? context?]} row-dto
          title (or title "(empty)")
          kind (or kind "basic")
          is-page (= kind "page")
          topic-status (or status "active")
          dismissed? (boolean dismissed?)
          [badge-text badge-color] (bibform/topic-badge kind source-container)
          open-topic! (fn [_] (navigate! :viewer (nav/nav-topic id :library)))
          subject (tree-row-subject row-dto)
          ;; The row's context-menu target: the same rows the ⋯ button opens.
          ;; A selected row, while more than one row is selected, targets the
          ;; whole Row Selection; any other row its own subject (D11, D14).
          target (assoc (menu-surface/topic-row-target subject :library)
                   :subjects (row-subjects subject selection shared))
          toggle-children! (fn [e]
                             (.stopPropagation e)
                             ;; No scroll anchoring needed — Scroll-window keys its reset
                             ;; on filters/sort, not record-count, so growing the list
                             ;; in place leaves scrollTop untouched.
                             (toggle-row! id))]
      (dom/tr
        ;; Border and height come from CSS (`.library-document-row` and the C1c
        ;; `--row-height`). Inline values beat the phone card rules, so each
        ;; card filled its whole slot and hid the next card's top edge.
        (dom/props {:class (str "library-document-row" (when (even? i) " row-alt"))
                    :role "row"
                    ;; freememo.row-motion follows the key when rows move, and
                    ;; slides in a row that an expand or an import just added.
                    :data-row-key (str id)
                    :data-enter (when fresh? "1")
                    :style {:opacity (if (or dismissed? (= topic-status "done")) "0.6" "1")
                            ;; 0-based absolute index → per-row translateY (C1c)
                            :--order i}})
        (dom/On "click" open-topic! nil)
        ;; Right-click, and the focus target for the palette and Shift+F10
        ;; (plans/custom-context-menu.md 4.2.1). The tr is display:contents,
        ;; but events from its cells still bubble through it.
        (menu-surface/RowMenu target)
        ;; Column 0: the Row Selection checkbox (empty on a PDF page row).
        (DocumentSelectCell subject (contains? selection id) !selection !anchor !shown-rows)
        ;; Column 1: Document (arrow + badge + title)
        ;; --row-indent carries the depth indent as a custom property.
        ;; `.library-document-main` applies it as padding-left, and the phone
        ;; media query replaces that padding to flatten the tree. A stylesheet
        ;; rule cannot override the inline property itself.
        ;; Base 31 reserves the fixed left gutter the absolutely positioned
        ;; .drag-grip button occupies: grip spans 1–25px (24px hit area,
        ;; 2.5.8), and the expand arrow's -6px margin pulls its hit box back
        ;; to indent-6 — 31-6=25 keeps the two targets from overlapping
        ;; (see tree_dnd / index.css .drag-grip).
        (dom/td
          (dom/props {:role "cell" :class "library-document-main"
                      :style {:--row-indent (str (+ 31 (* depth 20)) "px")
                              :border-left (when (= topic-status "done") "2px solid var(--color-success-lighter)")}})
          (a11y/KeyActivate {:label (str "Open " title)} open-topic!)
          ;; Native drag-and-drop re-parenting lives on this cell (the tr is
          ;; display:contents → no box → not draggable). Page stubs are flattened
          ;; away under a root PDF, but a NESTED PDF's pages do render here — gate
          ;; them non-draggable so they can't be moved off their document.
          ;; `i` is this row's display order, so the drag's [k, k+n) pair is
          ;; all the row needs: no id set crosses (tree-dnd/drag-range).
          (tree-dnd/DragDropRow! id (not is-page) !drag-src drag-src
            (tree-dnd/in-range? forbidden-range i) !drop-cmd)
          (if has-children
            (dom/span
              (dom/props {:style {:width "28px" :padding "4px 6px" :margin "-4px -6px"
                                  :font-size "12px" :cursor "pointer"
                                  :user-select "none" :text-align "center" :flex-shrink "0"}})
              (a11y/KeyActivate
                {:role "button" :label (str (if expanded? "Collapse " "Expand ") title)}
                toggle-children!)
              (dom/text (if expanded? "▼" "▶"))
              (dom/On "click" toggle-children! nil))
            (dom/span (dom/props {:style {:width "16px" :flex-shrink "0"}})))
          (dom/span
            (dom/props {:class "type-badge" :style {:background badge-color}})
            (dom/text badge-text))
            (dom/span
              (dom/props {:class "library-document-title"
                          :style {:overflow "hidden" :text-overflow "ellipsis" :white-space "nowrap"
                                  :font-size (if is-root "13px" "12px")
                                  :font-weight (if is-root "500" "400")
                                  ;; A search shows a non-matching ancestor
                                  ;; only to place a match, so it is muted.
                                  :color (if context?
                                           "var(--color-text-secondary)"
                                           "var(--color-text-primary)")}})
              (dom/text title))
          ;; Dismissed tag — the row also greys (opacity above); the label keeps
          ;; Dismissed distinguishable from Done, which greys the same way.
          (when dismissed?
            (dom/span
              (dom/props {:class "type-badge"
                          :style {:background "var(--color-bg-subtle)"
                                  :color "var(--color-text-secondary)"
                                  :flex-shrink "0"}})
              (dom/text "Dismissed"))))
        ;; Column 2: Done
        ;; Stat and action cell layout lives in `.library-document-stat` and
        ;; `.library-document-actions`. Inline values beat the phone card rules.
        (dom/td
          (dom/props {:role "cell" :class "library-document-stat library-document-done"
                      :data-label "Done"})
          (when is-root
            (dom/span
              (dom/props {:style {:color (cond
                                           (and (pos? total-items) (= done-items total-items)) "var(--color-success-dark)"
                                           (pos? done-items) "var(--color-text-primary)"
                                           :else "var(--color-text-secondary)")}})
              (dom/text (str done-items " / " total-items)))))
        ;; Column 3: Synced
        (dom/td
          (dom/props {:role "cell" :class "library-document-stat library-document-synced"
                      :data-label "Synced"})
          (when is-root
            (dom/span
              (dom/text (if (pos? total-cards)
                          (str synced-cards " / " total-cards)
                          "–")))))
        ;; Column 4: Added
        (dom/td
          (dom/props {:role "cell" :class "library-document-stat library-document-added"
                      :data-label "Added"})
          (when is-root
            (dom/span
              (dom/text (or formatted-date "")))))
        ;; Column 5: Actions — the ⋯ button opens the context menu at the
        ;; button, with the rows a right-click shows (4.2.3).
        (dom/td
          (dom/props {:class "library-document-actions"})
          (dom/button
            (dom/props {:class "btn btn-sm btn-secondary row-actions-trigger tooltip-right"
                        :style {:padding "2px 8px" :font-size "14px" :line-height "1"}
                        :aria-haspopup "menu"
                        :aria-label (str "Actions for " title)})
            (tooltip/Tooltip! "Actions")
            (dom/text "⋯")
            (dom/On "click"
              (fn [e]
                (.stopPropagation e)
                (menu-surface/open-menu-below! (.-currentTarget e) target))
              nil)))))))

(e/defn LibraryTableBody
  [request-key user-id navigate! row-height grid-cols
   toggle-row! !scroll-node !drag-src drag-src !drop-cmd
   selection !selection !anchor !list-counts !shown-rows]
  (e/client
    ;; Row ids of the last window, server-side, for row-motion/arrivals!.
    ;; Outside the region, so a refresh that remounts it keeps them.
    (let [!seen (e/server (atom {}))
          ;; Filter and sort, as requested. A change to them scrolls to the top.
          view-key (subvec (vec request-key) 2 7)
          ;; Every selected subject, built once per view for the rows a
          ;; selected row's menu targets (row-subjects, D11).
          shared (selection-subjects selection)]
      (loading/WithLatestServerRegion request-key
        ;; Electric let bindings run concurrently. The tree shape and maintained
        ;; progress summary therefore start as separate database reads.
        (e/fn []
          (e/server
            (let [[requested-revision _user-id filter-text kind-filter status-filter
                   sort-col sort-dir expansion]
                  request-key
                  _rev (+ (held-counter/HeldCounter _user-id :refresh)
                         (held-counter/HeldCounter _user-id :tree-mutations))
                  result-key [_rev _user-id filter-text kind-filter status-filter
                              sort-col sort-dir expansion]
                  ;; A search reads matches at any depth and ignores expansion,
                  ;; so a collapse in search mode does not run the query again.
                  query (search-query filter-text)
                  items-key (if query [:search query] [:browse expansion])
                  items-result (e/Offload #(assoc
                                            (if query
                                              (get-search-items-result* _rev _user-id query)
                                              (get-tree-items-result* _rev _user-id expansion))
                                            :source-key [_rev _user-id items-key]))
                  stats-result (e/Offload #(assoc
                                            (get-root-stats-result* _rev _user-id)
                                            :source-key [_rev _user-id]))]
              (cond
                (or (not= requested-revision _rev)
                    (not= [_rev _user-id items-key] (:source-key items-result))
                    (not= [_rev _user-id] (:source-key stats-result)))
                {:pending? true}

                (and (:ok? items-result) (:ok? stats-result))
                ;; The filters travel with the rows they built, for the
                ;; row-motion/arrivals! scope: the region keeps the old rows
                ;; while it refreshes, and the current filters must not be
                ;; paired with them.
                (loading/region-success result-key
                  {:rows (build-tree-rows (:value items-result) (:value stats-result)
                           filter-text kind-filter status-filter sort-col sort-dir expansion)
                   :view-key [filter-text kind-filter status-filter sort-col sort-dir]})

                :else
                (loading/region-failure result-key
                  (or (:error items-result) (:error stats-result) "Unknown error"))))))
        (e/fn [tree phase error]
          (let [flat-rows (e/server (:rows tree))
                row-count (e/server (count flat-rows))
                ;; The rows of the dragged topic and its shown descendants, as
                ;; one [k, k+n) pair of display orders (tree-dnd/drag-range),
                ;; found in the rows the server already holds. No subtree read
                ;; runs and no id set crosses: a drag of a SuperMemo root once
                ;; sent tens of thousands of ids. Each mode (browse, Expand all,
                ;; search) shows a depth-first flatten, so the run holds.
                ;; Every row reads it, so it is read through a CLIENT
                ;; `(peek (e/as-vec …))`. A bare Offload is EMPTY until its
                ;; first result and again while a new thunk runs, and the thunk
                ;; captures flat-rows, which change on each refresh. Bare, it
                ;; would unmount and remount every row (docs/electric-patterns.md,
                ;; "An Empty `e/Offload` Empties Everything Downstream").
                ;; Until a range arrives nothing greys out. A missing or stale
                ;; range only costs a drop the user cannot make:
                ;; topic-move/move-topic! rejects a cycle on the server.
                forbidden-range (or (peek (e/as-vec
                                            (e/server
                                              (e/Offload #(tree-dnd/drag-range flat-rows drag-src)))))
                                  tree-dnd/no-drag-range)]
            (case (e/snapshot (route-timing/mark-first-useful! :library :documents))
              (dom/div
                (dom/props {:role "rowgroup"
                            :class (str "library-document-scroll"
                                     (when (= phase :refreshing)
                                       " progressive-region-refreshing"))
                            :style {:flex "1 1 auto" :overflow-y "auto"
                                    :min-height (if (zero? row-count) "72px" "0")
                                    :max-height (str (* 10 row-height) "px")
                                    :position "relative" :scrollbar-gutter "stable"}})
                (reset! !scroll-node dom/node)
                ;; The header checkbox's states and the Batch Bar's "M not in
                ;; this list". The id set crosses when the Row Selection
                ;; changes; a filter keystroke changes only flat-rows, on the
                ;; server, and three numbers come back.
                (reset! !list-counts
                  (let [selected-ids (set (keys selection))]
                    (e/server (shown-list-counts flat-rows selected-ids))))
                ;; The rows a select-all reaches. Server side only: the header
                ;; reads them inside its click token (DocumentSelectHead). The
                ;; write is the server form's value, so it is never optimized
                ;; away, and that value is nil, so no row crosses.
                (e/server (publish-shown-rows! !shown-rows flat-rows))
                (let [[offset limit] (Scroll-window row-height row-count dom/node
                                       {:overquery-factor 1.5
                                        :reset-key view-key})]
                  (dom/props {:class "tape-scroll"
                              :style {:--count row-count
                                      :--row-height (str row-height "px")
                                      :--grid-cols grid-cols}})
                  (dom/table
                    (dom/props {:class "library-table library-table-body"
                                :role "presentation"
                                :style {:width "100%" :font-size "13px"}})
                    ;; Rows slide by key, whichever node paints them.
                    (e/on-unmount (row-motion/install! dom/node))
                    ;; The window is diffed by topic id on the server, so a
                    ;; row's content and its position cross together. Rows new
                    ;; since the last window slide in. The scroll offset is in
                    ;; the scope, so a row that scrolls into view is not new.
                    (let [arrived (e/server (row-motion/arrivals! !seen [(:view-key tree) offset]
                                              (tree-row-ids flat-rows)))
                          window (e/server
                                   (e/diff-by :id (tree-window flat-rows offset limit arrived)))]
                      (e/for [row-dto window]
                        (DocumentRow user-id navigate! row-dto (:pos row-dto) row-height
                          toggle-row! !drag-src drag-src forbidden-range !drop-cmd
                          selection shared !selection !anchor !shown-rows)))))
                (when (zero? row-count)
                  (dom/div
                    (dom/props {:class "library-document-empty" :role "status"})
                    (dom/text (let [[filter-text kind-filter status-filter] view-key]
                                (if (or (search-query filter-text)
                                      (not= "all" kind-filter)
                                      (not= "all" status-filter))
                                  "No documents or extracts match the filters."
                                  "No content yet. Import content from the Import tab.")))))
                (loading/RegionNotice phase error)))))
        (e/fn [_phase]
          (dom/div (dom/props {:class "library-document-loading" :role "rowgroup"})
            (loading/SkeletonRows (if (> row-height 40) 3 6) (str row-height "px"))))
        (e/fn [error]
          (dom/div
            (dom/props {:class "library-document-failed" :role "status"})
            (dom/text (str "The document list could not load. " error))))))))

;; Document tree view — used by LibraryPage
;; Flatten + virtual scroll for performance
;; :refresh covers content mutations. :tree-mutations covers tree-shape changes.
(e/defn DocumentTreeView [user-id navigate! filter-text sort-col sort-dir kind-filter status-filter tree-expanded !sort-cmd]
  (e/client
    (let [!expansion (atom {:mode :set :ids #{}})
          !revision (atom ::pending)
          revision (e/watch !revision)
          ;; Expand All / Collapse All from the parent toggle — switches the
          ;; mode; per-row arrows then toggle ids (exceptions in :all mode).
          expand-cmd (if tree-expanded
                       (reset! !expansion {:mode :all :ids #{}})
                       (reset! !expansion {:mode :set :ids #{}}))
          browse-expansion (do expand-cmd (e/watch !expansion))
          ;; Search mode opens every path to a match. Its ids are the rows the
          ;; user collapsed, and a new search text opens them all again. It
          ;; keeps the browse expansion apart, so a cleared search restores it.
          !search-state (atom {:q nil :ids #{}})
          query (search-query filter-text)
          ;; A plain call with query as its argument runs again on each query
          ;; change. search-collapsed-ids also checks the query, so the frame
          ;; before this write cannot pair old ids with a new query.
          search-cmd (swap! !search-state open-for-query query)
          search-collapsed (do search-cmd
                             (search-collapsed-ids (e/watch !search-state) query))
          expansion (tree-expansion query search-collapsed browse-expansion)
          ;; Toggling id flips expansion in every mode: it is an exception in
          ;; :all mode, an expansion in :set mode.
          toggle-row! (if query
                        (fn [id] (swap! !search-state toggle-search-collapsed query id))
                        (fn [id] (swap! !expansion update :ids toggle-id id)))
          request-key [revision user-id filter-text kind-filter status-filter
                       sort-col sort-dir expansion]
          phone? (e/watch viewport/!phone?)
          row-height (if phone? 88 36)
          grid-cols (if phone? "1fr" "28px 1fr 70px 80px 80px 110px")
          !scroll-node (atom nil)
          ;; Drag-and-drop nesting state. LibraryTableBody finds the dragged
          ;; row's range in its rows; rows in it are invalid targets.
          !drag-src (atom nil)
          drag-src (e/watch !drag-src)
          !drop-cmd (atom nil)
          drop-cmd (e/watch !drop-cmd)
          ;; The Row Selection: topic id → the row's context-menu subject,
          ;; captured at the tick. Client only, never in the URL or the
          ;; database. It lives as long as this view, and the Library page
          ;; stays mounted behind other tabs, so a reload ends it.
          !selection (atom {})
          selection (e/watch !selection)
          ;; {:shown :hidden :selectable} over the rows the list shows
          ;; (shown-list-counts), published by LibraryTableBody, whose rows
          ;; the header does not hold.
          !list-counts (atom {:shown 0 :hidden 0 :selectable 0})
          list-counts (e/watch !list-counts)
          ;; The shown flat rows, server side, for the select-all's click.
          !shown-rows (e/server (atom []))
          ;; The topic id of the row a plain click last ticked: one end of
          ;; the next Shift+click's range (D15, DocumentSelectCell).
          !anchor (atom nil)]
            ;; These server values update client atoms as sibling statements.
            ;; Pending reads cannot suppress the table shell or its controls.
            (let [server-revision
                  (e/server (+ (held-counter/HeldCounter user-id :refresh)
                             (held-counter/HeldCounter user-id :tree-mutations)))]
              (when (not= server-revision revision)
                (case server-revision (reset! !revision server-revision))))

            ;; Commit a drop / promote-to-root via the standard mutation idiom.
            (let [[t _] (e/Token drop-cmd)]
              (when t
                (let [{:keys [src dst]} drop-cmd
                      ok (e/server (e/Offload #(topic-move/move-topic! user-id src dst)))]
                  (case ok
                    (case (e/client (reset! !drop-cmd nil)) (t))))))
            ;; ONE ARIA table spans header + virtual-scrolled body (see the
            ;; identical mapping on the Learn table for the rationale).
            (dom/div
              ;; `flex: 0 1 auto`, NOT `flex: 1`. .table-frame draws the border
              ;; around header + body, so a growing frame paints a box running to
              ;; the bottom of the page while the body inside it stops at its
              ;; 10-row max-height. Content-sized here, the border ends where the
              ;; rows end — the shape Cards gets for free, having no wrapper (its
              ;; border lives on .table-frame-head / .table-frame-body).
              ;; flex-shrink stays 1 so a viewport shorter than the table still
              ;; compresses the frame, and min-height 0 lets the body inside it
              ;; shrink with it.
              (dom/props {:class "table-frame"
                          :role "table" :aria-label "Library documents"
                          :style {:display "flex" :flex-direction "column" :min-height "0" :flex "0 1 auto"}})
              ;; Escape inside the table ends the Row Selection (D14).
              (dom/On "keydown" (fn [e] (on-table-keydown! !selection e)) nil)

              ;; Fixed header — sort headers are keyboard-operable (KeyActivate)
              ;; and expose aria-sort for the active column.
              ;; The head frame is what the Batch Bar lies over, so opening it
              ;; moves no row (tape-table/BatchBar).
              (dom/div
                (dom/props {:class "tape-table-head-frame library-head-frame"})
                (dom/table
                  (dom/props {:class "library-table library-table-header"
                              :role "presentation"
                              :style {:width "100%" :display "grid" :grid-template-columns grid-cols :flex-shrink "0"}})
                  (dom/thead
                    (dom/props {:role "rowgroup" :style {:display "contents"}})
                    (dom/tr
                      (dom/props {:role "row" :style {:display "contents"}})
                      (let [th-style {:padding "8px 10px" :border-bottom "2px solid var(--color-border)"
                                      :font-weight "600" :font-size "13px" :color "var(--color-text-primary)"
                                      :cursor "pointer" :user-select "none"}
                            arrow (fn [col] (when (= sort-col col) (if (= sort-dir :asc) " \u25B2" " \u25BC")))
                            aria-sort (fn [col] (if (= sort-col col)
                                                  (if (= sort-dir :asc) "ascending" "descending")
                                                  "none"))
                            sort-on! (fn [col dir] (fn [_] (reset! !sort-cmd [col dir])))
                            sort-document! (sort-on! :document :asc)
                            sort-done! (sort-on! :done :asc)
                            sort-synced! (sort-on! :synced :asc)
                            sort-added! (sort-on! :added :desc)]
                        (DocumentSelectHead (:selectable list-counts) (:shown list-counts)
                          !selection !shown-rows)
                        (dom/th
                          (dom/props {:role "columnheader" :aria-sort (aria-sort :document)
                                      :style (merge th-style {:text-align "left"})})
                          (a11y/KeyActivate {} sort-document!)
                          (dom/text (str "Document" (arrow :document)))
                          (dom/On "click" sort-document! nil))
                        (dom/th
                          (dom/props {:role "columnheader" :aria-sort (aria-sort :done)
                                      :style (merge th-style {:text-align "center" :padding "8px 6px"})})
                          (a11y/KeyActivate {} sort-done!)
                          (dom/text (str "Done" (arrow :done)))
                          (dom/On "click" sort-done! nil))
                        (dom/th
                          (dom/props {:role "columnheader" :aria-sort (aria-sort :synced)
                                      :style (merge th-style {:text-align "center" :padding "8px 6px"})})
                          (a11y/KeyActivate {} sort-synced!)
                          (dom/text (str "Synced" (arrow :synced)))
                          (dom/On "click" sort-synced! nil))
                        (dom/th
                          (dom/props {:role "columnheader" :aria-sort (aria-sort :added)
                                      :style (merge th-style {:text-align "right" :padding "8px 6px"})})
                          (a11y/KeyActivate {} sort-added!)
                          (dom/text (str "Added" (arrow :added)))
                          (dom/On "click" sort-added! nil))
                        (dom/th
                          (dom/props {:role "columnheader"
                                      :style (merge th-style {:text-align "right" :padding "8px 6px" :cursor "default"})})
                          (dom/text "Actions"))))))
                (DocumentBatchBar user-id !selection selection (:hidden list-counts)))

              (LibraryTableBody request-key user-id navigate! row-height grid-cols
                toggle-row! !scroll-node !drag-src drag-src !drop-cmd
                selection !selection !anchor !list-counts !shown-rows)))))


;; Legacy ContentsPage — no longer routed, kept for reference
(e/defn ContentsPage [user-id !nav-target navigate!]
  (e/client
    (dom/div
      (dom/props {:style {:padding "16px" :max-width "900px" :height "100%"
                          :display "flex" :flex-direction "column"}})
      (dom/h2
        (dom/props {:style {:margin "0 0 16px 0" :font-size "20px"}})
        (dom/text "Contents"))

      (let [all-items (e/server (get-tree-items* 0 user-id))
            children-map (group-by :topics/parent_id all-items)
            roots (get children-map nil)]
        (if (seq roots)
          (dom/div
            (dom/props {:style {:flex "1" :overflow-y "auto" :min-height "0"}})
            (dom/text "Use Library tab for tree view."))
          (dom/p
            (dom/props {:style {:color "var(--color-text-secondary)" :font-size "14px"}})
            (dom/text "No content yet. Import a document, then extract content for study.")))))))
