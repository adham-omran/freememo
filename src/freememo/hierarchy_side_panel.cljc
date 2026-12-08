(ns freememo.hierarchy-side-panel
  "Left side panel for the viewer. Hierarchy is the default tab. Pins is the
   second tab.

   Reactivity: subscribes to the per-user :tree-mutations atom (tree shape) and
   :meta-refresh (done-status, which drives the strike-through) — NOT :refresh.
   :tree-mutations is bumped only when the topic tree shape changes (extract
   create/delete, rename, document import). Decoupling from :refresh keeps the
   rich-text editor's `topic` re-fetch out of the side-panel update path so
   extracting does not destroy and recreate the Quill instance.

   Open/collapsed state is persisted per-topic via freememo.settings."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.context-menu-surface :as menu-surface]
   [freememo.scroll :refer [Scroll-window]]
   [freememo.row-motion :as row-motion]
   [contrib.data :refer [clamp-left]]
   [freememo.a11y :as a11y]
   [freememo.tooltip :as tooltip]
   [freememo.navigation :as nav]
   [freememo.pin-side-panel :refer [PinsBody]]
   [freememo.command-bus :as bus]
   [freememo.doc-context :as dctx]
   [freememo.util :as util]
   [freememo.tree-dnd :as tree-dnd]
   [freememo.viewport :as viewport]
   [freememo.card-rows :as card-rows]
   [freememo.card-row-label :as card-label]
   [freememo.card-components :as cc]
   [freememo.card-target :as card-target]
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.settings :as settings])
   #?(:clj [freememo.topic-move :as topic-move])
   #?(:clj [freememo.user-state :as us])))

;; The `topics` columns the panel reads, and nothing else. With `t.*`, the
;; old whole-root read loaded every topic's `content` and `content_text`. On a
;; 59,000-topic SuperMemo root, that read pushed the container past its 3 GiB
;; limit, and the kernel killed the JVM on a topic open or an expand click
;; (502s on 2026-10-31).
(def panel-topic-columns
  [:id :parent_id :kind :title :page_number :status :dismissed :priority])

(declare build-rows)

(defn build-hierarchy-rows*
  "Server pipeline: the shown-set read, then group-by and a depth-first
   flatten, all sited here so the topic list never crosses the wire; the
   client reads row-count and the virtual-scroll window rows only.
   The read returns only the topics the panel shows
   (db/get-hierarchy-shown-topics), so its cost follows the rows, not the
   size of the Source Document.
   `expanded-set` is the client's manually-expanded node ids (bounded).
   `_tree-rev` is the watched value of (us/get-atom user-id :tree-mutations);
   bumping it re-runs this query. `cards?` is Cards in Hierarchy: the read
   then also gives each open topic its cards, and the rows list them
   (plans/supermemo-like-view-of-cards.md D10). `selected-card-id` is the
   card a Card Page shows, or nil (build-rows). Returns a row vec or nil when
   the topic has no resolvable root."
  ([tree-rev user-id page-topic-id expanded-set]
   (build-hierarchy-rows* tree-rev user-id page-topic-id expanded-set false nil))
  ([tree-rev user-id page-topic-id expanded-set cards?]
   (build-hierarchy-rows* tree-rev user-id page-topic-id expanded-set cards? nil))
  ([_tree-rev user-id page-topic-id expanded-set cards? selected-card-id]
   #?(:clj
      (when (and user-id page-topic-id)
        (let [items (db/get-hierarchy-shown-topics user-id page-topic-id expanded-set
                      panel-topic-columns (boolean cards?))]
          (when-let [scope-root (first (filter #(nil? (:topics/parent_id %)) items))]
            (build-rows scope-root page-topic-id
              (group-by :topics/parent_id items) (set expanded-set) items
              selected-card-id))))
      :cljs nil)))

(defn panel-row-key
  "A row's identity in the window diff, the row-motion arrivals and
   `panel-row-ids`. A topic row is keyed by its topic id, as before Cards in
   Hierarchy. A card row is keyed by its card-rows/row-key vector, so a card
   and a topic with the same id never collide."
  [row]
  (or (:card-key row) (:topics/id (:topic row))))

(defn dom-row-key
  "The `data-row-key` that freememo.row-motion follows: the topic id, or
   <scope>-<id> for a card row (card-5, occlusion-group-7)."
  [row]
  (if-let [[scope id] (:card-key row)]
    (str (name scope) "-" id)
    (str (:topics/id (:topic row)))))

;; The scroll window, diffed by row key on the server, so a row's content and
;; its place cross together (freememo.row-motion).
(defn panel-window
  "The rows at display orders [offset, offset + limit).
   Post: each row carries its display order as :pos, and :fresh? when its
         row key is in `arrived`."
  [rows offset limit arrived]
  (let [end (min (count rows) (+ offset limit))]
    (mapv (fn [i]
            (let [row (nth rows i)]
              (assoc row :pos i :fresh? (contains? arrived (panel-row-key row)))))
      (range (min offset end) end))))

(defn panel-row-ids
  "The row keys of the rows, as a set."
  [rows]
  (into #{} (map panel-row-key) rows))

(defn current-index
  "The display order of the open topic's row, or nil when no row is current
   (a PDF page row is flattened away)."
  [rows]
  (first (keep-indexed (fn [i row] (when (:current? row) i)) rows)))

#?(:cljs
   (defn reveal-current!
     "Scroll `node` so that the open topic's row shows, once for each opened
      topic. `shape` holds :page and :idx from one rows result. A click on a row
      opens that topic. The row is then in view, so the scroll stays where it
      is. Only a row out of view moves, to the middle of the panel.
      `!revealed` holds the last page done, so an expand or collapse, which
      keeps the page, does not move the scroll."
     [node !revealed {:keys [page idx]} row-height]
     (when (and node page idx (not= page @!revealed))
       (reset! !revealed page)
       ;; After the frame that sets --count, so the scroll range is current.
       (js/requestAnimationFrame
         (fn []
           (let [top (* idx row-height)
                 st  (.-scrollTop node)
                 h   (.-clientHeight node)]
             (when (or (< top st) (> (+ top row-height) (+ st h)))
               (set! (.-scrollTop node)
                 (max 0 (- top (quot (- h row-height) 2)))))))))))

(defn side-panel-badge
  "Returns [text class] or nil to skip rendering. The class is a modifier of
   `.type-badge` that sets the badge colour in index.css, so a row mounts one
   class prop instead of an inline background (.claude/rules/virtual-scroll.md).
   Page rows skip the badge because the row already shows 'p.<n>' which is
   more informative."
  [kind]
  (case kind
    "pdf"        ["PDF"     "type-badge-tone-pdf"]
    "epub"       ["EPUB"    "type-badge-tone-epub"]
    ("web" "wikipedia") ["Web" "type-badge-tone-web"]
    "markdown"   ["MD"      "type-badge-tone-web"]
    "audio"      ["Audio"   "type-badge-tone-web"]
    "video"      ["Video"   "type-badge-tone-video"]
    "video-playlist" ["Playlist" "type-badge-tone-video"]
    "youtube"    ["YouTube" "type-badge-tone-video"]
    "supermemo"  ["SuperMemo" "type-badge-tone-supermemo"]
    "poem"       ["Poem"    "type-badge-tone-epub"]
    "repo"       ["Repo"    "type-badge-tone-occlusion"]
    "commit"     ["Commit"  "type-badge-tone-occlusion"]
    "dir"        ["Folder"  "type-badge-tone-occlusion"]
    "code"       ["Code"    "type-badge-tone-web"]
    "gdoc"       ["Google Doc" "type-badge-tone-occlusion"]
    "gdoc-snapshot" ["Snapshot" "type-badge-tone-web"]
    "basic"      ["E"       "type-badge-tone-epub"]
    nil))

(def ^:private pdf-like-kinds #{"pdf" "epub" "web" "wikipedia"})

(defn flattens-pages?
  "True when a scope root of kind `root-kind` flattens its `page` children
   away (build-rows): the panel shows a PDF's, an EPUB's or a web document's
   extracts directly under it."
  [root-kind]
  (contains? pdf-like-kinds root-kind))

(defn hidden-page?
  "True when a topic of kind `kind` is a page the panel flattens away under
   a root of kind `root-kind` (build-rows, row-topic-id)."
  [root-kind kind]
  (and (flattens-pages? root-kind) (= "page" kind)))

(defn row-topic-id
  "The topic whose row a card's row sits under in the panel
   (plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md D2): the
   card's own topic, or the Source Document `root-id` when the card's topic
   is a page child of the root that the panel flattens away (hidden-page?,
   the rule build-rows flattens with). The Viewer mounts this topic under a
   card address."
  [{:keys [topic-id topic-kind topic-parent-id root-id root-kind]}]
  (if (and (some? root-id) (= topic-parent-id root-id)
           (hidden-page? root-kind topic-kind))
    root-id
    topic-id))

(defn card-row-view
  "What a card row renders, as plain data: no :members, no label source, so
   only this crosses the wire for each windowed card row.
   Pre : `display-row` is a card-rows/collapse-groups row over the read's
         card rows.
   Post: :unsynced? is card-components/unsynced? over the members, true when
         any member is unsynced (card-rows/any-member?)."
  [display-row]
  {:id (:flashcards/id display-row)
   :topic-id (:flashcards/topic_id display-row)
   :kind (:flashcards/kind display-row)
   :label (card-label/label display-row)
   :unsynced? (card-rows/any-member? cc/unsynced? display-row)
   :member-ids (:member-ids display-row)
   ;; The row's context-menu target names an Occlusion group's history by it
   ;; (card-target/card-subject).
   :group-id (:flashcards/occlusion_group_id display-row)})

(defn- card-display-rows
  "The card rows under `node`, one per card or group, oldest first.
   `pages` are the node's flattened page children, whose cards sit under it
   (D7). Each read lists its cards oldest first. Merging two lists sorts again
   by created time, with the id as a tie-break only."
  [node pages]
  (let [cards (into (vec (:cards node)) (mapcat :cards) pages)
        cards (if (seq pages)
                (sort-by (juxt #(or (:created %) 0) :flashcards/id) cards)
                cards)]
    (card-rows/collapse-groups cards)))

(defn- select-card
  "`rows` with the card row that stands for `card-id` as the one current row,
   or `rows` unchanged when no card row does. See build-rows."
  [rows card-id]
  (if (and card-id
           (some #(some #{card-id} (:member-ids (:card %))) rows))
    (mapv (fn [r]
            (if (:card r)
              (assoc r :current? (boolean (some #{card-id} (:member-ids (:card r)))))
              (assoc r :current? false)))
      rows)
    rows))

(defn shown-current?
  "Whether panel row `row` shows as current, from the card the client
   selected, `selected-card-id` (nil on a topic), with Cards in Hierarchy
   `cards?`. A card row is current when it stands for the card (its own
   row, or its group's); a topic row when it is the open topic's
   (:open-topic?) and no card row is selected.

   The rows' own :current? comes from the server's rows read, which runs
   again for each selection, so it arrives after the card's read and the
   Card Page would show first. This reads only the selection, so the row
   is current at once
   (plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md D5)."
  [row selected-card-id cards?]
  (if-let [card (:card row)]
    (boolean (and (some? selected-card-id)
                  (some #{selected-card-id} (:member-ids card))))
    (boolean (and (:open-topic? row)
                  (not (and cards? (some? selected-card-id)))))))

(declare build-topic-rows)

(defn build-rows
  "Pure: depth-first flatten of the subtree rooted at scope-root.
   Returns a vec of {:depth :topic :has-children :current? :expanded-display?}
   topic rows. :expanded-display? mirrors the arrow-glyph rule the panel renders
   (current row or manually expanded), which intentionally differs from the
   walk's descend rule (root / path-to-current / manually expanded).

   A node's children are rendered when the node is on the path from
   scope-root to current-id, or when the user explicitly expanded it.
   scope-root is always treated as expanded.

   Page nodes are flattened away at the root: for a pdf/epub/web/wikipedia
   scope-root, each `page` child is replaced by that page's own children (the
   extracts), so pages are not rendered and extracts appear directly under the
   root. Mirrors DocumentTreeView (knowledge_tree.cljc).

   Cards in Hierarchy (plans/supermemo-like-view-of-cards.md D7, D19, D20,
   D22): a topic that the read gave :cards lists them after its child topics,
   oldest first, as {:depth :card-key :card} rows (card-row-view), one per
   card or group. A flattened page's cards sit under the root with its
   extracts. A topic with child topics or cards is expandable; a topic that is
   not open takes that from :has_children and :has_cards. With no :cards and no
   :has_cards (the mode off), the rows are exactly the topic rows. A topic row
   never carries :cards.

   `selected-card-id` is the card a Card Page shows (D12), or nil. When a
   card row stands for it (its own row, or its group's), that row is the one
   :current? row, so the reveal scrolls to it and the card's topic row opens
   the topic on a click. Otherwise the rows are as without it, and the open
   topic's row is current (the mode off)."
  ([scope-root current-id children-map expanded-set items]
   (build-rows scope-root current-id children-map expanded-set items nil))
  ([scope-root current-id children-map expanded-set items selected-card-id]
   (select-card
     (build-topic-rows scope-root current-id children-map expanded-set items)
     selected-card-id)))

(defn- build-topic-rows
  [scope-root current-id children-map expanded-set items]
  (let [id->parent (into {} (map (juxt :topics/id :topics/parent_id)) items)
        path-set   (loop [id current-id acc (transient #{})]
                     (if (or (nil? id) (contains? acc id))
                       (persistent! acc)
                       (recur (get id->parent id) (conj! acc id))))]
    (letfn [(flattened-pages [node depth]
              ;; No `poem` (poem-reader-spec row 2.4.2): this flattens a
              ;; root's `page` children away, and a poem has no children.
              (when (zero? depth)
                (filter #(hidden-page? (:topics/kind node) (:topics/kind %))
                  (get children-map (:topics/id node)))))
            (child-nodes [node depth]
              (let [raw (vec (get children-map (:topics/id node)))]
                (if (and (zero? depth) (flattens-pages? (:topics/kind node)))
                  (vec (mapcat (fn [c]
                                 (if (hidden-page? (:topics/kind node) (:topics/kind c))
                                   (get children-map (:topics/id c))
                                   [c]))
                         raw))
                  raw)))
            (walk [node depth]
              (let [id   (:topics/id node)
                    kids (child-nodes node depth)
                    expanded? (or (zero? depth)
                                (contains? path-set id)
                                (contains? expanded-set id))
                    cards (when expanded? (card-display-rows node (flattened-pages node depth)))
                    ;; The shown-set read gives each topic :has_children and
                    ;; reads the children of open topics only. A topic that is
                    ;; not open takes its arrow from :has_children (and
                    ;; :has_cards). An open topic counts its children and
                    ;; cards, so the root's flattened page children work. A
                    ;; row with no :has_children key (the whole-root read)
                    ;; counts its children, as before.
                    has? (if (and (not expanded?) (contains? node :has_children))
                           (boolean (or (:has_children node) (:has_cards node)))
                           (boolean (or (seq kids) (seq cards))))
                    row  {:depth depth
                          :topic (dissoc node :cards)
                          :has-children has?
                          :current? (= id current-id)
                          ;; Apart from :current?, which select-card
                          ;; overrides: shown-current? reads it on the client.
                          :open-topic? (= id current-id)
                          :expanded-display? (or (= id current-id)
                                               (contains? expanded-set id))}]
                (if (and expanded? has?)
                  (concat [row]
                    (mapcat #(walk % (inc depth)) kids)
                    (map (fn [c] {:depth (inc depth)
                                  :card-key (:row-key c)
                                  :card (card-row-view c)})
                      cards))
                  [row])))]
      (vec (walk scope-root 0)))))

(def ^:private panel-motion-ms
  "The side panels' open and close animation, in ms. Matches the width
   transition on `[data-motion]` panels in index.css."
  160)

(defn install-panel-motion!
  "Animate a side panel's open and close (plans/nav-stage-rail.md 4.1–4.3).

   Pre : `panel` is the SidePanelShell root. `!open?` is the caller's atom,
         and `!body-open?` starts equal to it.
   Post: `!body-open?` follows `!open?` at once on open. On close it stays
         true until the width transition has run, so the body shrinks with
         the panel instead of leaving an empty box to animate (N4). It follows
         at once when no transition runs: under reduced motion, or before the
         motion is armed. Motion arms two frames after install, so a saved
         state applies on load with no animation.
         Returns a fn that uninstalls the watch and the timer.

   Only `!body-open?` gates the body, so a close never unmounts and remounts
   it: the atom changes once, when the hold ends."
  [panel !open? !body-open?]
  #?(:clj (fn [])
     :cljs
     (let [k (random-uuid)
           timer (atom nil)
           animates? (fn []
                       (and (.hasAttribute panel "data-motion")
                            (not= "0s" (.-transitionDuration (js/getComputedStyle panel)))))
           settle! (fn []
                     (some-> @timer js/clearTimeout)
                     (reset! timer nil)
                     (reset! !body-open? @!open?))]
       (add-watch !open? k
         (fn [_ _ was now]
           (if (and was (not now) (animates?))
             (do (some-> @timer js/clearTimeout)
                 (reset! timer (js/setTimeout settle! (+ panel-motion-ms 40))))
             (settle!))))
       (js/requestAnimationFrame
         (fn [] (js/requestAnimationFrame #(.setAttribute panel "data-motion" ""))))
       (fn []
         (remove-watch !open? k)
         (some-> @timer js/clearTimeout)))))

(defn mark-resizing!
  "Hold the panel's width transition off for one drag (4.2), so the width
   follows the pointer with no lag.
   Pre : `handle` is the resize handle, a direct child of the panel.
   Post: the panel carries `data-resizing` until the handle's pointerup or
         pointercancel."
  [handle]
  #?(:clj nil
     :cljs
     (when-let [panel (.-parentElement handle)]
       (.setAttribute panel "data-resizing" "")
       (let [done (fn done [_]
                    (.removeAttribute panel "data-resizing")
                    (.removeEventListener handle "pointerup" done)
                    (.removeEventListener handle "pointercancel" done))]
         (.addEventListener handle "pointerup" done)
         (.addEventListener handle "pointercancel" done)))))

(e/defn SidePanelShell
  "Shared side-panel chrome, factored out of this ns and freememo.right-side-panel
   (RightSidePanel), which independently grew the same header-toggle +
   resize-handle shell. Lives here rather than its own namespace because this
   dedup pass is scoped to the two files that duplicated it.

   Renders: an outer div (`class`, plus `class`--collapsed when closed) whose
   width tracks `width-px` while open; a `side-panel__header` row with a ☰
   toggle that flips `!open?` and stages the new value into `!save` for the
   caller's own persistence effect; a `side-panel__resize` handle (only when
   open) wired to util/start-drag-px!/key-resize-px!, staging the committed
   width into `!width-save`.

   `side` is the panel-relative edge the resize handle sits on — :right for
   the hierarchy panel (handle on its inner/right edge; content follows,
   :after) or :left for the right side-panel (handle on its inner/left edge;
   content precedes, :before). Drives the `side-panel__resize--<side>` class,
   drag `invert?` (true for :left — dragging right shrinks the panel), and
   the content-side passed to util/panel-resize-max.

   The caller owns querying its own persisted open?/width values, the
   settings namespace, and running the save-token effects (offload + :success
   case) — this component only renders chrome and mutates the atoms it's
   handed, so each panel's own (already-fixed) persistence behavior is
   untouched by this refactor.

   `Header-extra` is `(e/fn [] ...)`, rendered after the toggle when open (a
   title, a tab row, etc). `Body` is `(e/fn [] ...)`, rendered below the
   resize handle when open."
  [{:keys [side class toggle-aria-label resize-aria-label
           open? !open? !save
           width-px !width-px !width-save]}
   Header-extra Body]
  (e/client
    (let [[content-side invert?] (case side :left [:before true] :right [:after false])
          ;; Gates the header extra and the body. It lags `open?` on close only,
          ;; for the length of the width transition (install-panel-motion!).
          !body-open? (atom @!open?)
          body-open? (e/watch !body-open?)]
      (dom/div
        ;; The width is a custom property, not an inline width, so the phone
        ;; overlay rule in index.css can replace it. Position lives there too.
        (dom/props {:class (str class (when-not open? (str " " class "--collapsed")))
                    :style {:--side-panel-width (when open? (str width-px "px"))}})
        (let [uninstall-motion (install-panel-motion! dom/node !open? !body-open?)]
          (e/on-unmount uninstall-motion))

        ;; Header row — toggle (always visible) + Header-extra (only when
        ;; open). The row renders even when collapsed so the fixed gutter
        ;; still surfaces the hamburger.
        (dom/div
          (dom/props {:class "side-panel__header"})
          (dom/button
            (dom/props {:class "side-panel__toggle"
                        :aria-label toggle-aria-label
                        :aria-expanded (str (boolean open?))})
            (dom/text "☰")
            (dom/On "click"
              (fn [_]
                (let [next-open? (not @!open?)]
                  (reset! !open? next-open?)
                  (reset! !save next-open?)))
              nil))
          (when body-open? (Header-extra)))

        ;; Resize handle on the inner edge; only when open.
        (when open?
          (dom/div
            (dom/props {:class (str "side-panel__resize side-panel__resize--" (name side))
                        :role "separator" :aria-orientation "vertical"
                        :aria-label resize-aria-label :tabindex "0"
                        :aria-valuenow (str (int (or width-px 0)))})
            (tooltip/Tooltip! "Drag to resize")
            (dom/On "pointerdown"
              (fn [e]
                (mark-resizing! (.-currentTarget e))
                (util/start-drag-px! e !width-px
                  {:min 180
                   :max (max 180 (util/panel-resize-max (.-currentTarget e) content-side 320))
                   :invert? invert?
                   :on-commit #(reset! !width-save %)}))
              nil)
            (dom/On "keydown"
              (fn [e]
                (util/key-resize-px! e !width-px
                  {:min 180
                   :max (max 180 (util/panel-resize-max (.-currentTarget e) content-side 320))
                   :invert? invert?
                   :on-commit #(reset! !width-save %)}))
              nil)))

        (when body-open? (Body))))))

;; ---------------------------------------------------------------------------
;; HierarchySidePanel is split into three e/defns (row, tree, panel). One
;; ~190-line deeply-nested e/defn overflowed the Electric compiler's
;; macroexpansion recursion on the default JVM stack; splitting caps each
;; form's nesting depth so `-M:dev` boots without a -Xss flag.
;; ---------------------------------------------------------------------------

(defn hierarchy-cell-class
  "The class of a Hierarchy Panel row's cell. The open topic's row and a Done
   row are modifier classes, so the cell mounts one class prop."
  [current? done?]
  (cond-> "hierarchy-row-cell"
    current? (str " hierarchy-row-cell--current")
    done?    (str " hierarchy-row-cell--done")))

(e/defn HierarchyRow
  "One topic row in the hierarchy tree. Extracted so the row's deep DOM subtree
   macroexpands in its own stack budget."
  [i row navigate! !nav-target
   !drag-src drag-src forbidden-range !drop-cmd
   !expanded-set !scroll-node selected-card-id cards?]
  (e/client
    (let [{:keys [depth topic has-children expanded-display? fresh?]} row
          current? (shown-current? row selected-card-id cards?)
          id (:topics/id topic)
          ;; `i` is this row's display order, so the drag's [k, k+n) pair is
          ;; all a row needs: no id set crosses (tree-dnd/drag-range).
          forbidden? (tree-dnd/in-range? forbidden-range i)
          title (or (:topics/title topic) "(empty)")
          kind (or (:topics/kind topic) "basic")
          is-page (= kind "page")
          page-num (:topics/page_number topic)
          topic-status (or (:topics/status topic) "active")
          done? (= topic-status "done")
          expanded? expanded-display?
          badge (side-panel-badge kind)
          ;; Context menu (plans/custom-context-menu.md 4.2.1). Nothing here is
          ;; deletable: the panel lists the open topic's own ancestors, and
          ;; deleting one would delete the topic on screen.
          target (menu-surface/topic-row-target
                   {:topic-id id :title title :topic-kind kind
                    :root? (nil? (:topics/parent_id topic))
                    :has-children? (boolean has-children)
                    :dismissed? (boolean (:topics/dismissed topic))
                    :status topic-status
                    :priority (:topics/priority topic)
                    :deletable? false
                    :neoreader-syncable? false}
                   nil)
          open-topic! (fn [_]
                        (when-not current?
                          (cond
                            (and is-page page-num !nav-target)
                            (reset! !nav-target {:topic-id (:topics/parent_id topic)
                                                 :page page-num})
                            navigate!
                            (navigate! :viewer (nav/nav-topic id nil)))))
          toggle-children! (fn [e]
                             (.stopPropagation e)
                             (when-not current?
                               (let [sn @!scroll-node
                                     st (when sn (.-scrollTop sn))]
                                 (swap! !expanded-set
                                   (fn [s] (if (contains? s id) (disj s id) (conj s id))))
                                 (util/restore-scroll-after-render! sn st))))]
      (dom/tr
        ;; freememo.row-motion follows the key when rows move, and slides in
        ;; a row that an extract or an expand just added.
        (dom/props {:data-row-key (str id)
                    :data-enter (when fresh? "1")
                    :style {:--order i}})
        (menu-surface/RowMenu target)
        (dom/td
          ;; Every static style is a class in index.css (.hierarchy-row-cell):
          ;; each inline style property is its own reactive prop, and a scroll
          ;; mounts rows all the time. Only the depth stays inline, as a
          ;; variable the CSS turns into the indent.
          (dom/props {:class (hierarchy-cell-class current? done?)
                      :style {:--depth depth}})
          ;; DnD re-parenting on this cell (tr is display:contents → not
          ;; draggable). Page stubs are structural — not draggable.
          (tree-dnd/DragDropRow! id (not is-page)
            !drag-src drag-src forbidden? !drop-cmd)
          (when-not current?
            (a11y/KeyActivate {:label (str "Open " title)} open-topic!))
          (dom/On "click" open-topic! nil)

          (if has-children
            (dom/span
              (dom/props {:class "hierarchy-row-arrow"})
              (when-not current?
                (a11y/KeyActivate
                  {:role "button" :label (str (if expanded? "Collapse " "Expand ") title)}
                  toggle-children!))
              (dom/text (if expanded? "▼" "▶"))
              (dom/On "click" toggle-children! nil))
            (dom/span
              (dom/props {:class "hierarchy-row-arrow-spacer"})))

          (when (and is-page page-num)
            (dom/span
              (dom/props {:class "hierarchy-row-page"})
              (dom/text "p." page-num)))

          (when badge
            (let [[badge-text badge-class] badge]
              (dom/span
                (dom/props {:class (str "type-badge " badge-class)})
                (dom/text badge-text))))

          (dom/span
            (dom/props {:class "hierarchy-row-title"})
            (dom/text title)))))))

(defn card-badge
  "[text class] of a card row's kind badge. The class is a modifier of
   `.type-badge`, the one Library Cards uses for the same kind, so the row
   mounts one class prop (.claude/rules/virtual-scroll.md). An unknown kind
   reads as Basic, as in Library Cards."
  [kind]
  (case kind
    "cloze"       ["Cloze"     "type-badge-cloze"]
    "overlapping" ["Overlap"   "type-badge-overlapping"]
    "occlusion"   ["Occlusion" "type-badge-occlusion"]
    "score"       ["Score"     "type-badge-score"]
    ["Basic" "type-badge-basic"]))

(e/defn HierarchyCardRow
  "One card row in the hierarchy tree, under Cards in Hierarchy
   (plans/supermemo-like-view-of-cards.md D21, D33). A row variant of its own
   beside HierarchyRow, so neither grows past the method size limit. It is as
   tall as a topic row and shows the kind badge, the one-line label and the
   Card Table's unsynced dot. It is not draggable and not a drop target: it
   mounts no DragDropRow!. A click opens the card's Card Page (D28); a group
   row opens the Card Page of its first card (D20). The row of the card on
   the page is current, and a click on it does nothing. In a Learn Session
   or a Subset Review `open-card!` is set (session-card/opener): the click
   shows the Card Page in place of the topic body, and the route does not
   change (D8).

   Context menu (D24): the Card Table row's card target
   (freememo.card-target), with the same facts: History, Copy…, Open source
   topic and Delete. Its Edit card opens the Card Page, this row's own edit."
  [i row navigate! session-open-card! selected-card-id]
  (e/client
    (let [{:keys [depth card fresh?]} row
          ;; Current at once, from the client's selection (D5).
          current? (shown-current? row selected-card-id true)
          {:keys [id kind label unsynced?]} card
          [badge-text badge-class] (card-badge kind)
          open-card! (fn [_]
                       (when-not current?
                         (cond
                           session-open-card! (session-open-card! id)
                           navigate! (navigate! :viewer (nav/nav-card id)))))
          target (card-target/card-target (card-target/card-subject card) :viewer open-card!)]
      (dom/tr
        (dom/props {:data-row-key (dom-row-key row)
                    :data-enter (when fresh? "1")
                    :style {:--order i}})
        (menu-surface/RowMenu target)
        (dom/td
          (dom/props {:class (str (hierarchy-cell-class current? false)
                               " hierarchy-row-cell--card")
                      :style {:--depth depth}})
          (when-not current?
            (a11y/KeyActivate {:label (str "Open card " label)} open-card!))
          (dom/On "click" open-card! nil)
          (dom/span
            (dom/props {:class "hierarchy-row-arrow-spacer"}))
          (dom/span
            (dom/props {:class (str "type-badge " badge-class)})
            (dom/text badge-text))
          (dom/span
            (dom/props {:class "hierarchy-row-title"})
            (dom/text label))
          (when unsynced?
            (dom/span
              (dom/props {:class "hierarchy-row-unsynced"})
              (tooltip/Tooltip! "Not synced to Anki" :aria? true)
              (dom/text "\u25CB"))))))))

(e/defn HierarchyTree
  "Scrollable topic tree: rows query + virtual window + drag/drop. Extracted
   from HierarchySidePanel to cap macroexpansion depth."
  [user-id page-topic-id navigate! !nav-target selected-card-id open-card!]
  (e/client
    ;; :tree-mutations = tree shape; :meta-refresh = done-status (drives the
    ;; strike-through). Both re-run the rows query. Under Cards in Hierarchy
    ;; the card channel does too, so a new, edited or deleted card shows at
    ;; once (plans/supermemo-like-view-of-cards.md D23). No new channel.
   (let [cards?     (boolean dctx/cards-in-hierarchy?)
         tree-rev   (e/server (+ (e/watch (us/get-atom user-id :tree-mutations))
                                 (e/watch (us/get-atom user-id :meta-refresh))
                                 (if cards? (e/watch (us/get-atom user-id :card-mutations)) 0)))
         !expanded-set (atom #{})
         expanded-set (e/watch !expanded-set)
          ;; Server-form binding (sited-by-use): the subtree rows stay
          ;; server-side; only row-count and the window rows cross.
          ;; The page travels with its rows: the Offload keeps the old rows
          ;; while it runs again, and row-motion/arrivals! must not pair them
          ;; with the new page.
         built (e/server (e/Offload #(when-some [rows (build-hierarchy-rows* tree-rev user-id
                                                                             page-topic-id expanded-set cards?
                                                                             selected-card-id)]
                                       {:rows rows :page-topic-id page-topic-id
                                        :card-id selected-card-id})))
         rows (e/server (:rows built))]
     (when (e/server (some? rows))
       (let [;; The count, the root, the page and the row index cross as one
             ;; value. The page and the index then never pair with the rows of
             ;; the last page. The reset (sync), the scroll range (--count) and
             ;; the reveal (next rAF) then apply in one frame, in that order. As
             ;; separate transfers, the reset came a frame after the reveal and
             ;; undid it (plans/hierarchy-click-scrolls-up.md).
             shape (e/server {:count (count rows)
                              :root (:topics/id (:topic (first rows)))
                              ;; The reveal runs once for each opened topic,
                              ;; and on a Card Page once for each card.
                              :page [(:page-topic-id built) (:card-id built)]
                              :idx (current-index rows)})
             row-count (:count shape)
             row-height 36
             !scroll-node (atom nil)
              ;; Drag-and-drop nesting (no promote-to-root here — the
              ;; hierarchy tab has no root target by design).
             !drag-src (atom nil)
             drag-src (e/watch !drag-src)
              ;; The rows of the dragged topic and its shown descendants, as one
              ;; [k, k+n) pair of display orders (tree-dnd/drag-range). It is found in the
              ;; row vector the server holds, so no subtree read runs and no id
              ;; set crosses: a drag of the root once sent about 59,000 ids.
              ;; The nil test lives INSIDE the thunk on purpose. e/Offload latches
              ;; the previous value while it recomputes, so `forbidden-range` holds the
              ;; old range ([0 0] before the first drag) instead of going empty
              ;; and blanking every row for the length of the run. A stale range
              ;; only costs a drop the user cannot make: topic-move/move-topic!
              ;; rejects a cycle on the server.
             forbidden-range (e/server (e/Offload #(tree-dnd/drag-range rows drag-src)))
             !drop-cmd (atom nil)
             drop-cmd (e/watch !drop-cmd)]

         (let [[t _] (e/Token drop-cmd)]
           (when t
             (let [{:keys [src dst]} drop-cmd
                   ok (e/server (e/Offload #(topic-move/move-topic! user-id src dst)))]
               (case ok
                 (case (e/client (reset! !drop-cmd nil)) (t))))))

         (dom/div
          (dom/props {:class "tape-scroll"
                      :style {:flex "1" :overflow-y "auto" :min-height "0"
                              :scrollbar-gutter "stable"}})
          (reset! !scroll-node dom/node)
          ;; The reset key is the tree root, not the open topic. A click on a
          ;; row opens that topic, and a reset on the open topic sent the
          ;; scroll to the top on each click. reveal-current! keeps the open
          ;; topic's row in view instead.
          (let [[offset limit] (Scroll-window row-height row-count dom/node {:overquery-factor 1.5 :reset-key (:root shape)})
                  ;; Row ids of the last window, for row-motion/arrivals!. The
                  ;; open page and the offset are in the scope: a page turn or
                  ;; a scroll shows rows, it does not add them.
                !seen (e/server (atom {}))
                !revealed (atom nil)
                scroll-node dom/node]
            (dom/props {:style {:--count row-count
                                :--grid-cols "1fr"
                                :--row-height (str row-height "px")}})
            (dom/table
             (dom/props {:style {:width "100%"
                                 :font-size "13px"}})
             (e/on-unmount (row-motion/install! dom/node))
             (do
               (let [arrived (e/server (row-motion/arrivals! !seen [(:page-topic-id built) offset]
                                                             (panel-row-ids rows)))
                     window (e/server
                             (e/diff-by panel-row-key
                                        (panel-window rows offset limit arrived)))]
                 ;; A row's key says whether it is a card or a topic, so a
                 ;; keyed slot never switches between the two variants.
                 (e/for [row window]
                   (if (:card row)
                     (HierarchyCardRow (:pos row) row navigate! open-card! selected-card-id)
                     (HierarchyRow (:pos row) row navigate! !nav-target
                                   !drag-src drag-src forbidden-range !drop-cmd
                                   !expanded-set !scroll-node selected-card-id cards?))))
               (when (zero? row-count)
                 (dom/tr
                  (dom/props {:style {:--order 1 :height "auto"}})
                  (dom/td
                   (dom/props {:style {:padding "16px 12px" :text-align "center"
                                       :color "var(--color-text-secondary)" :font-size "13px"}})
                   (dom/text "No items."))))))
            (reveal-current! scroll-node !revealed shape row-height))))))))

(e/defn CardsInHierarchyToggle
  "The Hierarchy Panel header's switch for Cards in Hierarchy
   (plans/supermemo-like-view-of-cards.md D17). It runs the toggle that the
   document context holds, the one the palette's Toggle Cards in Hierarchy
   runs. Turning the mode on also shows the Hierarchy tab (D18).
   `aria-pressed` and the pressed modifier class show the current state.
   Context menu: none. The button acts on no subject, so it builds no target
   (docs/feature-obligations.md, A new surface owes the context menu a
   decision)."
  [show-left-pane!]
  (e/client
    (let [on? (boolean dctx/cards-in-hierarchy?)
          toggle! dctx/toggle-cards-in-hierarchy!]
      (dom/button
        (dom/props {:class (str "side-panel__mode-toggle"
                             (when on? " side-panel__mode-toggle--on"))
                    :type "button"
                    :aria-pressed (str on?)})
        (tooltip/Tooltip! "Cards in Hierarchy" :aria? true)
        (dom/text "Cards")
        (dom/On "click"
          (fn [_]
            (when (and toggle! (true? (toggle!)))
              (show-left-pane! "hierarchy")))
          nil)))))

(e/defn HierarchySidePanel
  "The Viewer's left panel. `selected-card-id` is the card a Card Page shows,
   or nil on a topic page: its row is then the current one
   (plans/supermemo-like-view-of-cards.md D12). `open-card!` is nil, or in a
   Learn Session or a Subset Review the card row click that shows the card in
   place of the topic body (D8, session-card/opener)."
  [user-id page-topic-id root-topic-id navigate! !nav-target selected-card-id open-card!]
  (e/client
    ;; Frame isolation — remounts only when root-topic-id changes (i.e. when
    ;; navigating between documents). Page navigation within one document
    ;; updates :current? reactively without remount, so !open? state and the
    ;; DOM subtree persist across page scrolls.
    (e/for-by identity [_k [root-topic-id]]
      (let [;; A saved state restores at every Viewer viewport, including a state
            ;; a command set. Only a document with no saved state starts closed on
            ;; a phone or a portrait tablet (900px or less), where the open panel
            ;; covers the document. A deref, not a watch: rotating the device must
            ;; not re-create !open?.
            default-open?   (not @viewport/!compact?)
            persisted-open? (e/server (e/Offload #(settings/get-hierarchy-open
                                                    user-id root-topic-id default-open?)))
            initial-open?   persisted-open?
            !open?          (atom initial-open?)
            open?           (e/watch !open?)
            !save           (atom nil)
            save-val        (e/watch !save)
            [?save-token _] (e/Token save-val)
            persisted-width (e/server (e/Offload #(settings/get-hierarchy-width user-id root-topic-id)))
            !width-px       (atom persisted-width)
            width-px        (e/watch !width-px)
            !width-save     (atom nil)
            width-save      (e/watch !width-save)
            [?width-token _] (e/Token width-save)
            persisted-tab   (e/server (settings/get-left-panel-tab user-id root-topic-id))
            !tab             (atom persisted-tab)
            tab              (e/watch !tab)
            !tab-save        (atom nil)
            tab-save         (e/watch !tab-save)
            [?tab-token _]   (e/Token tab-save)
            toggle-left-pane!
            (e/snapshot
              (fn []
                (let [next-open? (not @!open?)]
                  (reset! !open? next-open?)
                  (reset! !save next-open?))))
            show-left-pane!
            (e/snapshot
              (fn [tab]
                (when (#{"hierarchy" "pins"} tab)
                  (reset! !open? true)
                  (reset! !save true)
                  (reset! !tab tab)
                  (reset! !tab-save tab))))]

        (bus/publish-ctx! {:toggle-left-pane! toggle-left-pane!
                           :show-left-pane! show-left-pane!})
        (e/on-unmount #(bus/retract-ctx! [:toggle-left-pane! :show-left-pane!]))

        (when-some [token ?save-token]
          (let [r (e/server (e/Offload #(settings/save-hierarchy-open user-id root-topic-id save-val)))]
            (case r (if (:success r) (token) (token (:error r))))))

        (when-some [token ?width-token]
          (let [r (e/server (e/Offload #(settings/save-hierarchy-width user-id root-topic-id width-save)))]
            (case r (if (:success r) (token) (token (:error r))))))

        (when-some [token ?tab-token]
          (let [r (e/server (e/Offload
                              #(settings/save-left-panel-tab user-id root-topic-id tab-save)))]
            (case r (if (:success r) (token) (token (:error r))))))

        (SidePanelShell
          {:side :right
           :class "hierarchy-side-panel"
           :toggle-aria-label "Toggle hierarchy panel"
           :resize-aria-label "Resize hierarchy panel"
           :open? open? :!open? !open? :!save !save
           :width-px width-px :!width-px !width-px :!width-save !width-save}
          (e/fn []
            (dom/div
              (dom/props {:class "side-panel__tabs" :role "tablist"
                          :aria-label "Left panel"})
              (e/for [entry (e/diff-by :id [{:id "hierarchy" :label "Hierarchy"}
                                              {:id "pins" :label "Pins"}])]
                (let [id (:id entry)
                      selected? (= tab id)]
                  (dom/button
                    (dom/props {:class (str "side-panel__tab"
                                         (when selected? " side-panel__tab--active"))
                                :type "button" :role "tab"
                                :aria-selected (str selected?)})
                    (dom/text (:label entry))
                    (dom/On "click"
                      (fn [_] (reset! !tab id) (reset! !tab-save id)) nil)))))
            (CardsInHierarchyToggle show-left-pane!))
          (e/fn []
            (case tab
              "pins" (PinsBody page-topic-id user-id)
              (if (nil? page-topic-id)
                (dom/div
                  (dom/props {:style {:padding "16px 12px" :font-size "13px"
                                      :color "var(--color-text-secondary)"}})
                  (dom/text "No page selected."))
                (HierarchyTree user-id page-topic-id navigate! !nav-target
                  selected-card-id open-card!)))))))))
