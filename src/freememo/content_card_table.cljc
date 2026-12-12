(ns freememo.content-card-table
  "Unified card table component — virtual-scrolled card list with edit/delete.
   Queries by topic-id: a root lists every card in the document, and any other
   topic (page or extract) lists its own cards and its descendants' cards.
   A filter bar narrows the rows by text, kind and sync state
   (plans/card-table-filter.md)."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.doc-context :as dctx]
   [freememo.motion :as motion]
   [freememo.scroll :refer [Scroll-window]]
   [contrib.data :refer [clamp-left]]
   [freememo.card-components :refer [CardRow PendingCardRow card-view rtl-text? unsynced?]]
   [freememo.card-rows :as rows]
   [freememo.row-motion :as row-motion]
   [freememo.card-filter :as card-filter]
   [freememo.forms-ext :as forms-ext]
   [freememo.util :as util]
   [freememo.anki-review :as review]
   [freememo.anki-review-overlay :as review-overlay]
   [freememo.command-bus :as bus]
   [freememo.card-modals :refer [EditCardModal CopyCardModal]]
   [freememo.occlusion-modal :refer [OcclusionModal]]
   [freememo.score-toolbar :refer [ScoreEditLoader]]
   [freememo.client-state :as cs]
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.user-state :as us])
   #?(:clj [taoensso.telemere :as tel])
   [freememo.optimistic :as opt]))

(def review-command-states review/review-command-states)

(def review-state-label review/review-state-label)

(defn scroll-to-card-row! [node top]
  #?(:cljs (.scrollTo node #js {:top top :behavior "smooth"})
     :clj nil))

(defn row-count-label
  "The header's count text. `rows` and `total` are display rows (shown, and in
   the whole scope); `cards` and `unsynced` count the shown rows' members.
   Post: \"N of M rows\" while `filtering?`, else \"N rows\"; then \", C cards\"
         when C differs from N, then \" (U unsynced)\" when U > 0."
  [rows total cards unsynced filtering?]
  (str (if filtering? (str rows " of " total) rows)
    " row" (when (not= (if filtering? total rows) 1) "s")
    ;; Rows and cards, stated separately whenever a group makes them differ —
    ;; the same dual idiom /library/cards uses.
    (when (not= rows cards) (str ", " cards " cards"))
    (when (pos? unsynced) (str " (" unsynced " unsynced)"))))

(defn focus-filter-input!
  "Focus the filter input and select its text, two frames from now: the palette
   that ran :filter-cards restores focus to its opener as it unmounts, and that
   restore has to land first (the nav_rail.cljc open-with-focus! shape)."
  [node]
  #?(:cljs (js/requestAnimationFrame
             (fn [] (js/requestAnimationFrame (fn [] (.focus node) (.select node)))))
     :clj nil))

(defn reset-filters!
  "Clear all three filters at once, cancelling a pending debounced text write
   so it cannot land after the clear."
  [!timer !filter-text !filter-kind !filter-unsynced?]
  #?(:cljs (do (some-> @!timer js/clearTimeout)
               (reset! !filter-text "")
               (reset! !filter-kind "")
               (reset! !filter-unsynced? false))
     :clj nil))

(defn on-filter-keydown!
  "Escape clears a non-empty filter input at once, and blurs an empty one. The
   key stops here, so no enclosing Escape handler also acts on it."
  [e !timer !filter-text]
  #?(:cljs (when (= "Escape" (.-key e))
             (.stopPropagation e)
             (.preventDefault e)
             (let [input (.-target e)]
               (if (= "" (.-value input))
                 (.blur input)
                 (do (set! (.-value input) "")
                     (some-> @!timer js/clearTimeout)
                     (reset! !filter-text "")))))
     :clj nil))

(defn clear-filter-input!
  "Empty the uncontrolled filter input and cancel its pending debounced write,
   so the old text can land neither in the box nor in !filter-text."
  [!timer node]
  #?(:cljs (do (util/cancel-debounce! !timer)
               (set! (.-value node) ""))
     :clj nil))

(e/defn CardFilterBar
  "Text, kind and Unsynced filters for the card table.
   Pre:  the atoms belong to ContentCardTable; `kind` and `unsynced?` are their
         watched values. `topic-id` is the table's topic.
   Post: !filter-text holds the input's text 150 ms after the last keystroke.
         A new `topic-id` clears all three filters and the input box, so every
         topic starts unfiltered. Unmount clears the three filters too.
   The frame stays mounted across a topic change: a Learn Session Next does
   not build it again (plans/learn-next-speed/issues/05). The input is
   uncontrolled, so the reset empties the box itself."
  [!filter-text !filter-kind !filter-unsynced? kind unsynced? topic-id]
  (e/client
    (let [!timer (atom nil)
          !seen (atom {})]
      (e/on-unmount #(reset-filters! !timer !filter-text !filter-kind !filter-unsynced?))
      (dom/input
        (dom/props {:type "text" :class "input card-filter-input"
                    :placeholder "Filter cards…" :aria-label "Filter cards"})
        ;; Keyed by the node, so a remount of the bar retracts only its own
        ;; invoker, in whatever order the old and new bars mount.
        (let [node dom/node]
          (bus/publish-invoker! :filter-cards node #(focus-filter-input! node))
          (e/on-unmount #(bus/retract-invoker! :filter-cards node)))
        (dom/On "input"
          (fn [e] (util/debounce! !timer !filter-text (-> e .-target .-value) 150))
          nil)
        (dom/On "keydown" (fn [e] (on-filter-keydown! e !timer !filter-text)) nil)
        ;; The per-topic reset. Last form: an effect gates no frame.
        (let [node dom/node]
          (util/reset-on-key! !seen :topic topic-id
            [[!filter-text ""] [!filter-kind ""] [!filter-unsynced? false]]
            #(clear-filter-input! !timer node))))
      (e/for [[t {picked :kind}] (forms-ext/Select! :kind kind card-filter/kind-options
                                   :class "input card-filter-kind"
                                   :aria-label "Filter by card kind")]
        (case (reset! !filter-kind picked) (t)))
      (dom/button
        (dom/props {:type "button"
                    :class (str "filter-chip" (when unsynced? " filter-chip-active"))
                    :aria-pressed (boolean unsynced?)})
        (dom/text "Unsynced")
        (dom/On "click" (fn [_] (swap! !filter-unsynced? not)) nil)))))

;; Query wrapper: takes refresh arg to create Electric reactive dependency
;; For root topics (no parent), fetches ALL descendant cards via get-all-flashcards.
;; For child topics (pages, extracts), fetches the cards of the topic AND of
;; every descendant. A PDF page's cards are mostly on the extracts made from
;; it, so a page that listed only its own cards read "No cards yet" beside a
;; child extract that held four.
(defn get-cards-for-topic* [_refresh topic-id user-id]
  #?(:clj (try
            (if-not topic-id
              {:success true :cards [] :card-revision @(us/get-atom user-id :card-mutations)
               :topic-id topic-id}
              (let [card-revision @(us/get-atom user-id :card-mutations)
                    topic (db/get-topic topic-id)
                    is-root? (nil? (:topics/parent_id topic))
                    cards (if is-root?
                            (db/get-all-flashcards topic-id)
                            (db/get-flashcards-for-subtree topic-id))]
                ;; One row per authoring group, matching /library/cards — an
                ;; occlusion group is ONE row here too (freememo.card-rows).
                {:success true :cards (rows/collapse-groups cards) :card-revision card-revision
                 :topic-id topic-id}))
            (catch Exception e
              (tel/error! {:id ::get-cards-for-topic :data {:topic-id topic-id}} e)
              {:success false :error (.getMessage e)}))
     :cljs nil))

(defn window-views
  "The card-views of the saved rows that the scroll window shows.
   Pre:  `visible` holds indexes into `rows`, in display order. `pending`
         optimistic rows sit above them, so position `pos` shows at display
         order pending + pos.
   Post: one view per position whose display order lies in
         [offset, offset + limit). Each carries :pos, and :fresh? when its
         row key is in `arrived`."
  [rows visible offset limit pending arrived]
  (let [start (max 0 (- offset pending))
        end (max start (min (count visible) (- (+ offset limit) pending)))]
    (mapv (fn [pos]
            (let [row (nth rows (nth visible pos))]
              (assoc (card-view row)
                :pos pos
                :fresh? (contains? arrived (:row-key row)))))
      (range start end))))

(defn land-pending!
  "Forget a landed overlay entry, and remember the ids of the cards it stood
   for in !landed. A row for one of those cards takes the place of the pending
   row that already slid in, so it must not slide in a second time."
  [!landed tid]
  #?(:cljs (do (swap! !landed into (get-in @(cs/get-atom :pending-cards) [tid :real-ids]))
               (opt/forget-pending! tid))
     :clj nil))

(e/defn ContentCardTable []
  (e/client
    (let [topic-id dctx/page-topic-id card-font-size dctx/card-font-size user-id dctx/user-id
          ;; The refresh sum is built on the server, where it is read. A client
          ;; sum was a client-owned value that the server read back, here and in
          ;; ContentToolbar, and that round trip exposes a value to Electric's
          ;; :diff-corruption race. topic-id and user-id still make the trip,
          ;; and DocumentRoot's anchor holds them.
          ;; See bugs/20260926-electric-input-diff-corruption/README.md.
          cards-result (e/server
                         (let [rev (+ (e/watch (us/get-atom user-id :refresh))
                                     (e/watch (us/get-atom user-id :sync-mutations))
                                     (e/watch (us/get-atom user-id :card-mutations)))]
                           (e/Offload #(get-cards-for-topic* rev topic-id user-id))))
          !editing-card (atom nil)
          editing-card (e/watch !editing-card)
          !anki-status (atom :idle)
          !anki-payload (atom nil)
          !anki-check-tick (atom 0)
          !review-cursors (atom {})
          !review-target (atom nil)
          !review-message (atom nil)
          ;; Keys for the per-topic reset in the last form (util/reset-on-key!).
          !topic-seen (atom {})
          ;; Row keys of the last card query, server-side, for row-motion/arrivals!.
          !seen (e/server (atom {}))
          ;; Card ids whose pending row has landed (land-pending!).
          !landed (atom #{})
          ;; The filters. !filter-text is the DEBOUNCED text; the input owns
          ;; what is typed. One map built here is what crosses to the server.
          !filter-text (atom "")
          !filter-kind (atom "")
          !filter-unsynced? (atom false)
          filter-kind (e/watch !filter-kind)
          filter-unsynced? (e/watch !filter-unsynced?)
          filters {:text (e/watch !filter-text)
                   :kind (not-empty filter-kind)
                   :unsynced? filter-unsynced?}
          filtering? (card-filter/active? filters)
          filter-query (card-filter/query (:text filters))]

      ;; Find next marked, suspended and remarked card are offered on the
      ;; Viewer only while this table is mounted to serve them
      ;; (freememo.library-cards-review/review-host?).
      (bus/publish-ctx! {:card-table-review? true})
      (e/on-unmount #(bus/retract-ctx! [:card-table-review?]))
      (when editing-card
        ;; :mode is checked before :kind because a copy request carries BOTH,
        ;; and its kind must not route it back to the editor it came from.
        (if (= :copy (:mode editing-card))
          (CopyCardModal !editing-card user-id)
          (case (:kind editing-card)
            ;; CardRow puts {:kind "occlusion" :mode :edit :group-id N} in the
            ;; atom — the occlusion modal treats it as its edit request.
            "occlusion" (OcclusionModal !editing-card user-id)
            ;; Score rows load their group into the in-view score editor
            ;; (waveform region + rect pages) instead of opening a modal.
            "score" (when dctx/is-score?
                      (ScoreEditLoader user-id !editing-card))
            (EditCardModal !editing-card user-id))))

      ;; Both branch reads are server-sited. `cards-result` holds the whole card
      ;; vector; reading :success (or :error) from client scope would pull that
      ;; vector across before any windowing below it runs. Same shape as
      ;; library_cards/CardsResultRegion.
      (if (e/server (:success cards-result))
        ;; `all-rows` is the scope; `cards-vec` is what the filters keep. Each
        ;; value below reads the one it means. present-ids, manifest and rtl?
        ;; read `all-rows`: a pending row whose card is filtered out must still
        ;; clear, and AnkiOverlay calls AnkiConnect whenever its manifest
        ;; changes, which a filtered manifest would do on every keystroke.
        (let [all-rows (e/server (vec (:cards cards-result)))
              row-texts (e/server (mapv card-filter/row-search-text all-rows))
              cards-vec (e/server (card-filter/filter-rows filters all-rows row-texts))
              total-rows (e/server (count all-rows))
              row-member-ids (e/server (mapv :member-ids cards-vec))
              ;; The optimistic deletions cross to the server, and the visible
              ;; rows are computed there, beside the window that reads them.
              deletions (e/watch (cs/get-atom :pending-deletions))
              visible-indexes (e/server (opt/visible-card-indexes row-member-ids deletions
                                          (:card-revision cards-result)))
              visible-member-ids (e/server (mapv #(nth row-member-ids %) visible-indexes))
              row-count (e/server (count visible-indexes))
              ;; Rows new since the last query, which slide in when they mount.
              ;; From `all-rows`, so a filter change makes no arrivals. The
              ;; scope is the topic the result was READ for: the Offload keeps
              ;; the old topic's cards while the new query runs, and the
              ;; current topic-id paired with them made every card of the next
              ;; topic read as new.
              arrived (e/server (row-motion/arrivals! !seen (:topic-id cards-result)
                                  (into #{} (map :row-key) all-rows)))
              card-count (e/server (rows/card-count cards-vec))
              manifest (e/server (review/pushed-manifest all-rows))
              anki-overlay (review-overlay/AnkiOverlay
                             user-id manifest !anki-status !anki-payload !anki-check-tick)
              review-target (e/watch !review-target)
              review-message (e/watch !review-message)
              ;; Counted over MEMBERS, not rows: this is an Anki-note count and
              ;; a group row holds one note per member.
              ;; `card-components/unsynced?` is the same rule `db/unsynced-sql`
              ;; runs, so this label and every SQL count answer one question. It
              ;; used to be a timestamp test while the reconcile ran the digest,
              ;; and the two disagreed on exactly the edits that move one and not
              ;; the other — which is how "13 rows (1 unsynced)" sat next to
              ;; "already in sync" with nothing able to clear it.
              unsynced-count (e/server (count (filter unsynced? (mapcat :members cards-vec))))
              font-sz (or card-font-size 13)
              ;; Fixed row height: 12px padding + 28px content line + 1px border.
              ;; font-sz drives the text line within this budget, not the row height
              ;; (adding it left an empty band below every row).
              row-height 41
              ;; Optimistic add-card overlay (freememo.optimistic :pending-cards,
              ;; per-session client state). present-ids crosses from the server
              ;; card query; the overlay merge is client-side.
              pending-map (e/watch (cs/get-atom :pending-cards))
              ;; Union of MEMBER ids, not row ids: an occlusion add's entry
              ;; holds one real-id per mask group, and landed-pending-tempids
              ;; only forgets it once every one of them is present. Row ids
              ;; alone would leave the pending row up forever.
              present-ids (e/server (set (mapcat :member-ids all-rows)))
              overlay-entries (e/server (opt/visible-pending-cards pending-map topic-id present-ids))
              landed-tempids (e/server (opt/landed-pending-tempids pending-map topic-id present-ids))
              pending-count (count overlay-entries)
              ;; Cards that already have a row on screen: a pending row now, or
              ;; one that has landed. Their saved row replaces that row in place.
              taken-ids (into (e/watch !landed) (mapcat :real-ids) (vals pending-map))
              total-row-count (+ pending-count row-count)]
          ;; Auto-forget confirmed overlay entries once their cards have landed
          ;; in the refetched list (keeps :pending-cards from accumulating). The
          ;; forget mutates the overlay (unmounting this branch), so it fires from
          ;; e/on-unmount when (t) spends the token.
          (e/for [tid (e/diff-by identity landed-tempids)]
            (let [[t _] (e/Token tid)]
              (when t
                (e/on-unmount #(land-pending! !landed tid))
                (t))))
          ;; The header sits OUTSIDE the scroll box, so the filter stays in
          ;; view and row 0 starts at scrollTop 0. It shows while a row shows
          ;; or a filter is on, so a filter that matches nothing can still be
          ;; cleared.
          ;; ALWAYS MOUNTED, hidden by a prop. A `when` on that test remounted
          ;; the header each time the test re-emitted — every filter change
          ;; does — and the remount unmounted CardFilterBar, whose unmount
          ;; clears the filters: one keystroke filtered for a frame and then
          ;; undid itself (docs/electric-patterns.md, "A `case` Remounts Its Branch").
          ;; `hidden` is in its own props map: it derives from a server read,
          ;; and an absent map nulls every prop in it (docs/electric-patterns.md).
          (dom/div
            (dom/props {:class "card-table-header"})
            (dom/props {:hidden (not (or filtering? (pos? row-count)))})
            (dom/div
              (dom/props {:class "card-table-count" :aria-live "polite"})
              (dom/text (row-count-label row-count total-rows card-count unsynced-count filtering?))
              (when review-message
                (dom/span
                  (dom/props {:class "card-review-message"})
                  (dom/text ", " review-message)))
              ;; The unsynced count flashes when this tab's push or edit
              ;; changed it. Last form: an effect gates no frame.
              (motion/flash-own-change! dom/node (e/server (:topic-id cards-result)) unsynced-count))
            ;; Its own element: a keyed loop never shares a parent's child
            ;; slots (docs/electric-patterns.md, "An e/for Gets an Element of Its Own").
            (dom/div
              (dom/props {:class "card-filter-bar"})
              (CardFilterBar !filter-text !filter-kind !filter-unsynced?
                filter-kind filter-unsynced? topic-id)))
          (dom/div
            (dom/props {:style {:flex "1" :overflow-y "auto" :min-height "0" :scrollbar-gutter "stable"}})
            (let [scroll-node dom/node
                  find-next! (fn [state]
                               (let [matches (review/matching-row-indexes
                                               visible-member-ids anki-overlay state)
                                     target (review/next-row-index
                                              matches (get @!review-cursors state -1))]
                                 (if (some? target)
                                   (let [position (inc (count (take-while #(not= % target) matches)))]
                                     (swap! !review-cursors assoc state target)
                                     (reset! !review-target target)
                                     (reset! !review-message
                                       (str (review-state-label state) " card " position
                                         " of " (count matches)))
                                     (scroll-to-card-row! scroll-node (* (+ pending-count target) row-height)))
                                   (do
                                     (reset! !review-target nil)
                                     (reset! !review-message
                                       (str "No " (review-state-label state)
                                         (if filtering?
                                           " cards match the filters."
                                           " cards in this content.")))))))]
              (e/for [[command-id state] (e/diff-by first review-command-states)]
                (e/for [request (bus/Requests command-id)]
                  (let [[t _] (e/Token (:invocation-id request))]
                    (when t
                      (case (find-next! state)
                        (case (bus/consume! (:invocation-id request))
                          (t))))))))
            (let [[offset limit] (Scroll-window row-height total-row-count dom/node
                                   {:overquery-factor 2
                                    :reset-key [topic-id (:text filters) filter-kind filter-unsynced?]})
                  first-card (e/server (first all-rows))
                  rtl? (e/server (rtl-text? (or (:flashcards/question first-card)
                                              (:flashcards/cloze first-card))))]
              (dom/props {:class "tape-scroll"
                          ;; C1c per-row transform positioning (see .tape-scroll in index.css):
                          ;; --count → table height (scroll range), --grid-cols → the row grid.
                          :style {:--count total-row-count :--row-height (str row-height "px")
                                  :--grid-cols "24px 1fr 1fr 40px"}})
              (dom/table
                (dom/props {:dir (if rtl? "rtl" "ltr")
                            :class "card-table"
                            ;; display:block + column template live in index.css (C1c).
                            :style {:width "100%"
                                    :border-collapse "separate"
                                    :border-spacing "0"
                                    :table-layout "fixed"
                                    :font-size (str font-sz "px")
                                    :direction (if rtl? "rtl" "ltr")}})
                ;; Pending and saved rows share one index space.
                (e/for [[i entry] (e/diff-by (comp :tempid second) (map-indexed vector overlay-entries))]
                  (PendingCardRow entry user-id i))
                ;; Rows slide by key, whichever node paints them.
                (e/on-unmount (row-motion/install! dom/node))
                ;; Each row's VIEW is diffed, so its content crosses with it. A
                ;; slot loop read each card with its own (e/server …) keyed on a
                ;; client index, so a row added above moved every slot to
                ;; another card, and each slot went empty for the round trip of
                ;; its read. Positions come from the server; the pending count
                ;; is added here, so a pending row moves the rows at once.
                (let [window (e/server
                               (e/diff-by :row-key
                                 (window-views cards-vec visible-indexes offset limit
                                   pending-count arrived)))]
                  (e/for [view window]
                    (let [pos (:pos view)]
                      (CardRow view !editing-card user-id (+ pending-count pos) anki-overlay
                        (= pos review-target) filter-query
                        ;; A row that takes a pending row's place does not
                        ;; slide in again.
                        (and (:fresh? view) (not-any? taken-ids (:member-ids view)))))))
                ;; Not .card-table-empty when the filters hid every row: that
                ;; class collapses the panel on a phone, and the filter bar
                ;; above must stay usable. `filtering?`, not `total-rows`: an
                ;; optimistic delete of the last card empties the rows before
                ;; the query says the scope is empty.
                (when (zero? total-row-count)
                  (dom/tr
                    (dom/props {:class (if filtering? "card-table-no-match" "card-table-empty")
                                :style {:height "auto"}})
                    (dom/td
                      (dom/props {:style {:grid-column "1 / -1" :text-align "center" :padding "24px 12px"
                                          :color "var(--color-text-hint)" :font-size "13px"}})
                      (dom/text (if filtering?
                                  "No cards match the filters."
                                  "No cards yet. Select a passage, then choose Generate from selection.")))))))))
        (dom/div
          (dom/props {:style {:color "var(--color-danger-text)" :font-size "13px" :padding "8px 12px"}})
          (dom/text "Error loading cards: " (e/server (:error cards-result)))))
      ;; This component stays mounted across a Learn Session Next, so the open
      ;; card editor and the review position of topic N reset when the scope
      ;; changes, or they show on topic N+1. The scope is the table's own: the
      ;; review cursors are row indexes into its list. CardFilterBar resets
      ;; the filters and its input box on the same key change. !landed holds
      ;; card ids, unique across topics, so it stays.
      ;; Last form: an effect gates no frame.
      (util/reset-on-key! !topic-seen :scope topic-id
        [[!editing-card nil] [!review-cursors {}] [!review-target nil]
         [!review-message nil]]))))
