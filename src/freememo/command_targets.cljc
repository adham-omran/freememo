(ns freememo.command-targets
  "What a target command acts on, and whether it can act on a given target.

   A TARGET is the thing a right-click or a focused row hands a command:

     {:kind     one of `target-kinds`
      :subjects [subject …]   ; at least one, plain data
      :input    any           ; the value a :menu-input step collected
      :surface  {…}}          ; client-only handles: a Quill instance, an anchor
                              ; element, the surface's own callbacks

   `:surface` never crosses the wire. command-bus strips it before a :queue
   command is enqueued, so everything a server effect reads lives in
   `:subjects` or `:input`.

   A registry entry opts in with `:target` (a kind), `:arity` (`:one` by
   default, or `:many`), and two sets of SUBJECT TESTS: `:target-if` hides the
   item when a subject fails a test, and `:enable-if` shows it disabled with the
   test's reason. The tests are named here, so the registry stays pure data.

   Pure: it requires only clojure.string and `freememo.undo-window`, so a clj test
   reaches all of it."
  (:require [clojure.string :as str]
            [freememo.undo-window :as undo-window]))

(def target-kinds
  "The kinds of thing a target command can act on."
  #{:topic :card :image :audio-clip :caret :pdf-page})

(def arities #{:one :many})

(defn- same-origin-src?
  "True when the image's bytes come from this app or are inline. Copy image
   works there without the remote origin's CORS headers."
  [src]
  (let [src (str src)]
    (or (str/starts-with? src "data:")
        (str/starts-with? src "/api/media/"))))

(def subject-tests
  "Named facts a subject must hold. A registry entry names them in
   `:target-if` and `:enable-if`.

   Each test reads keys a surface puts on its subjects. A key the surface does
   not know is absent, and every hide test reads an absent key as the safe
   answer: the item is hidden, never offered on a guess. :pin-room is the one
   enable test, and it says why it differs."
  {:root               (fn [s] (true? (:root? s)))
   :not-root           (fn [s] (false? (:root? s)))
   :has-children       (fn [s] (true? (:has-children? s)))
   :dismissed          (fn [s] (true? (:dismissed? s)))
   :not-dismissed      (fn [s] (false? (:dismissed? s)))
   :not-done           (fn [s] (and (string? (:status s)) (not= "done" (:status s))))
   ;; A PDF whose root? is unknown counts as a root: nearly every PDF is one.
   :not-pdf-root       (fn [s] (and (some? (:topic-kind s))
                                    (not (and (= "pdf" (:topic-kind s))
                                              (not (false? (:root? s)))))))
   :deletable          (fn [s] (true? (:deletable? s)))
   :neoreader-syncable (fn [s] (true? (:neoreader-syncable? s)))
   :has-topic          (fn [s] (some? (:topic-id s)))
   :has-history        (fn [s] (some? (:history-scope s)))
   ;; A kind the Copy Card modal copies (card-target/card-subject).
   :copyable           (fn [s] (true? (:copyable? s)))
   :cross-origin-src   (fn [s] (and (string? (:src s)) (not (same-origin-src? (:src s)))))
   ;; An enable test, never a hide test. A card field cannot count its topic's
   ;; pins, so an unknown count leaves the row enabled: :add-pin re-checks the
   ;; cap in its transaction and a refusal reaches the banner strip.
   :pin-room           (fn [s] (let [n (:pin-count s)] (or (nil? n) (< n 2))))
   ;; The next four are enable tests too. Each reads a fact that is false only
   ;; when the surface or the browser KNOWS the action cannot work, so an
   ;; absent fact leaves the row enabled. The context menu states the first
   ;; three from the browser when it opens (freememo.context-menu).
   :secure-context     (fn [s] (not (false? (:clipboard-ok? s))))
   :clipboard-api      (fn [s] (not (false? (:menu-copy-ok? s))))
   :card-gen-available (fn [s] (not (false? (:card-gen-available? s))))
   :add-cloze-available (fn [s] (not (false? (:add-cloze-available? s))))
   :has-text           (fn [s] (not (false? (:has-text? s))))
   :looping            (fn [s] (true? (:looping? s)))
   :not-looping        (fn [s] (false? (:looping? s)))
   :math-ready         (fn [s] (true? (:math-ready? s)))
   :has-selection      (fn [s] (not (str/blank? (:selection-text s))))
   :has-text-selection (fn [s] (pos? (or (:selection-length s) 0)))
   :no-text-selection  (fn [s] (= 0 (:selection-length s)))
   ;; The document editor's caret, not a card field's: card actions act on
   ;; the open document (plans/toolbar-card-actions-fold.md §5).
   :document-editor    (fn [s] (true? (:document-editor? s)))})

(def enable-reasons
  "Why an item shows disabled, for each test an `:enable-if` may name."
  {:pin-room "Max 2 pins. Remove one first."
   :secure-context "Copying needs a secure connection. Open the app over https or on localhost."
   :clipboard-api "This browser cannot copy from a menu. Use Ctrl+C or Cmd+C."
   :card-gen-available "Card generation is not available here."
   :add-cloze-available "Adding a cloze card is not available here."
   :has-text "Extract the text first."})

(def implicit-enable-if
  "Enable tests a command always carries, by command id, whatever its registry
   entry says. They state what the browser or the surface can do, not what a
   user may do, so they belong to the handler and not to the registry. Each
   vector is in the order the reasons should win: a plain-http page reports
   the connection before the missing API."
  {:copy-image               [:secure-context :clipboard-api]
   :copy-image-address       [:secure-context :clipboard-api]
   :copy-editor-selection    [:secure-context :clipboard-api]
   :cut-editor-selection     [:secure-context :clipboard-api]
   :copy-pdf-selection       [:secure-context :clipboard-api]
   :generate-document-cards  [:card-gen-available]
   :add-cloze-at-caret       [:add-cloze-available]
   :generate-cards-for-topic [:has-text]})

(defn effective-enable-if
  "The enable tests of command `id`: its implicit ones, then its entry's.
   Post: a vector, so the first failing test is the same on every call."
  [id entry]
  (vec (distinct (concat (implicit-enable-if id) (sort (:enable-if entry))))))

(defn- holds? [test-key subjects]
  (let [test (get subject-tests test-key)]
    (every? test subjects)))

(defn applicable?
  "True when `entry` can act on `target`.

   Pre : `entry` is a registry entry. `target` is a target map or nil.
   Post: true iff the entry declares the target's kind, the subject count fits
         its arity, and every subject holds every `:target-if` test.
         `:enable-if` does not count here: a disabled item still applies."
  [entry target]
  (let [subjects (:subjects target)]
    (boolean
      (and (some? (:target entry))
           (= (:target entry) (:kind target))
           (seq subjects)
           (or (= :many (:arity entry)) (= 1 (count subjects)))
           (every? #(holds? % subjects) (:target-if entry))))))

(defn disabled-reason
  "The reason `entry` is shown disabled for `target`, or nil when it is enabled.

   Pre : (applicable? entry target).
   Post: nil, or the reason of the first `:enable-if` test a subject fails."
  [entry target]
  (some (fn [k] (when-not (holds? k (:subjects target)) (get enable-reasons k)))
    (:enable-if entry)))

(defn menu-label
  "The text a menu row shows: `:menu-label`, else the palette `:label`."
  [entry]
  (or (:menu-label entry) (:label entry)))

(defn menu-items
  "The menu rows for `target`, in display order.

   Pre : `registry` maps command id → entry.
   Post: a vector of {:id :label :group :danger? :disabled-reason}, one per
         entry that applies to `target`, sorted by the entry's `:menu`
         [group rank]. A change of `:group` between two rows is where the menu
         draws a divider."
  [registry target]
  (->> registry
    (keep (fn [[id entry]]
            (when (applicable? entry target)
              {:id id
               :label (menu-label entry)
               :group (first (:menu entry))
               :rank (second (:menu entry))
               :danger? (true? (:danger? entry))
               :disabled-reason (disabled-reason
                                  (assoc entry :enable-if (effective-enable-if id entry))
                                  target)})))
    (sort-by (juxt :group :rank :label))
    (mapv #(dissoc % :rank))))

(defn- count-label
  "`label` with \" N of M\" when `n` < `total`. A trailing ellipsis stays
   last: \"Delete…\" reaching one of three reads \"Delete 1 of 3…\"."
  [label n total]
  (if (< 0 n total)
    (let [dots? (str/ends-with? label "…")
          base (cond-> label dots? (subs 0 (dec (count label))))]
      (str base " " n " of " total (when dots? "…")))
    label))

(defn batch-actions
  "The Batch Bar's rows for a Row Selection
   (plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D4).

   Unlike `applicable?`, which the context menu uses and which needs every
   subject to qualify, a Batch Bar command acts on the subjects that qualify
   and says so when they are not all of them: \"Mark done 3 of 5\".

   Pre : `registry` maps command id → entry; `ids` are command ids in display
         order; `subjects` is the Row Selection's subjects.
   Post: one {:id :label :subjects :show?} per id, in the order of `ids`.
         `:subjects` are those that hold every `:target-if` test of the entry,
         in input order. `:show?` is true iff at least one does and their count
         fits the entry's arity. `:label` is the menu label, plus \" N of M\"
         when N < M."
  [registry ids subjects]
  (let [total (count subjects)]
    (mapv (fn [id]
            (let [entry (get registry id)
                  tests (map subject-tests (:target-if entry))
                  qualifying (filterv (fn [s] (every? #(% s) tests)) subjects)
                  n (count qualifying)]
              {:id id
               :label (count-label (menu-label entry) n total)
               :subjects qualifying
               :show? (and (some? entry)
                           (pos? n)
                           (or (= :many (:arity entry)) (= 1 n)))}))
      ids)))

(defn delete-prompt
  "The Batch Bar's Delete confirmation for `documents` Source Documents
   holding `cards` cards in all
   (plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D12).
   Pre : `documents` ≥ 1, `cards` ≥ 0.
   Post: \"Delete 5 documents and their 312 cards? You can undo for \" and the
   length of the window."
  [documents cards]
  (let [one? (= 1 documents)]
    (str "Delete " documents (if one? " document" " documents")
         (when (pos? cards)
           (str (if one? " and its " " and their ") cards (if (= 1 cards) " card" " cards")))
         "? You can undo for " undo-window/label ".")))

(defn shared-input-value
  "The value a :menu-input field opens with for `target`: the subjects'
   `value-key` when every subject holds the same one, else nil. Set priority…
   on topics of different priorities opens empty, so no topic's number
   passes for all of them.
   Post: nil for no subjects."
  [target value-key]
  (let [values (into #{} (map #(get % value-key)) (:subjects target))]
    (when (= 1 (count values)) (first values))))

(defn wire-payload
  "The part of `target` a :queue command may send to the server.
   Post: `target` without `:surface`."
  [target]
  (dissoc target :surface))

(def menu-input-types #{:text :number :confirm})

(defn validate-entry
  "Violation strings for one registry entry's target keys; empty = valid."
  [id {:keys [target arity target-if enable-if menu menu-input] :as entry}]
  (let [declares? (some #(contains? entry %)
                    [:arity :target-if :enable-if :menu :menu-input :menu-label])]
    (concat
      (when (and declares? (nil? target))
        [(str id " has target keys but no :target")])
      (when (and (some? target) (not (target-kinds target)))
        [(str id " has unknown :target " target)])
      (when (and (some? arity) (not (arities arity)))
        [(str id " has unknown :arity " arity)])
      (for [k (concat target-if enable-if)
            :when (not (contains? subject-tests k))]
        (str id " names unknown subject test " k))
      (for [k enable-if
            :when (not (contains? enable-reasons k))]
        (str id " :enable-if " k " has no reason in enable-reasons"))
      (when (and (some? target)
                 (not (and (vector? menu) (= 2 (count menu)) (every? number? menu))))
        [(str id " has :target but no [group rank] :menu")])
      (when (and (some? menu-input) (not (menu-input-types (:type menu-input))))
        [(str id " has unknown :menu-input type " (:type menu-input))]))))
