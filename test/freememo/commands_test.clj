(ns freememo.commands-test
  "Guards the command-architecture invariants (README \"Command architecture\"):
   1. The registry is well-formed — ids valid, :views ⊆ known channels,
      :bind collision-free, :class valid.
   2. Single bump authority — no source file outside freememo.commands
      increments an invalidation channel atom by hand."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [freememo.command-bus :as bus]
            [freememo.commands :as commands]
            [freememo.user-state :as user-state]))

(deftest registry-is-valid
  (is (empty? (commands/validate-registry))
    (str "registry violations: " (vec (commands/validate-registry)))))

(deftest every-invalidation-channel-has-a-counter
  (doseq [channel commands/invalidation-channels]
    (testing (str channel)
      (is (instance? clojure.lang.Atom (user-state/get-atom -1 channel))))))

(deftest every-entry-has-label-and-class
  (doseq [[id entry] commands/registry]
    (testing (str id)
      (is (string? (:label entry)) "missing :label")
      (is (#{:mutation :query :nav} (:class entry)) "invalid :class"))))

(deftest anki-review-commands-run-in-the-viewer-and-on-library-cards
  ;; Library Cards serves them too, for Cards in Hierarchy
  ;; (plans/supermemo-like-view-of-cards.md D9).
  (doseq [id [:find-next-marked-card
              :find-next-suspended-card
              :find-next-remarked-card]]
    (let [entry (commands/command id)]
      (is (= :electric (:exec entry)))
      (is (= #{:viewer :library} (:when entry)))
      (is (not (:palette-hidden entry))))))

(deftest article-split-opens-only-in-the-viewer
  (let [entry (commands/command :split-article)]
    (is (= :ui-button (:exec entry)))
    (is (= #{:viewer} (:when entry)))
    (is (not (:palette-hidden entry)))
    (is (empty? (:views entry)))))

;; ── Single bump authority ───────────────────────────────────────────────────

(def ^:private bump-pattern
  ;; A hand-written channel bump: swap! on a user-state atom for one of the
  ;; invalidation channels. Status atoms (:pending-cards, :card-gen-status, …)
  ;; are NOT channels and stay free to swap!.
  (re-pattern
    (str "swap!\\s+\\(us/get-atom\\s+\\S+\\s+:("
      (str/join "|" (map name commands/invalidation-channels))
      ")\\)\\s+inc")))

(defn- clj-sources []
  (->> (file-seq (io/file "src"))
    (filter #(and (.isFile %) (re-find #"\.clj[cs]?$" (.getName %))))))

(deftest single-bump-authority
  (doseq [f (clj-sources)
          :when (not (str/ends-with? (.getPath f) "freememo/commands.cljc"))]
    (testing (.getPath f)
      (is (nil? (re-find bump-pattern (slurp f)))
        "hand-written channel bump — declare :views in freememo.commands and call bump!/bump-channels! instead"))))

;; ── Page-flip chords ────────────────────────────────────────────────────────
;; `effective-bind` and `display-chord` are pure, so the substitution and the
;; two key-name glyphs are testable without a browser. `util/mac-platform?`
;; returns false on the JVM, so these assert the NON-macOS branch — the one
;; that carries the substitution and is therefore the one that can be wrong.

(deftest page-flip-chords-avoid-the-reserved-tab-accelerator
  (testing "off macOS the two page-flip chords take alt, not ctrl"
    ;; ctrl+pg-up / ctrl+pg-down are Chrome's previous-tab and next-tab
    ;; (IsReservedCommandOrKey), so the page never receives them.
    (is (= "alt+pg-up" (commands/effective-bind :prev-page "meta+pg-up")))
    (is (= "alt+pg-down" (commands/effective-bind :next-page "meta+pg-down"))))
  (testing "every other bound command keeps the meta→ctrl substitution"
    (doseq [[id bind] (commands/bindings)
            :when (not (contains? #{:prev-page :next-page :toggle-palette} id))]
      (testing (str id)
        (is (not (str/includes? (commands/effective-bind id bind) "alt+pg"))
          "an unrelated command picked up the page-flip substitution")))))

(deftest display-chord-names-the-page-keys
  (testing "goog's pg-up / pg-down do not reach a label as PG-UP / PG-DOWN"
    (is (= "Alt+PgUp" (commands/display-chord :prev-page)))
    (is (= "Alt+PgDn" (commands/display-chord :next-page))))
  (testing "no bound command renders a raw goog key name"
    (doseq [[id _] (commands/bindings)]
      (testing (str id)
        (is (not (str/includes? (commands/display-chord id) "PG-"))
          "display-chord fell through to its upper-case fallback")))))

;; ── Anki sync chords ────────────────────────────────────────────────────────
;; ⌘⇧X went to Add cloze card… (ADR-0005), so the sync pair moved to Y. The
;; pair keeps its shape: adding ⌥ runs the sync at once.

(deftest anki-sync-chords-take-y
  (testing "Sync with Anki… opens on ⌘⇧Y, and Sync with Anki now on ⌘⇧⌥Y"
    (is (= "meta+shift+y" (:bind (commands/command :anki-sync))))
    (is (= "meta+shift+alt+y" (:bind (commands/command :quick-sync)))))
  (testing "off macOS the pair reads Ctrl+Shift+Y and Ctrl+Shift+Alt+Y"
    (is (= "ctrl+shift+y" (commands/effective-bind :anki-sync "meta+shift+y")))
    (is (= "ctrl+shift+alt+y" (commands/effective-bind :quick-sync "meta+shift+alt+y")))))

;; ── Add cloze card… ─────────────────────────────────────────────────────────
;; ⌘⇧X makes a cloze from the Selected Passage (ADR-0005).

(deftest add-cloze-takes-cmd-shift-x
  (testing "Add cloze card… is a viewer command on ⌘⇧X, with no toolbar button"
    (let [c (commands/command :add-cloze)]
      (is (= "Add cloze card…" (:label c)))
      (is (= "meta+shift+x" (:bind c)))
      (is (= :ui-button (:exec c)))
      (is (= #{:viewer} (:when c)))
      (is (= #{} (:views c)))))
  (testing "off macOS it reads Ctrl+Shift+X"
    (is (= "ctrl+shift+x" (commands/effective-bind :add-cloze "meta+shift+x"))))
  (testing "no other command shares the chord"
    (is (= [:add-cloze] (keep (fn [[id b]] (when (= "meta+shift+x" b) id))
                              (commands/bindings))))))

;; ── Attach image ────────────────────────────────────────────────────────────
;; plans/assistant-enable-attaching-images.md D9: the palette opens the open
;; Reading Assistant composer's file picker, and lists the entry only while the
;; pane is open, which is while the composer publishes its picker.

(deftest attach-image-is-listed-only-while-the-assistant-pane-is-open
  (let [entry (commands/command :attach-assistant-image)]
    (testing "a viewer client command with no chord"
      (is (= "Attach image" (:label entry)))
      (is (= :client (:exec entry)))
      (is (= #{:viewer} (:when entry)))
      (is (nil? (:bind entry)))
      (is (not (:palette-hidden entry)))
      (is (empty? (:views entry)))))
  (testing "the pane is closed: no composer publishes its picker"
    (is (not (bus/available? :attach-assistant-image {:active-tab :viewer}))))
  (testing "the pane is open: the composer publishes its picker"
    (is (bus/available? :attach-assistant-image
          {:active-tab :viewer :open-assistant-image-picker! (fn [] true)})))
  (testing "the open pane on another surface"
    (is (not (bus/available? :attach-assistant-image
               {:active-tab :library :open-assistant-image-picker! (fn [] true)}))))
  (testing "the palette runs the published picker"
    (let [opened (atom 0)
          handler (get @bus/!handlers :attach-assistant-image)]
      (is (some? handler))
      (when handler
        (handler {:open-assistant-image-picker! #(swap! opened inc)} {}))
      (is (= 1 @opened)))))

;; ── Cards in Hierarchy ──────────────────────────────────────────────────────
;; plans/supermemo-like-view-of-cards.md D2, D16, D18: a Viewer client query
;; entry with no chord. The document workspace publishes the toggle. Turning
;; the mode on opens the Hierarchy Panel, and while it is on the workspace
;; publishes no Card Table toggle, so Toggle Card Table View is not listed.

(deftest toggle-cards-in-hierarchy-is-a-viewer-query-with-no-chord
  (let [entry (commands/command :toggle-cards-in-hierarchy)]
    (is (= "Toggle Cards in Hierarchy" (:label entry)))
    (is (= :query (:class entry)))
    (is (= :client (:exec entry)))
    (is (= #{:viewer} (:when entry)))
    (is (nil? (:bind entry)))
    (is (not (:palette-hidden entry)))
    (is (empty? (:views entry))))
  (testing "listed only where the workspace publishes the toggle"
    (is (not (bus/available? :toggle-cards-in-hierarchy {:active-tab :viewer})))
    (is (bus/available? :toggle-cards-in-hierarchy
          {:active-tab :viewer :toggle-cards-in-hierarchy! (fn [] true)}))
    (is (not (bus/available? :toggle-cards-in-hierarchy
               {:active-tab :library :toggle-cards-in-hierarchy! (fn [] true)})))))

(deftest turning-cards-in-hierarchy-on-opens-the-hierarchy-panel
  (let [handler (get @bus/!handlers :toggle-cards-in-hierarchy)
        !shown (atom [])
        ctx (fn [now-on?]
              {:toggle-cards-in-hierarchy! (fn [] now-on?)
               :show-left-pane! #(swap! !shown conj %)})]
    (is (some? handler))
    (testing "on: the panel opens on its Hierarchy tab"
      (handler (ctx true) {})
      (is (= ["hierarchy"] @!shown)))
    (testing "off: the panel keeps the reader's choice"
      (handler (ctx false) {})
      (is (= ["hierarchy"] @!shown)))
    (testing "no panel mounted: the toggle still runs"
      (let [!ran (atom false)]
        (handler {:toggle-cards-in-hierarchy! #(reset! !ran true)} {})
        (is @!ran)))))

(deftest toggle-card-table-view-is-hidden-without-a-published-toggle
  (testing "the workspace publishes no toggle while Cards in Hierarchy is on"
    (is (not (bus/available? :toggle-card-table-view
               {:active-tab :viewer :toggle-card-table! nil}))))
  (testing "mode off: the toggle is published and listed"
    (is (bus/available? :toggle-card-table-view
          {:active-tab :viewer :toggle-card-table! (fn [] nil)}))))
