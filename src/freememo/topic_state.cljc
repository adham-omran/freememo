(ns freememo.topic-state
  "TopicPage's data-resolution and reactive view-state, factored into their own
   namespace so each piece compiles to a separate JVM method. Electric compiles
   every e/defn to one method (64KB bytecode cap) and inlines same-namespace
   e/defn calls; keeping these three providers cross-namespace stops TopicPage's
   method from overflowing (mirrors freememo.document-body).

   The three providers each return a map keyed by DocumentBody's prop names, so
   TopicPage composes them with a single merge — no prop-map literal of its own:
     ResolveTopic         — server-resolved topic facts + caller passthrough
     DocumentLayoutState  — content/card split + PDF pane layout (client)
     DocumentViewState    — current page, navigation, content, biblio toggle (client)"
  (:require
   [hyperfiddle.electric3 :as e]
   [freememo.viewport :as viewport]
   [freememo.bibliography-form :as bibform]
   [freememo.page-merge :as page-merge]
   [freememo.merged-window :as merged-window]
   [freememo.learn-resume :as resume]
   #?(:clj [freememo.merged-window-db :as merged-db])
   [freememo.focus-reader :as focus-reader]
   [freememo.rich-text-editor :as editor]
   [clojure.string :as str]
   [freememo.topic-kinds :as topic-kinds]
   [freememo.util :as util]
   [freememo.source-line :as source-line]
   #?(:clj [taoensso.telemere :as tel])
   #?(:clj [freememo.user-state :as us])
   #?(:clj [freememo.settings :as settings])
   #?(:clj [freememo.page-ocr :as page])
   #?(:clj [freememo.peer :as peer])
   #?(:clj [freememo.db :as db])))

;; ---------------------------------------------------------------------------
;; Server query helpers (moved verbatim from freememo.topic-page)
;; ---------------------------------------------------------------------------

(defn get-topic-overview*
  "Single round-trip resolving a topic id to everything TopicPage needs.
   Returns nil if topic-id is nil or topic doesn't exist."
  [_refresh topic-id]
  #?(:clj
     (when topic-id
       (when-let [topic (db/get-topic topic-id)]
         (let [kind (:topics/kind topic)
               parent-id (:topics/parent_id topic)
               page-number (:topics/page_number topic)
               root-id (or (db/get-root-topic-id topic-id) topic-id)
               root (when (not= root-id topic-id) (db/get-topic root-id))
               root-kind (:topics/kind (or root topic))
               ;; Score topics ride the PDF viewer machinery: their role='main'
               ;; blob is the sheet-music PDF, so they resolve as their own
               ;; pdf-root. Score-specific UI gates on :is-score? on top.
               pdf-root-id (topic-kinds/pdf-root-id kind topic-id root-kind root-id)
               pdf-root-topic (cond (= kind "pdf") topic
                                    (= kind "score") topic
                                    (and (= kind "page") (= root-kind "pdf")) (or root topic)
                                    :else nil)
               video-row (when (= kind "video") (db/get-topic-video topic-id))
               youtube-row (when (= kind "youtube") (db/get-topic-youtube topic-id))]
           ;; Scalars only — TopicPage destructures this map client-side, so
           ;; every key crosses the wire on each :refresh tick. Content bodies
           ;; are fetched separately: get-topic-content* (gated off for PDFs)
           ;; and content-toolbar-helpers/get-parent-content* (server-side
           ;; at the point of use).
           {:kind kind
            :parent-id parent-id
            :page-number page-number
            :pdf-root-id pdf-root-id
            :is-score? (= kind "score")
            ;; Read-only poem (spec row 3.1). True for kind "poem" only — a
            ;; poem is its own root, never a child of one, so there is no
            ;; root-kind arm here as the PDF page case has.
            :is-poem? (= kind "poem")
            ;; Video: three scalars read once per topic load. duration and
            ;; last-pos come from topic_videos; has-audio? gates the waveform
            ;; strip, which cannot render before ffmpeg has produced the MP3.
            :is-video? (= kind "video")
            :video-duration-ms (:duration_ms video-row)
            :video-last-pos-ms (:last_pos_ms video-row)
            :video-has-audio? (and (some? video-row)
                                (db/topic-file-exists? topic-id "audio"))
            ;; YouTube (plans/youtube-kind.md 6.1): nil for every other kind.
            ;; One small map of scalars, read once per topic load. The player
            ;; reads it at mount; the range and video id never change for a
            ;; topic. :desktop? is decided by the peer that serves the page,
            ;; because the desktop app cannot play an embed (decision D1).
            :youtube (when youtube-row
                       {:video-id (:video_id youtube-row)
                        :start-ms (:start_ms youtube-row)
                        :end-ms (:end_ms youtube-row)
                        :duration-ms (:duration_ms youtube-row)
                        :last-pos-ms (:last_pos_ms youtube-row)
                        :desktop? (peer/desktop?)})
            ;; A file imported from a git forge (§4.4 4.1). `repo_path` is what
            ;; separates it from the older kind='code' topics `kg-code` writes,
            ;; which keep their source in `content` and have no pane to show.
            ;; `code-has-source?` is false for an empty leaf; Generate reads it.
            :is-code? (and (= kind "code") (some? (:topics/repo_path topic)))
            :code-has-source? (and (= kind "code") (some? (:topics/repo_path topic))
                                (db/topic-code-exists? topic-id))
            ;; Live Document: drives the viewer's add-photos affordance,
            ;; empty-state, and (via the version of its file) post-append reload.
            :is-live? (boolean (:topics/is_live pdf-root-topic))
            :pdf-has-file? (boolean (and pdf-root-id (db/topic-file-exists? pdf-root-id)))
            :pdf-page-count (when pdf-root-id (db/count-pages pdf-root-id))
            :pdf-version (when pdf-root-id (db/topic-file-version pdf-root-id))
            :root-topic-id root-id
            :title (:topics/title topic)
            :root-title (or (:topics/title root) (:topics/title topic))
            ;; The line above the body (plans/topic-view-source-line.md).
            ;; Decided here, where the body preview is at hand, so only two
            ;; short strings cross the wire.
            :source-line (source-line/topic-line
                           {:root? (= root-id topic-id)
                            :source-document (:topics/title (or root topic))
                            :title (:topics/title topic)
                            :body-text (:topics/content_preview topic)})
            :status (or (:topics/status topic) "active")})))
     :cljs nil))

(defn get-topic-content*
  "Topic's own content body. Separate from get-topic-overview* so the
   client-destructured overview stays scalar-sized; PDF topics never fetch
   this (their pane content comes from get-page-text*)."
  [_refresh topic-id]
  #?(:clj (when topic-id
            (or (:topics/content (db/get-topic topic-id)) ""))
     :cljs nil))

(defn get-page-info*
  "For a PDF root and 1-indexed page number, returns
     {:topic-id <page-topic-id> :done <int> :total <int> :remaining-tooltip <str>}.
   Re-runs on :refresh and :meta-refresh."
  [_refresh _meta-refresh pdf-root-id page-number]
  #?(:clj
     (when (and pdf-root-id page-number)
       (let [pages (merged-db/page-metadata pdf-root-id)
             remaining (sort (map :topics/page_number
                               (remove #(= "done" (:topics/status %)) pages)))
             current-page (first (filter #(= (:topics/page_number %) page-number) pages))]
         {:topic-id (:topics/id current-page)
          :current-done? (= "done" (:topics/status current-page))
          :done (- (count pages) (count remaining))
          :total (count pages)
          ;; Tooltip built server-side — the client only ever displayed this
          ;; string; shipping the raw page-number vec was wire waste.
          :remaining-tooltip
          (cond
            (empty? remaining) "All pages done!"
            (<= (count remaining) 20)
            (str "Remaining: " (str/join ", " remaining))
            :else
            (str "Remaining: " (str/join ", " (take 20 remaining))
              " ... and " (- (count remaining) 20) " more"))}))
     :cljs nil))

(defn get-page-text*
  "PDF page content (HTML). Wraps freememo.page-ocr/get-page-text."
  [_refresh pdf-root-id page-number]
  #?(:clj (when (and pdf-root-id page-number)
            (page/get-page-text pdf-root-id page-number))
     :cljs nil))

(defn get-merged-document*
  "Read a bounded window after the request's save fence resolves."
  [_refresh user-id request]
  #?(:clj (when (and (:ready? request) (:root-id request) (= user-id (:user-id request)))
            (assoc (merged-db/read-window user-id (:root-id request) (:range request))
              :read-request (merged-window/snapshot-tag request)))
     :cljs nil))

(defn save-merged-document!*
  "Split a merged document back into its page rows.

   Returns `{:success true :written N}` or `{:success false :error msg}`. Bumps
   no invalidation channel: the existing per-page auto-save bumps none either,
   because `:refresh` would re-fetch and re-initialize Quill mid-typing."
  [pdf-root-id merged page-numbers]
  #?(:clj (try
            (let [r (db/save-merged-pages! pdf-root-id merged page-numbers)]
              {:success true :written (:written r)})
            (catch Exception e
              (tel/error! {:id ::save-merged-document :data {:root pdf-root-id}} e)
              {:success false :error (.getMessage e)}))
     :cljs nil))

(defn get-topic-status*
  "Latest status for a topic id. Re-fetches on :meta-refresh."
  [_meta-refresh topic-id]
  #?(:clj (when topic-id (or (:topics/status (db/get-topic topic-id)) "active"))
     :cljs nil))

;; ---------------------------------------------------------------------------
;; Derivations as plain fns
;; ---------------------------------------------------------------------------
;;
;; A reactive `if`, `when`, `or`, `and` or `cond` that switches branch does not
;; emit a CHANGE. It shrinks the old branch and grows the new one in one diff,
;; and that diff travels to everything downstream. An e/Offload whose thunk
;; closes over such a value loses its latched result and has NO value until
;; the thunk returns again. One binding with no value empties the map that
;; TopicPage merges, and DocumentRoot unmounts: the whole viewer is torn down
;; and rebuilt.
;;
;; The Learn session switches topic kind on most Next clicks, so every one of
;; these branches switched there. Measured with a per-frame recorder
;; (playwright/probe-learn-next.mjs): a PDF to text Next unmounted
;; DocumentRoot, and on the text topic it then rebuilt about every 1.3 s.
;;
;; A plain fn call is one reactive node, so its new value is a change. Every
;; derivation below that branches is therefore a plain fn, called from the
;; providers. See plans/learn-next-in-place.md.

(defn topic-facts
  "The overview's derived facts, branching inside a plain fn (see above).

   Pre:  `overview` is get-topic-overview*'s map or nil; `topic-id` is the
         topic in view.
   Post: a map with :kind :pdf-root-id :is-pdf? :is-score? :focus-available?
         :focus-scope-id :has-source-pane? :editor-scope-id :bib-topic-id
         :pdf-root?."
  [overview topic-id]
  (let [kind (:kind overview)
        pdf-root-id (:pdf-root-id overview)
        root-topic-id (:root-topic-id overview)
        is-pdf? (some? pdf-root-id)
        focus-available? (focus-reader/available? kind is-pdf?)
        ;; A source pane sits beside the editor only on these four (§2.2).
        ;; `kind` cannot say it: a kg-code topic is kind "code" with no pane.
        has-source-pane? (boolean (or is-pdf? (:is-video? overview) (:is-code? overview)
                                      (some? (:youtube overview))))]
    {:kind kind :pdf-root-id pdf-root-id :is-pdf? is-pdf?
     :is-score? (boolean (:is-score? overview))
     :focus-available? focus-available?
     :focus-scope-id (when focus-available? (or pdf-root-id topic-id))
     :has-source-pane? has-source-pane?
     ;; The PDF root on a PDF, so that it equals focus-scope-id — the two
     ;; flags exclude each other and must name one document (§1.2).
     :editor-scope-id (when has-source-pane? (or pdf-root-id root-topic-id topic-id))
     ;; Bibliography target: PDF pages own no bibliography (resolve to the
     ;; document root); every other kind (extract/root/web/epub) is its own
     ;; owner. get-topic-citation* resolves the effective source from here.
     :bib-topic-id (if (= kind "page") (or pdf-root-id root-topic-id) topic-id)
     :pdf-root? (and is-pdf? (= kind "pdf"))}))

(defn initial-page-of
  "The page a PDF opens on: URL page anchor > persisted last page > 1 for a
   PDF root; a page topic carries its page number. nil off a PDF.

   CLAMPED, because both sources can name a page the document does not have.
   A hand-typed URL is one. The other is a value the shipped scroll-report
   leak already WROTE to `last_page_<doc>`, which is why clamping happens on
   read and no migration over `settings` exists — a stored 40 on a 5-page
   document heals itself here, on the next open."
  [kind is-pdf? page-number url-page stored-last-page pdf-page-count]
  (when is-pdf?
    (cond
      (= kind "page") page-number
      (= kind "pdf") (page-merge/clamp-page (or url-page stored-last-page 1) pdf-page-count)
      :else 1)))

(defn or-else
  "`x` unless it is nil or false, else `default`. `or` as a plain fn."
  [x default]
  (or x default))

(defn all?
  "Whether every argument is truthy. `and` as a plain fn, returning a boolean."
  [& xs]
  (every? boolean xs))

(defn if-else
  "`then` when `test` is truthy, else `else`. `if` over two values as a plain
   fn, for a choice between values that are both already computed."
  [test then else]
  (if test then else))

(defn effective-content-of
  "The body the editor shows: the whole document in merged mode, the page
   text on a PDF, else the topic's stored content."
  [merged? is-pdf? is-score? merged-html text-result static-content]
  (cond
    merged? merged-html
    (and is-pdf? (not is-score?)) (when (:success text-result) (:text text-result))
    :else static-content))

(defn target-page-of
  "The page a same-document jump asks for, or nil. See DocumentViewState."
  [is-pdf? pdf-root-id nav-target]
  (when (and is-pdf? pdf-root-id nav-target (= (:topic-id nav-target) pdf-root-id))
    (:page nav-target)))

(defn page-topic-id-of
  "The page topic in view on a PDF, else the topic itself. Score topics have
   no page children, so they keep their own id."
  [is-pdf? is-score? page-info topic-id]
  (if (and is-pdf? (not is-score?))
    (or (:topic-id page-info) topic-id)
    topic-id))

(defn reseed!
  "Resets `!a` to `v` when `k` differs from the key `!seen` holds, and records
   `k`. Returns nil.

   The providers' view-state atoms are created ONCE per mount and reseeded
   through this, never rebuilt as `(atom seed)`. A seed re-emits on every
   `:refresh` bump, with an equal value: the editor's auto-save bumps it
   about 1 s after a topic loads. `(atom seed)` then built a new atom, and a
   new atom gives `e/watch` a new flow, which reaches every consumer as a
   shrink and a grow. page-info and text-result close over the current page,
   so their Offloads lost their latched values and DocumentRoot unmounted for
   one frame — the whole viewer rebuilt after each Next onto a new kind.
   Keying on the seed also stops a refresh from resetting state the user
   changed, such as the page they scrolled to.

   `!seen` maps `slot` to the key last seen; an absent slot always seeds.
   One atom's case of util/reset-on-key!, the one reset path."
  [!a !seen slot k v]
  (util/reset-on-key! !seen slot k [[!a v]]))

(defn seed-layout!
  "Reseeds DocumentLayoutState's per-document atoms from `resolved`. One plain
   call, so the provider stays under the JVM method cap."
  [!seen !layout !focus? !editor-hidden? resolved]
  (let [{:keys [pdf-root-id initial-layout focus-scope-id focus-available? initial-focus?
                editor-scope-id has-source-pane? initial-editor-hidden?]} resolved]
    (reseed! !layout !seen :layout [pdf-root-id initial-layout]
      (or-else initial-layout "left-right"))
    (reseed! !focus? !seen :focus [focus-scope-id focus-available? initial-focus?]
      (all? focus-available? initial-focus?))
    (reseed! !editor-hidden? !seen :editor-hidden
      [editor-scope-id has-source-pane? initial-editor-hidden?]
      (all? has-source-pane? initial-editor-hidden?))))

(defn seed-view!
  "Reseeds DocumentViewState's per-topic atoms. See seed-layout!.
   `per-topic` holds [!a v] pairs that go back to `v` when the topic changes:
   panel and modal flags, which hold topic N's state and must not show on
   topic N+1 after a Learn Session Next
   (plans/learn-next-speed/issues/06-reset-per-topic-state.md)."
  [!seen !current-page !total topic-id initial-page pdf-page-count per-topic]
  (reseed! !current-page !seen :current-page [topic-id initial-page] initial-page)
  (reseed! !total !seen :total [topic-id pdf-page-count] (or-else pdf-page-count 0))
  (util/reset-on-key! !seen :per-topic topic-id per-topic))

(defn default-split-pct []
  #?(:cljs (if (< (.-innerHeight js/window) 900) 50 75)
     :clj 75))

;; ---------------------------------------------------------------------------
;; Prop providers — each returns a map keyed by DocumentBody prop names
;; ---------------------------------------------------------------------------

(e/defn ResolveTopic
  "Server-resolved topic facts plus verbatim passthrough of the caller's args.
   Every value is current-page-independent, so it lives in its own method away
   from the view-state that cycles through the client-owned current page.

   Pre:  topic-id is non-nil (TopicPage guards the nil case before calling).
   Post: returns a map keyed by DocumentBody prop names; :initial-layout and
         :initial-top-pct seed DocumentLayoutState; :refresh/:meta-refresh and
         the topic scalars seed DocumentViewState."
  [user-id enc-key topic-id navigate! llm-enabled? queue-ctx url-page]
  (e/client
    (let [refresh (e/server (e/watch (us/get-atom user-id :refresh)))
          meta-refresh (e/server (e/watch (us/get-atom user-id :meta-refresh)))

          ;; Every read below is a blocking JDBC call. A bare e/server runs it on
          ;; the session's reactive thread, so the whole graph stalls for its
          ;; duration; e/Offload moves it to the thread pool. They also run
          ;; concurrently there instead of one after another.
          card-font-size (e/server (e/Offload #(settings/get-card-font-size user-id)))
          scan-dpi (e/server (e/Offload #(settings/get-scan-dpi user-id)))

          overview (e/server (e/Offload #(get-topic-overview* refresh topic-id)))
          ;; Every branch over the overview happens inside this plain fn, so a
          ;; topic switch changes these values in place (see topic-facts).
          facts (topic-facts overview topic-id)
          kind (:kind facts)
          pdf-root-id (:pdf-root-id facts)
          is-pdf? (:is-pdf? facts)
          is-score? (:is-score? facts)
          focus-available? (:focus-available? facts)
          focus-scope-id (:focus-scope-id facts)
          ;; The document's page count, bound once. It bounds `initial-page`
          ;; below and seeds DocumentViewState's `!total`, which bounds every
          ;; later page change — one quantity, named once.
          pdf-page-count (:pdf-page-count overview)
          root-topic-id (:root-topic-id overview)
          has-source-pane? (:has-source-pane? facts)
          editor-scope-id (:editor-scope-id facts)
          ;; Content body fetched separately and gated: PDF panes get their
          ;; text from get-page-text*, so fetching the topic's stored content
          ;; for them was a dead transfer. Score topics ARE pdf-paned but have
          ;; no page children — their editor shows the topic's own content.
          ;; Bundle the body with the topic-id it was fetched for, in ONE server
          ;; value: on a topic switch the pending re-fetch latches the PREVIOUS
          ;; tuple (empty-amb semantics — the value never goes nil; see
          ;; freememo.loading), so a downstream reader can compare the fetched-for
          ;; id against the live topic-id to detect that the shown body is stale.
          ;;
          ;; Every kind gate in this let is the thunk's FIRST act, never a `when`
          ;; around the e/Offload. A `when` around it mounts a new Offload when
          ;; the gate opens, and a new Offload has no value until its thunk
          ;; returns. One binding with no value empties the map TopicPage
          ;; merges, so DocumentRoot unmounts and the whole viewer is rebuilt.
          ;; The Learn session crosses kinds on every Next, and the gate
          ;; outside the thunk tore the viewer down on each PDF/text crossing
          ;; (plans/learn-next-in-place.md). Inside the thunk, e/Offload's latch
          ;; holds the previous value until the new one lands.
          static-content+id (e/server (e/Offload
                                        (fn [] (when (or (not is-pdf?) is-score?)
                                                 [topic-id (get-topic-content* refresh topic-id)]))))
          static-content (get static-content+id 1)
          static-content-topic-id (get static-content+id 0)
          ;; The last-page fetch is skipped when the URL already supplies a page.
          stored-last-page (e/server
                             (e/Offload #(when (and (= kind "pdf") (nil? url-page))
                                           (settings/get-last-page user-id pdf-root-id))))
          initial-page (initial-page-of kind is-pdf? (:page-number overview) url-page
                         stored-last-page pdf-page-count)
          initial-layout (e/server
                           (e/Offload #(when is-pdf?
                                         (or (settings/get-pdf-layout user-id pdf-root-id)
                                             "left-right"))))
          ;; Each supported document stores its own focus-reader preference.
          ;; PDF pages share the PDF root preference.
          initial-focus? (e/server
                           (e/Offload #(boolean
                                         (when focus-scope-id
                                           (settings/get-focus-reader user-id focus-scope-id)))))
          ;; The gate is the thunk's first act, so this binding always has a
          ;; value and never turns pending when the scope appears or goes
          ;; (see the merged-doc note in DocumentViewState).
          initial-editor-hidden? (e/server
                                   (e/Offload #(boolean
                                                 (when editor-scope-id
                                                   (settings/get-editor-hidden user-id editor-scope-id)))))
          initial-top-pct (e/server (e/Offload #(settings/get-card-split user-id)))
          initial-card-table-open? (e/server
                                     (e/Offload #(settings/get-card-table-open user-id)))

          bib-topic-id (:bib-topic-id facts)
          pdf-root? (:pdf-root? facts)
          citation (e/server (e/Offload #(bibform/get-topic-citation* refresh user-id bib-topic-id)))
          ;; A score is its own pdf-root-id, and its done toggle reads this
          ;; too (bibliography_toolbar.cljc, DocumentDoneToggle).
          pdf-status (e/server (e/Offload #(when (or pdf-root? is-score?)
                                             (get-topic-status* meta-refresh pdf-root-id))))
          scanning-pages (e/server (e/watch (us/get-atom user-id :scanning-pages)))
          ocr-errors (e/server (e/watch (us/get-atom user-id :ocr-errors)))]
      {;; caller passthrough
       :user-id user-id :enc-key enc-key :navigate! navigate!
       :llm-enabled? llm-enabled? :queue-ctx queue-ctx
       ;; refresh clocks (also seed DocumentViewState)
       :refresh refresh :meta-refresh meta-refresh
       ;; topic facts
       :overview overview :kind kind :pdf-root-id pdf-root-id :is-pdf? is-pdf?
       :focus-available? focus-available? :focus-scope-id focus-scope-id
       :has-source-pane? has-source-pane? :editor-scope-id editor-scope-id
       :initial-editor-hidden? initial-editor-hidden?
       :is-score? is-score?
       :is-poem? (boolean (:is-poem? overview))
       :is-video? (boolean (:is-video? overview))
       :video-title (:title overview)
       :video-duration-ms (:video-duration-ms overview)
       :video-last-pos-ms (:video-last-pos-ms overview)
       :video-has-audio? (boolean (:video-has-audio? overview))
       :youtube (:youtube overview)
       :is-code? (boolean (:is-code? overview))
       :code-has-source? (boolean (:code-has-source? overview))
       :is-live? (:is-live? overview) :pdf-has-file? (:pdf-has-file? overview)
       :pdf-page-count pdf-page-count :pdf-version (:pdf-version overview) :root-topic-id root-topic-id
       :source-line (:source-line overview)
       :extract-status (:status overview) :static-content static-content
       :static-content-topic-id static-content-topic-id
       :initial-page initial-page :initial-layout initial-layout :initial-focus? initial-focus?
       :initial-top-pct initial-top-pct :initial-card-table-open? initial-card-table-open?
       :bib-topic-id bib-topic-id :pdf-root? pdf-root? :citation citation :pdf-status pdf-status
       ;; settings + server-watched PDF state
       :card-font-size card-font-size :scan-dpi scan-dpi
       :scanning-pages scanning-pages :ocr-errors ocr-errors})))

(e/defn DocumentLayoutState
  "Content↕card-table split and PDF-pane layout — client view-state owned here.
   Seeded from `resolved`'s :initial-layout / :initial-top-pct. Persists the
   split on drag-commit / double-click; layout persistence is handled by
   DocumentBody via the returned :t-layout / :layout-save.

   Pre:  `resolved` carries :user-id, :initial-layout, :initial-top-pct.
   Post: returns the layout/split prop slice for DocumentBody."
  [resolved]
  (e/client
    (let [{:keys [user-id initial-layout initial-focus? focus-available? initial-top-pct
                  initial-card-table-open? has-source-pane? editor-scope-id
                  initial-editor-hidden?]} resolved
          ;; Content↕card-table split (global per-user, persisted). Seeded from
          ;; settings; nil → client default. Manual drag + double-click persist
          ;; via !top-pct-save; layout toggle resets live but does not persist.
          !top-pct (atom (or-else initial-top-pct (default-split-pct)))
          top-pct (e/watch !top-pct)
          !top-pct-save (atom nil)
          top-pct-save (e/watch !top-pct-save)
          [t-top-pct _] (e/Token top-pct-save)
          reset-split! (fn []
                         (let [d (default-split-pct)]
                           (reset! !top-pct d)
                           (reset! !top-pct-save d)))

          ;; Card-table visibility is a global Viewer preference, like the split.
          ;; The setter is the only writer so every command and future visible
          ;; control persist the same state transition.
          !card-table-open? (atom (boolean initial-card-table-open?))
          card-table-open? (e/watch !card-table-open?)
          !card-table-open-save (atom nil)
          card-table-open-save (e/watch !card-table-open-save)
          [t-card-table-open _] (e/Token card-table-open-save)
          set-card-table-open! (fn [open?]
                                 (let [open? (boolean open?)]
                                   (reset! !card-table-open? open?)
                                   (reset! !card-table-open-save open?)))
          toggle-card-table! (fn []
                               (set-card-table-open! (not @!card-table-open?)))

          ;; PDF split layout (persisted per-doc)
          ;; Created once and reseeded per document (see reseed!).
          !layout (atom "left-right")
          !seen (atom {})
          layout (e/watch !layout)
          !layout-save (atom nil)
          layout-save (e/watch !layout-save)
          [t-layout _] (e/Token layout-save)
          ;; Layout toggle — referenced by both the PdfToolbar (above content)
          ;; and the PdfPane region.
          toggle-layout! (fn []
                           (let [new-l (if (= @!layout "left-right")
                                         "top-bottom" "left-right")
                                 new-top-pct (if (= new-l "top-bottom")
                                               80 (default-split-pct))]
                             (reset! !layout new-l)
                             (reset! !layout-save new-l)
                             (reset! !top-pct new-top-pct)))
          ;; The focus reader is available only for the standard text view and
          ;; real PDFs. Its state stays separate from the PDF split layout.
          !focus? (atom false)
          focus? (e/watch !focus?)
          !focus-save (atom nil)
          focus-save (e/watch !focus-save)
          [t-focus _] (e/Token focus-save)
          ;; Hidden editor pane (plans/editor-pane-toggle.md §2.3). Only
          ;; documents with a source pane can hide it, so a stored flag on a
          ;; repo's dir node reads false there and the editor shows.
          !editor-hidden? (atom false)
          editor-hidden? (e/watch !editor-hidden?)
          !editor-hidden-save (atom nil)
          editor-hidden-save (e/watch !editor-hidden-save)
          [t-editor-hidden _] (e/Token editor-hidden-save)
          ;; Focus reader hides the source pane and this hides the editor, so
          ;; on a PDF both on would show nothing. Each setter turns the other
          ;; flag off, and they are the only writers of the two atoms (§2.4).
          ;; Inv: never (and @!focus? @!editor-hidden?).
          set-focus! (fn [v]
                       (let [v (boolean (and focus-available? v))]
                         (when (and v @!editor-hidden?)
                           (reset! !editor-hidden? false)
                           (reset! !editor-hidden-save {:scope-id editor-scope-id
                                                        :hidden? false
                                                        :id (random-uuid)}))
                         (reset! !focus? v)
                         (reset! !focus-save v)))
          set-editor-hidden! (fn [v]
                               (let [v (boolean (and has-source-pane? v))]
                                 (when (and v @!focus?)
                                   (reset! !focus? false)
                                   (reset! !focus-save false))
                                 ;; Before the pane goes, so no card action
                                 ;; reads a Quill range nobody can see (§3.4).
                                 (when v (editor/release-selection!))
                                 (reset! !editor-hidden? v)
                                 ;; The scope and a nonce ride along: the atom
                                 ;; outlives a topic change, and a bare boolean
                                 ;; equal to the last document's would not
                                 ;; re-arm the token, so nothing would save.
                                 (reset! !editor-hidden-save {:scope-id editor-scope-id
                                                              :hidden? v
                                                              :id (random-uuid)})))
          toggle-editor-hidden! (fn [] (set-editor-hidden! (not @!editor-hidden?)))
          !left-pct (atom 50)
          left-pct (e/watch !left-pct)
          !top-split-pct (atom 50)
          top-split-pct (e/watch !top-split-pct)
          ;; Video column's vertical split: the video+waveform stack's share,
          ;; the transcript below takes the rest. Its own atom rather than
          ;; top-split-pct, whose meaning is the PDF pane's share when stacked.
          ;; Session-only, like !left-pct — only top-pct and layout persist.
          !transcript-pct (atom 50)
          transcript-pct (e/watch !transcript-pct)]
      ;; Persist the split on drag-commit / double-click (global per-user).
      (when t-top-pct
        (let [r (e/server (e/Offload #(settings/save-card-split user-id top-pct-save)))]
          (when (some? r)
            (if (:success r) (case r (t-top-pct)) (t-top-pct (:error r))))))
      (when t-card-table-open
        (let [r (e/server (e/Offload #(settings/save-card-table-open
                                        user-id card-table-open-save)))]
          (when (some? r)
            (if (:success r)
              (case r (t-card-table-open))
              (t-card-table-open (:error r))))))
      {;; The reseeds ride in the returned map so that they always run; their
       ;; value is nil.
       ::seeded (seed-layout! !seen !layout !focus? !editor-hidden? resolved)
       :top-pct top-pct :!top-pct !top-pct :!top-pct-save !top-pct-save :reset-split! reset-split!
       :card-table-open? card-table-open? :set-card-table-open! set-card-table-open!
       :toggle-card-table! toggle-card-table!
       :layout layout :layout-save layout-save :t-layout t-layout :toggle-layout! toggle-layout!
       :top-bottom? (= layout "top-bottom")
       :focus? focus? :focus-save focus-save :t-focus t-focus :set-focus! set-focus!
       :editor-hidden? editor-hidden? :editor-hidden-save editor-hidden-save
       :t-editor-hidden t-editor-hidden :toggle-editor-hidden! toggle-editor-hidden!
       :left-pct left-pct :!left-pct !left-pct :top-split-pct top-split-pct :!top-split-pct !top-split-pct
       :transcript-pct transcript-pct :!transcript-pct !transcript-pct})))

(e/defn CardsInHierarchyState
  "Cards in Hierarchy, a global Viewer preference loaded and saved like the
   Card Table setting (plans/supermemo-like-view-of-cards.md D13). Its own
   provider, because one more Offload in ResolveTopic passes the JVM
   method-size limit in the prod build. It never writes the Card Table
   setting, so turning the mode off restores that choice (D2). The toggle returns the new value, so
   its caller can open the Hierarchy Panel when the mode turns on (D18).

   Pre:  `user-id` is the signed-in reader.
   Post: returns {:cards-in-hierarchy? :toggle-cards-in-hierarchy!}."
  [user-id]
  (e/client
    (let [initial-on? (e/server (e/Offload #(settings/get-cards-in-hierarchy user-id)))
          !on? (atom (boolean initial-on?))
          on? (e/watch !on?)
          !save (atom nil)
          save-val (e/watch !save)
          [t-save _] (e/Token save-val)
          toggle! (fn []
                    (let [next-on? (not @!on?)]
                      (reset! !on? next-on?)
                      (reset! !save next-on?)
                      next-on?))]
      (when t-save
        (let [r (e/server (e/Offload #(settings/save-cards-in-hierarchy user-id save-val)))]
          (when (some? r)
            (if (:success r)
              (case r (t-save))
              (t-save (:error r))))))
      {:cards-in-hierarchy? on? :toggle-cards-in-hierarchy! toggle!})))

(e/defn DocumentViewState
  "Current PDF page, same-doc page-jump, effective content, and biblio toggle —
   the client view-state that cycles through the current page (current-page
   feeds the server page-info / page-text fetches).

   Pre:  `resolved` carries :refresh :meta-refresh :is-pdf? :pdf-root-id :kind
         :initial-page :static-content :queue-ctx; `topic-id` is the viewed topic.
   Post: returns the page/content/biblio prop slice for DocumentBody."
  [resolved topic-id focus?]
  (e/client
    (let [{:keys [user-id refresh meta-refresh is-pdf? is-score? pdf-root-id initial-page
                  pdf-page-count static-content static-content-topic-id queue-ctx]} resolved
          ;; Merged reading (plans/merged-page-reading.md). The whole PDF becomes
          ;; one document with a boundary marker per page. Score topics are out:
          ;; they have no page children.
          merged? (all? is-pdf? (not is-score?) focus?)
          ;; Current PDF page (mutated by PdfPane via callback)
          ;; Created once and reseeded per topic (see reseed!).
          !current-page (atom nil)
          !seen (atom {})
          current-page (e/watch !current-page)
          ;; PDF page count — surfaced by PdfViewerComponent via on-total!,
          ;; consumed by PdfToolbar's "of N" + nav-button disabled states.
          ;;
          ;; Seeded from the server count (db/count-pages) rather than 0,
          ;; because focus mode unmounts the viewer and on-total! is then the
          ;; only writer that never runs. Both nav buttons disable on
          ;; `(= total 0)`, so an unseeded atom strands them. The viewer
          ;; overwrites this with its own count as soon as it mounts.
          !total (atom 0)
          total (e/watch !total)
          ;; Last-page persistence. The writer is DocumentBody, not PdfPane:
          ;; focus reader unmounts the pane, and a writer that unmounts stops
          ;; recording the pages the reader turns. This atom and its token live
          ;; in the state that outlives the pane.
          ;;
          ;; It starts nil so a mount writes nothing — only a real page change
          ;; requests a save, which is why `on-page-change!` is the single
          ;; funnel below rather than a watch on current-page.
          !last-page-save (atom nil)
          last-page-save (e/watch !last-page-save)
          [t-last-page _] (e/Token last-page-save)
          ;; The one page-change funnel. PdfPaneFrame binds it for the viewer's
          ;; own scroll and jump events; DocumentToolbars binds it for the
          ;; toolbar's arrows and page field. Both were `(reset! !current-page
          ;; p)` written twice, and neither recorded the page for persistence.
          ;;
          ;; CLAMPED HERE, and here only, because this is the single funnel:
          ;; the toolbar arrows, the page field, the PDF viewer's own scroll and
          ;; the merged editor's scroll report all pass through it. One call
          ;; covers every current caller and every future one, which a check at
          ;; each site would not.
          ;;
          ;; It DEREFS `!total` rather than closing over the `total` signal.
          ;; This fn travels in the prop map that TopicPage merges and passes as
          ;; one argument, so a reactive value captured here would rebuild the
          ;; closure and change that map every time the page count moved — which
          ;; it does at least twice per document, as the server count gives way
          ;; to the viewer's. Reading the atom keeps the fn built once and still
          ;; answers with the current count. `!total` is seeded from the same
          ;; `pdf-page-count` that bounds `initial-page`, so both clamps use one
          ;; quantity.
          on-page-change! (fn [p]
                            (let [p (page-merge/clamp-page p (deref !total))]
                              (resume/remember-page! topic-id p)
                              (reset! !current-page p)
                              (reset! !last-page-save p)))
          ;; Same-doc page-jump channel from HierarchySidePanel. Hierarchy resets
          ;; {:topic-id pdf-root-id :page n} on sibling-page click; we derive
          ;; target-page for PdfPane and clear nav-target one tick later so the
          ;; viewer doesn't snap back if the user navigates manually.
          !nav-target (atom nil)
          nav-target (e/watch !nav-target)
          target-page (target-page-of is-pdf? pdf-root-id nav-target)
          ;; Live page-info — re-derives as user navigates pages. Score topics
          ;; have no page children: skip the fetch, keep the topic's own id.
          ;; Gate inside the thunk, matching merged-doc and text-result below.
          ;; A `when` outside it makes the binding go from NO VALUE to pending
          ;; the first time the gate opens, and a pending value in this map
          ;; annihilates the whole map — see effective-content.
          page-info (e/server
                      (e/Offload #(when (and is-pdf? (not is-score?))
                                    (get-page-info* refresh meta-refresh pdf-root-id current-page))))
          page-topic-id (page-topic-id-of is-pdf? is-score? page-info topic-id)
          ;; Effective content: merged mode -> the current page range; PDF ->
          ;; fetched page text; non-PDF and score -> static (score pages carry
          ;; no per-page text).
          ;;
          ;; The `(e/server …)` form is the OUTERMOST form of each binding. A
          ;; client-sited conditional wrapped around it would site the value on
          ;; the client and materialize the whole result there — measured at
          ;; 155 KB for a search-results frame, and this result is megabytes.
          ;; The two fields are read separately for the same reason: the map is
          ;; never materialized whole.
          ;; The gate lives INSIDE the thunk, and that placement is the whole
          ;; point. `(when merged? (e/Offload …))` transitions this binding from
          ;; NO VALUE to pending the first time the mode turns on, and a pending
          ;; value here makes TopicPage's whole merged prop map pending — so
          ;; DocumentRoot's entire subtree unmounts and rebuilds.
          ;;
          ;; Measured: a focus toggle rebuilt DocumentColumns, ContentColumn and
          ;; EditorPane twice each, destroyed the Quill instance and re-created
          ;; the PDF viewer. A page flip re-runs the sibling `text-result`
          ;; Offload and costs none of that, because e/Offload's latest-wins
          ;; HOLDS the previous value while recomputing — it only goes pending
          ;; when it has no previous value to hold.
          ;;
          ;; Bound unconditionally, the Offload always has a value: nil for
          ;; every PDF outside the mode, which costs no database work because
          ;; the gate is the thunk's first act.
          !continuous-range (atom nil)
          requested-range (merged-window/continuous-range! !continuous-range pdf-root-id current-page total
                            (e/watch merged-window/!viewport-edge))
          !read-request (atom nil)
          read-request (merged-window/read-request! !read-request user-id pdf-root-id requested-range
                         (:save-scope (e/watch editor/!editor-state))
                         (e/watch editor/!dirty-html) (e/watch editor/!saved-edit-id))
          expected-read-request (merged-window/snapshot-tag read-request)
          merged-doc (e/server
                       (e/Offload #(when merged?
                                     (get-merged-document* refresh user-id read-request))))
          merged-view (e/server (select-keys merged-doc [:html :page-numbers :root-id :range :read-request]))
          merged-html (:html merged-view)
          merged-page-numbers (:page-numbers merged-view)
          ;; Gate inside the thunk, for the reason merged-doc above records: a
          ;; `when` outside it makes this binding go from NO VALUE to pending
          ;; when the mode turns OFF, which unmounts DocumentRoot's subtree.
          ;; Leaving the mode cost one rebuild more than entering it until this
          ;; matched.
          text-result (e/server
                        (e/Offload #(when (and is-pdf? (not is-score?) (not merged?))
                                      (get-page-text* refresh pdf-root-id current-page))))
          ;; A plain call, never a reactive `cond`. A `cond` that swaps branches
          ;; emits a shrink of the old branch and a grow of the new one, and that
          ;; ripples UP the DAG. `e/on-unmount` fires on a shrink/grow but not on
          ;; a change, so the ripple reached RichTextEditorComponent and called
          ;; `destroy-editor!` on a focus toggle. `e/Reconcile` around the `cond`
          ;; fixed that toggle, but a Learn session Next from a text topic to a
          ;; PDF still unmounted DocumentBody's whole layout `div` with it in
          ;; place. As a plain call, every switch is a change (see topic-facts).
          effective-content (effective-content-of merged? is-pdf? is-score?
                              merged-html text-result static-content)
          ;; Topic the shown editor body belongs to. Non-PDF/score read the
          ;; static body → carry its fetched-for id, which lags the live topic-id
          ;; through a switch (stale-detectable). Real PDFs read per-page text
          ;; keyed on the page, not the topic; pin this to page-topic-id so the
          ;; editor's staleness check is a no-op there and PDF page-nav keeps its
          ;; in-place update unchanged.
          effective-content-topic-id (if-else (all? is-pdf? (not is-score?))
                                       page-topic-id
                                       static-content-topic-id)
          ;; The identity of the body in the editor — see doc-context. Merged
          ;; mode keeps one document identity across page ranges, so it is the root; every other mode
          ;; holds one topic's body, so it is that topic.
          ;; A plain call for the same reason as effective-content above.
          editor-doc-id (if-else merged? pdf-root-id page-topic-id)
          ;; Score editor state — owned here (the stable client ancestor) so the
          ;; waveform strip, the PDF-toolbar rect button, the rect modal, and
          ;; the score card bar all share one pending-card selection.
          !score-region (atom nil)      ;; {:start-ms N :end-ms N} or nil
          !score-pages (atom {})        ;; {page {:width :height :rects [{:x :y :w :h}]}}
          !score-modal-open? (atom false)
          !score-edit (atom nil)        ;; {:group-id N} while editing a pair
          ;; Video editor state — owned here (the stable client ancestor) so the
          ;; player, the waveform strip, the transcript pane and the extract
          ;; button all address the SAME element and the SAME marked range.
          !video-el (atom nil)          ;; HTMLVideoElement — the single clock
          !video-region (atom nil)      ;; {:start-ms N :end-ms N} or nil
          ;; {:topic-id N :ms N|nil :seeks N} — see doc-context for the contract
          !video-playhead (atom {:topic-id nil :ms nil :seeks 0})
          !show-bib (atom false)
          show-bib? (e/watch !show-bib)
          ;; Document options modal — owned here beside !show-bib, so the modal
          ;; mounts outside the content toolbar (plans/document-options-autosave-sheet.md 1.1).
          !doc-options-open (atom false)
          doc-options-open? (e/watch !doc-options-open)
          ;; Mobile layout: reading-mode? = phone + learn origin (distraction-free
          ;; incremental-reading view). phone? alone drives PdfToolbar's compact
          ;; layout for every PDF on a phone.
          phone? (e/watch viewport/!phone?)
          reading-mode? (all? phone? (= (:origin queue-ctx) :learn))]
      {;; As in DocumentLayoutState: in the map so that they always run.
       ;; The panel flags reset per topic. !video-el and !video-playhead stay:
       ;; the player owns the element, and the playhead carries its own
       ;; :topic-id for consumers to compare.
       ::seeded (seed-view! !seen !current-page !total topic-id initial-page pdf-page-count
                  [[!show-bib false] [!doc-options-open false]
                   [!score-region nil] [!score-pages {}] [!score-modal-open? false]
                   [!score-edit nil] [!video-region nil]])
       :!current-page !current-page :current-page current-page
       :on-page-change! on-page-change!
       :last-page-save last-page-save :t-last-page t-last-page
       :!total !total :total total :!nav-target !nav-target :target-page target-page
       :page-info page-info :page-topic-id page-topic-id :effective-content effective-content
       :effective-content-topic-id effective-content-topic-id
       :merged? merged? :merged-page-numbers merged-page-numbers
       :merged-read-request (:read-request merged-view)
       :merged-expected-read-request expected-read-request
       :merged-range (:range merged-view)
       :merged-root-id (:root-id merged-view)
       :editor-doc-id editor-doc-id
       :!show-bib !show-bib :show-bib? show-bib?
       :!doc-options-open !doc-options-open :doc-options-open? doc-options-open?
       :phone? phone? :reading-mode? reading-mode?
       :!score-region !score-region :!score-pages !score-pages
       :!score-modal-open? !score-modal-open? :!score-edit !score-edit
       :!video-el !video-el :!video-region !video-region
       :!video-playhead !video-playhead})))
