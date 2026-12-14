(ns freememo.activity-registry
  "What each kind of activity IS: its label, its tier, what its `subject_id`
   means, how its `work_key` is composed, and — for server-owned work — which
   per-user atom carries its live state (plans/activity-monitor.md).

   Requires only `freememo.user-state` (and `freememo.anki-lease`, which itself
   requires only `user-state`), and that is the point. Every server-owned
   owner already publishes its in-flight state as a per-user atom, so reading it
   needs the ATOM, never the owning namespace. Reading `:distilling-docs` here
   costs nothing; requiring `freememo.kg-extract` would pull missionary, the
   OpenRouter client and half the graph subsystem onto the reporter's load path
   and invite cycles. The atom shapes are the contract, and `user_state.clj`
   documents them.

   Entries are DATA, not functions. `state-reader` derives the read from an
   entry's own `:state-key`/`:shape`/`:phase`, so nothing is declared twice and
   `:canceller-key` serves both the cancellability flag and `activity/cancel!`.
   The one thing a data entry cannot express — card generation's three-way
   phase, exam grading's progress pair — is an `:entry->state` fn.

   Server-only on purpose. A reader is a function and cannot cross the wire, and
   a CLJ-only def read from client scope kills the WebSocket at mount rather
   than raising a missing-var error. The panel therefore never sees this map:
   the projection attaches `:label` to each activity as plain data, server-side.

   TIERS name HOW A ROW IS KEPT FRESH, which is the only distinction that
   changes behaviour here. Who drives the work is a consequence, not the axis.

   `:server` work publishes its state as a per-user atom and runs in a missionary
   processor with no client involved, so a tab death cannot touch it. The reporter
   PULLS on a timer.

   `:pushed` work has no server atom to pull from, so whatever drives it reports
   to `activity/report!` itself. Every member of this tier is driven by a mounted
   CLIENT component that holds something the server cannot reach — the file
   being chunk-uploaded.

   An Anki sync is driven by a client component too — only the browser reaches
   AnkiConnect — but it is `:server` tier. Its state is a server-held lease that
   every tab must read (to disable Sync, and to cancel from any tab), so the
   reporter pulls that lease like any other owner's atom. The driver proves it is
   alive by heartbeating the lease; a reader returns `:stale? true` once it stops,
   and the reporter leaves such a row for staleness to interrupt.

   Account export and import are `:server` despite looking like the pushed tier:
   an export streams on a Jetty request thread and an import runs in an
   `e/Offload` thread, and both are server threads no browser owns. Publishing
   membership was all they needed — discovery then opens and closes their rows
   and the reporter keeps them alive, where a pushed-tier version would have
   needed a watchdog thread each just to prove itself alive.

   This is also why no `:uploading-videos` mirror exists: that atom was declared
   for a pull the pushed tier does not need, and a mirror would be a second copy
   of state the row already holds.

   A reader returning nil means this process does not know the work. The reporter
   closes it only when this process observed the same row as live. A row owned by
   another process remains untouched and becomes interrupted if its owner stops
   reporting."
  (:require
   [clojure.string :as str]
   [freememo.anki-lease :as lease]
   [freememo.anki-subtree-request :as subtree]
   [freememo.user-state :as us]))

;; ---------------------------------------------------------------------------
;; Work-key encodings. A work_key is a string because one column has to carry
;; five different owner keys; each type owns BOTH directions of its own
;; encoding, so the composing side and the reading side cannot drift apart.
;; ---------------------------------------------------------------------------

(defn- id->key [id] (str id))
(defn- key->id [work-key] (parse-long work-key))

(defn- doc-page->key
  "A page scan is identified by (document, page): one document has many pages
   scanning independently, and `:scanning-pages` holds the pair itself."
  [doc page]
  (str doc "/" page))

(defn- key->doc-page [work-key]
  (let [[doc page] (str/split work-key #"/")]
    (when (and doc page)
      (let [d (parse-long doc) p (parse-long page)]
        (when (and d p) [d p])))))

;; ---------------------------------------------------------------------------
;; Deriving a reader from a declarative entry
;; ---------------------------------------------------------------------------

(defn- cancellable?
  "Whether this owner currently holds a cancel fn for `owner-key`.

   Read per tick rather than declared statically because it is genuinely
   momentary: the fn is stored when the task is submitted and dissoc'd the
   instant it settles."
  [uid canceller-key owner-key]
  (boolean (and canceller-key (contains? @(us/get-atom uid canceller-key) owner-key))))

(defn- state-reader
  "Build an entry's reader from its own declared fields. Returns nil for a
   pushed-tier entry, which has no `:state-key` and is kept fresh by its driver.

   Post: `(reader uid work-key)` is nil when the owner has forgotten this work,
         else a map carrying at least `:phase`."
  [{:keys [state-key phase canceller-key cancelled-key key-fn entry->state
           unrecoverable?]}]
  (when state-key
    (let [key-fn (or key-fn key->id)]
      (fn [uid work-key]
        (when-some [owner-key (key-fn work-key)]
          (let [state @(us/get-atom uid state-key)]
            ;; `contains?` reads membership for a set and key-presence for a map,
            ;; so both shapes answer "is this work in flight" the same way.
            ;;
            ;; `:cancelled-key` subtracts from that, and every cooperatively
            ;; cancellable owner needs it. Their membership OUTLIVES the work:
            ;; neither a page scan's OCR request nor a card generation's model
            ;; call can be aborted, so the atom still names the work while the
            ;; request drains. Without this subtraction, terminating the row as
            ;; cancelled leaves live-looking membership behind and discovery
            ;; opens a SECOND row — which is what users saw for both types.
            (when (and (contains? state owner-key)
                    (not (and cancelled-key
                           (contains? @(us/get-atom uid cancelled-key) owner-key))))
              (let [base {:cancellable (cancellable? uid canceller-key owner-key)
                          :unrecoverable (boolean unrecoverable?)}]
                (if entry->state
                  (when-some [extra (entry->state (get state owner-key))]
                    (merge base extra))
                  (assoc base :phase phase))))))))))

;; ---------------------------------------------------------------------------
;; The registry
;; ---------------------------------------------------------------------------

(defn record-error!
  "Keep `error` as the outcome of the run of `type` on `owner-key`, for the
   reporter to read once the owner drops the work from its in-flight set.

   Pre : `error` is a string or a result map (see `activity/error-kind`). The
         owner calls this BEFORE it drops the work from its atom, else the
         reporter closes the row as a success.
   Post: `work-error` returns `error` for this run until `clear-run!`."
  [uid type owner-key error]
  (let [text (if (map? error) (:error error) error)
        ;; A blank error would close the row as a failure with no words.
        error (if (and (not (instance? Throwable error)) (str/blank? (str text)))
                (if (map? error) (assoc error :error "The run failed.") "The run failed.")
                error)]
    (swap! (us/get-atom uid :run-errors) assoc [type (str owner-key)] error))
  nil)

(defn record-summary!
  "Keep `summary`, a count line, as what the run of `type` on `owner-key` did.
   Counts only. A failed part of a run goes to `activity/record-failure!`.
   Same ordering rule as `record-error!`."
  [uid type owner-key summary]
  (swap! (us/get-atom uid :run-summaries) assoc [type (str owner-key)] summary)
  nil)

(defn clear-run!
  "Forget the error and the summary of the last run of `type` on `owner-key`.
   Owners call it when they start a new run of the same work."
  [uid type owner-key]
  (swap! (us/get-atom uid :run-errors) dissoc [type (str owner-key)])
  (swap! (us/get-atom uid :run-summaries) dissoc [type (str owner-key)])
  nil)

(defn- run-error-fn [type]
  (fn [uid work-key] (get @(us/get-atom uid :run-errors) [type work-key])))

(defn- run-summary-fn [type]
  (fn [uid work-key] (get @(us/get-atom uid :run-summaries) [type work-key])))

(defn- topic-retry
  "A `:retry-fn` for a run keyed by one topic id: `command` with `{:topic-id id}`."
  [command]
  (fn [work-key]
    (when-some [id (key->id work-key)]
      {:command command :payload {:topic-id id}})))

(def ^:private entries
  "One entry per activity type.

   :label       human name, attached to each activity by the projection
   :tier        :server (reporter pulls) | :pushed (its driver reports)
   :subject     what `activities.subject_id` holds — :topic or :none. Declared
                once here rather than as a per-row column, so a type cannot
                disagree with itself between rows.
   :work-key    composes the work_key; callers MUST use it rather than build the
                string, so the composing and parsing sides stay in step
   :state-key   server tier — the per-user atom carrying live state
   :phase       the phase to report, for entries with one fixed phase
   :entry->state  reads the phase, progress, or outcome from an owner entry
   :retain-outcome?  the reporter saves terminal entries before removing them
   :key-fn      work_key -> the key the owner's atom uses (default: parse-long)
   :canceller-key  the per-user atom of missionary cancel fns, when the owner
                has one. Holds cancel FUNCTIONS — not to be confused with
                :cancelled-key, which is why neither is called :cancel-key
   :cancelled-key  the per-user set of work the user abandoned, for an owner
                whose request cannot be aborted and whose membership therefore
                outlives the work. Read as NOT in flight, so a cancelled run is
                not re-discovered as a second activity while it drains.

                Known window, accepted: both owners CLEAR this set when new work
                for the same key is enqueued, so cancelling and then immediately
                re-running the same page lets the still-draining first request
                save after all. The user asked for that content twice in a row,
                so the outcome is an extra result rather than a wrong one, and
                closing it would mean identifying runs individually in a set
                whose whole granularity is per-key
   :unrecoverable?  SERVER TIER ONLY — leaving mid-run strands state the user
                cannot recover. Read by `state-reader`, so a pushed-tier entry
                declaring it would be config nothing reads: those drivers pass
                the flag to `ActivityMirror` themselves, being the only thing
                that knows the moment it becomes true.
   :progress-unit  :count | :bytes — how the panel should READ done/total. A
                unit column would be per row, and a type's unit cannot vary by
                run; without it the panel prints an upload's byte counts raw.
   :phase-with-progress?  the panel's live line shows the phase AND the
                proportion, for a type whose phase names the item in flight
                (an Import Batch's `File k of n: name`). Otherwise the
                proportion alone stands for the phase."
  {:comprehension
   {:label "Comprehension cycle"
    :tier :server :subject :none
    :work-key (fn [operation id] (str (name operation) "/" id))
    ;; The owner publishes each run's current stage, so the row names it.
    :state-key :comprehension-work :entry->state (fn [{:keys [phase]}] {:phase phase})
    :key-fn (fn [work-key]
              (let [[operation id] (str/split work-key #"/")]
                (when (and (#{"generate" "grade" "ocr" "extract" "reassess"} operation)
                        (some-> id parse-long))
                  [(keyword operation) (parse-long id)])))
    :owner-key->args identity
    :error-fn (fn [uid work-key]
                (let [[operation id] (str/split work-key #"/")]
                  (get @(us/get-atom uid :comprehension-errors)
                    [(keyword operation) (some-> id parse-long)])))}

   :card-gen
   {:label "Generating cards"
    :tier :server :subject :topic :work-key id->key
    :state-key :card-gen-status
    :canceller-key :card-gen-cancellers :cancelled-key :card-gen-cancelled
    ;; The owner retains errors after its pending count reaches zero.
    ;; The whole result map when the owner kept one, so a credit refusal keeps
    ;; its kind. The status text is the fallback.
    :error-fn (fn [uid work-key]
                (or (get @(us/get-atom uid :run-errors) [:card-gen work-key])
                    (:error (get @(us/get-atom uid :card-gen-status) (key->id work-key)))))
    ;; Counts only (plans/remove-toasts.md 2.4.2). The owner records it before
    ;; the pending count reaches zero.
    :summary-fn (run-summary-fn :card-gen)
    ;; `:card-gen-status` is keyed by TOPIC and aggregates that topic's runs into
    ;; one `:pending` count, so one activity per topic is the granularity the
    ;; owner already chose. `:pending` counts work OUTSTANDING, not work done,
    ;; and no total is ever known — so this reports no proportion. Rendering
    ;; `:pending` as `done` would make the bar run backwards.
    ;;
    ;; Cancellable while ANY work is outstanding, the running one included. This
    ;; withheld Cancel from a run with nothing queued behind it, reasoning that
    ;; an in-flight LLM call has already committed its credits so the button
    ;; would do nothing. That reasoning was incomplete: the call cannot be
    ;; recalled, but the CARDS can be left uninserted, and not receiving cards
    ;; you asked to abandon is the part still available.
    ;; Each generation attempt checks its own guard at the card insert.
    ;; The topic marker only hides canceled work from discovery.
    ;;
    ;; The phase carries the outstanding count, because this entry AGGREGATES.
    ;; Three generations on one page are one row, and without the count three
    ;; runs and one read identically — which is exactly what a user who ran
    ;; three and saw one activity reported.
    :entry->state (fn [{:keys [active-id active-count pending]}]
                    (let [pending (or pending 0)
                          queued (- pending (or active-count (if active-id 1 0)))]
                      (cond
                        (some? active-id)
                        {:phase (if (pos? queued)
                                  (str "generating, " queued " queued")
                                  "generating")
                         :cancellable true}

                        (pos? pending)
                        {:phase (if (> pending 1) (str pending " queued") "queued")
                         :cancellable true}

                        ;; Entry left behind with nothing outstanding: the owner
                        ;; is done with it even though it has not cleared the key.
                        :else nil)))}

   :page-ocr
   {:label "Scanning page"
    :tier :server :subject :topic :work-key doc-page->key
    :state-key :scanning-pages :phase "scanning"
    ;; The owner key is already the (doc page) pair `work-key` takes, so it needs
    ;; no wrapping — and `doc` is the subject, being the topic the viewer opens.
    :key-fn key->doc-page :owner-key->args identity
    :canceller-key :scan-cancellers :cancelled-key :scan-cancelled
    :error-fn (fn [uid work-key]
                (get @(us/get-atom uid :ocr-errors) (key->doc-page work-key)))}

   :transcribe
   {:label "Transcribing"
    :tier :server :subject :topic :work-key id->key
    :state-key :transcribing-topics :phase "transcribing"
    :error-fn (run-error-fn :transcribe)
    :retry-fn (topic-retry :transcribe)}

   ;; A NeoReader sync of one document (freememo.neoreader, driven by
   ;; `api/neoreader-sync-handler` on a request thread). SERVER tier: the member
   ;; is the document's topic id, so one document has one row at a time. The
   ;; owner writes the error or the summary BEFORE membership drops, which is
   ;; what lets the reporter close the row as failed or as a success that says
   ;; what it did (plans/remove-toasts.md 2.4.4).
   :neoreader-sync
   {:label "Syncing with NeoReader"
    :tier :server :subject :topic :work-key id->key
    :state-key :neoreader-syncs :phase "syncing"
    :error-fn (fn [uid work-key]
                (get @(us/get-atom uid :neoreader-sync-errors) (key->id work-key)))
    :summary-fn (fn [uid work-key]
                  (get @(us/get-atom uid :neoreader-sync-results) (key->id work-key)))}

   :video-process
   {:label "Processing video"
    :tier :server :subject :topic :work-key id->key
    :state-key :processing-videos :phase "processing"
    ;; `start-processing!` records the error before it drops membership, so the
    ;; entry is there when the reporter sees the run end. A skipped
    ;; transcription is a success and records nothing.
    :error-fn (fn [uid work-key]
                (get @(us/get-atom uid :video-process-errors) (key->id work-key)))}

   ;; A Google Doc Pull (freememo.google-docs, plans/google-docs-pull.md).
   ;; SERVER tier: it runs on an e/Offload thread no browser owns. The member
   ;; is the `gdoc` root, so one Doc has one row at a time. The export cannot be
   ;; interrupted (clj-http), and nothing is worth cancelling in a fetch this
   ;; short, so no canceller is declared.
   :gdoc-pull
   {:label "Pulling Google Doc"
    :tier :server :subject :topic :work-key id->key
    :state-key :pulling-gdocs :phase "pulling"
    :error-fn (fn [uid work-key]
                (get @(us/get-atom uid :gdoc-pull-errors) (key->id work-key)))}

   :distill-doc
   {:label "Distilling facts"
    :tier :server :subject :topic :work-key id->key
    :state-key :distilling-docs :phase "distilling"
    :canceller-key :distill-cancellers
    :error-fn (run-error-fn :distill-doc)
    :summary-fn (run-summary-fn :distill-doc)
    :retry-fn (topic-retry :distill-doc)}

   :distill-repo
   {:label "Distilling code"
    :tier :server :subject :topic :work-key id->key
    :state-key :distilling-repos :phase "distilling"
    :canceller-key :repo-distill-cancellers
    :error-fn (run-error-fn :distill-repo)
    :summary-fn (run-summary-fn :distill-repo)}

   :generate-questions
   {:label "Generating questions"
    :tier :server :subject :topic :work-key id->key
    :state-key :generating-questions :phase "generating"
    :canceller-key :question-cancellers
    :error-fn (run-error-fn :generate-questions)
    :summary-fn (run-summary-fn :generate-questions)
    :retry-fn (topic-retry :generate-questions)}

   :exam-form-generation
   {:label "Generating exam form"
    :tier :server :subject :none :work-key identity
    :state-key :exam-form-generations :phase "generating"
    :key-fn identity
    :canceller-key :exam-form-generation-cancellers
    :cancelled-key :exam-form-generation-cancelled
    :error-fn (fn [uid work-key]
                (get @(us/get-atom uid :exam-form-generation-errors) work-key))}

   :exam-grade
   {:label "Grading exam"
    :tier :server
    ;; A sitting is not a topic, and the popover has nowhere useful to send a
    ;; user mid-grade — the session page is what they are already looking at.
    :subject :none :work-key id->key
    :state-key :exam-grading
    ;; Determinate: `grade-exam-session!` publishes [graded total] precisely so a
    ;; progress line can render, and one LLM call per answer makes the total
    ;; known before the first call.
    :progress-unit :count
    :entry->state (fn [[graded total]] {:phase "grading" :done graded :total total})}

   ;; ── Pushed tier: no :state-key, because no server atom describes these. ──
   ;; Client-component drivers: the browser holds the file or the AnkiConnect
   ;; connection, so it is the only thing that knows the progress.
   :video-upload
   {:label "Uploading video"
    :tier :pushed
    ;; No topic until the upload lands; the row gets a subject_id then.
    :subject :topic
    ;; The upload RUN id, minted per transfer. Not a chunked-upload session id:
    ;; one run may cover several files and so several sessions.
    :work-key identity
    :progress-unit :bytes}

   ;; The two chunked STAGING uploads. Their subject is :none, unlike a video's:
   ;; the transfer only stages bytes, and the topic does not exist until the user
   ;; confirms the import afterwards.
   :archive-upload
   {:label "Uploading archive"
    :tier :pushed :subject :none :work-key identity
    :progress-unit :bytes}

   :epub-upload
   {:label "Uploading EPUB"
    :tier :pushed :subject :none :work-key identity
    :progress-unit :bytes}

   ;; An Import Batch (plans/add-ability-to-upload-multiple-files.md, D10): one
   ;; row per batch, keyed by the run id minted when the reader confirms it.
   ;; Pushed, because the browser holds the files and drives the uploads. No
   ;; subject: a batch makes several topics. The phase names the file in
   ;; flight, and done/total are that file's bytes, so the row reports while
   ;; bytes move. Its Cancel comes from the driving tab's canceller, which
   ;; stops the batch before its next file.
   :import-batch
   {:label "Importing files"
    :tier :pushed :subject :none :work-key identity
    :progress-unit :bytes
    :phase-with-progress? true}

   :split-chapters
   {:label "Creating chapter schedules"
    :tier :pushed :subject :none :work-key identity}

   ;; A failure with no run of its own: a queued command, a menu action, an
   ;; undo (plans/remove-toasts.md A-1). `activity/record-failure!` writes one
   ;; terminated row, so there is no state-key and nothing for the reporter to
   ;; tick. `:subject :topic` because a failure names the topic it is about when
   ;; it has one. The row's `phase` holds the action's name, since the label of
   ;; a type that covers every action cannot.
   :action-failure
   {:label "Action failed"
    :tier :pushed :subject :topic :work-key identity}

   ;; ── Browser-driven, server-held. SERVER tier. ───────────────────────────
   ;; An Anki sync runs in the one tab that holds the AnkiConnect connection,
   ;; but its state is the lease in `:anki-run` (freememo.anki-lease), which
   ;; every tab reads. So the reporter pulls it like any server-owned work, and
   ;; Cancel works from every tab through `activity/cancel!`. Liveness is the
   ;; driver's own heartbeat on the lease: a reading with `:stale? true` means
   ;; the driver stopped proving it is alive, and the reporter leaves that row
   ;; for the staleness rule to interrupt.
   ;;
   ;; One lease per user covers both kinds of run, because both write the same
   ;; Anki collection. A whole-collection run has no subject and nowhere to
   ;; navigate. A branch run (`anki-subtree-request`) holds its root topic as
   ;; the subject, so the row names it and the panel's Open button goes there.
   ;; The lease's key is the work key, "collection" or "branch-<id>", so
   ;; discovery derives both the key and the subject from it.
   :anki-reconcile
   {:label "Syncing with Anki"
    :tier :server :subject :topic :work-key subtree/work-key
    :state-key :anki-run :key-fn identity
    :owner-key->args (fn [k] [(subtree/root-id k)])
    :progress-unit :count
    :canceller-key :anki-run-cancellers
    :entry->state (fn [entry] (lease/reading entry (System/currentTimeMillis)))
    :error-fn (fn [uid work-key]
                (get @(us/get-atom uid :anki-run-errors) work-key))
    ;; The closing text, so the row says what the sync did.
    :summary-fn (fn [uid work-key]
                  (get @(us/get-atom uid :anki-run-results) work-key))}

   ;; ── Account transfer. SERVER tier, not pushed. ─────────────────────────
   ;; An export streams on a Jetty request thread and an import runs in an
   ;; e/Offload thread; both are server threads that outlive no browser. Once
   ;; they publish membership, discovery opens and closes their rows and the
   ;; reporter keeps them alive — so neither needs a driver of its own, and
   ;; neither needs the watchdog thread a pushed-tier version would have.
   ;;
   ;; One at a time per user, so the set holds the constant `"account"` rather
   ;; than an id: a second concurrent export of the same account would double
   ;; the read load for an identical archive.
   :account-export
   {:label "Exporting account"
    :tier :server :subject :none
    ;; Phase-only, and that is a documented property rather than an omission —
    ;; the response cannot declare its size in advance, so no proportion exists
    ;; to report. Nothing declares that here: a row with nil done/total IS
    ;; indeterminate, and a second declaration could disagree with the data.
    :work-key (constantly "account")
    :state-key :exporting-accounts :phase "exporting"
    :key-fn identity :owner-key->args (constantly [])}

   ;; A card export download (freememo.card-export-http). Same shape as the
   ;; account export: it streams on a request thread, one at a time per user.
   :card-export
   {:label "Exporting cards"
    :tier :server :subject :none
    :work-key (constantly "cards")
    :state-key :exporting-cards :phase "exporting"
    :key-fn identity :owner-key->args (constantly [])}

   :account-import
   {:label "Importing account"
    :tier :server :subject :none :work-key (constantly "account")
    :state-key :importing-accounts :phase "importing"
    :key-fn identity :owner-key->args (constantly [])}

   ;; A page fetched by the editor's link Import. SERVER tier for the same
   ;; reason as the two above: it runs on a thread that outlives no browser,
   ;; so discovery opens and closes the row and no driver is needed.
   ;;
   ;; `:subject :none` although the work produces a topic — the topic does not
   ;; exist while the fetch runs, and by the time it does the user has already
   ;; been navigated away. A subject that is null for the row's whole
   ;; life is worse than declaring none.
   ;;
   ;; A run keeps its terminal outcome until the reporter acknowledges it.
   ;; This includes imports that finish before asynchronous discovery runs.
   :url-import
   {:label "Importing page"
    :tier :server :subject :none :work-key identity
    :state-key :url-import-runs :key-fn identity
    :entry->state identity :retain-outcome? true}

   :split-pdf
   {:label "Splitting PDF"
    :tier :server :subject :none :work-key identity
    :state-key :pdf-split-runs :key-fn identity
    :entry->state identity :retain-outcome? true}

   :html-import
   {:label "Importing HTML"
    :tier :server :subject :none :work-key identity
    :state-key :html-import-runs :key-fn identity
    :entry->state identity :retain-outcome? true}

   ;; A git forge import or update. SERVER tier: it runs on an e/Offload thread
   ;; that no browser owns. The member is `host/owner/name`, so one repository
   ;; has one row at a time, and the value is the phase, which moves while the
   ;; row stays open. A staged import is two rows in history — the download, then
   ;; the import — because the picker wait between them is not work.
   ;; `owner-key->args` stays the default: the member IS the work key.
   :repo-import
   {:label "Importing repository"
    :tier :server :subject :none :work-key identity
    :state-key :importing-repos :key-fn identity
    :entry->state (fn [phase] {:phase phase})
    ;; Cooperative: the run reads the mark per archive buffer and per insert
    ;; batch (plans/repo-import-progress.md §1).
    :canceller-key :repo-import-cancellers :cancelled-key :repo-import-cancelled
    ;; Without this a failed download closes as a success (§4.3 3.8).
    :error-fn (fn [uid work-key]
                (get @(us/get-atom uid :repo-import-errors) work-key))
    :summary-fn (run-summary-fn :repo-import)}

   ;; A commit-range walkthrough being grouped (plans/commit-range-walkthrough.md
   ;; §6.5.4). SERVER tier: a future no browser owns runs it. The member is the
   ;; walkthrough id, and the value its phase. Cooperative cancel: the
   ;; canceller marks the walkthrough failed at once, and the thread reads the
   ;; mark before each model call and before its write (§6.5.5).
   :walkthrough-prepare
   {:label "Preparing walkthrough"
    :tier :server :subject :none :work-key id->key
    :state-key :preparing-walkthroughs
    :entry->state (fn [phase] {:phase phase})
    :canceller-key :walkthrough-cancellers :cancelled-key :walkthrough-cancelled
    :error-fn (fn [uid work-key]
                (get @(us/get-atom uid :walkthrough-errors) (key->id work-key)))}})

(def registry
  "`entries`, with each server-tier entry's `:read` derived from its own data."
  (reduce-kv (fn [m t entry]
               (assoc m t (cond-> entry
                            (:state-key entry) (assoc :read (state-reader entry)))))
    {} entries))

(defn activity-type
  "Registry entry for `type`, or nil. `type` may be a keyword or the string the
   `activities.type` column holds."
  [type]
  (get registry (if (keyword? type) type (keyword type))))

(defn retained-run-atom
  "Pre: type is registered. Post: returns its retained import runs, or nil.
   Invariant: only the reporter removes a run after it saves the outcome."
  [type user-id]
  (let [{:keys [state-key retain-outcome?]} (activity-type type)]
    (when retain-outcome? (us/get-atom user-id state-key))))

(defn label
  "Human name for `type`, falling back to the raw type so an unregistered row
   still renders as something rather than blank."
  [type]
  (or (:label (activity-type type)) (name (if (keyword? type) type (keyword type)))))

(defn progress-unit
  "How the panel should read this type's done/total — :count, :bytes, or nil
   when the type reports no proportion."
  [type]
  (:progress-unit (activity-type type)))

(defn phase-with-progress?
  "Whether the panel's live line for this type shows the phase beside the
   proportion, because the phase names the item in flight."
  [type]
  (boolean (:phase-with-progress? (activity-type type))))

;; ---------------------------------------------------------------------------
;; Discovery. The reporter opens and closes server-tier rows itself, reading the
;; owners' atoms — so no owner namespace gains a `start!`/`terminate!` call, and
;; a type that already publishes its in-flight state gets an activity for free.
;; ---------------------------------------------------------------------------

(defn live-work
  "Every piece of `type`'s work currently in flight for `uid`, as
   `[{:work-key :subject-id} …]`.

   Reads the owner's atom directly: its KEYS are the work in flight, which is the
   same fact `read-state` consults one key at a time. `contains?` and `keys` agree
   for both shapes — a set of ids and a map of id -> entry.

   Pre : `type` is a registered server-tier type.
   Post: one entry per in-flight item; empty when the owner has none."
  [type uid]
  (let [{:keys [state-key work-key owner-key->args subject]} (activity-type type)]
    (when state-key
      (let [->args (or owner-key->args vector)
            state @(us/get-atom uid state-key)
            ;; `keys` is nil on a set — a set IS its own key sequence, and these
            ;; owners publish both shapes.
            owner-keys (if (set? state) (seq state) (keys state))]
        (for [owner-key owner-keys
              :let [args (->args owner-key)]]
          {:work-key (apply work-key args)
           ;; The subject is the first argument by construction: a topic id for
           ;; the id-keyed types, the DOCUMENT for a page scan (never the page,
           ;; which is not a topic the viewer can open).
           :subject-id (when (= :topic subject) (first args))})))))

(defn work-error
  "The owner's recorded error for one piece of work, or nil.

   Only the types with an `:error-fn` publish an error where anything else can
   read it. A type without one closes every run as a success, so a
   new type that can fail needs an `:error-fn` here."
  [type uid work-key]
  (when-some [{:keys [error-fn]} (activity-type type)]
    (when error-fn (error-fn uid work-key))))

(defn work-summary
  "The owner's recorded summary of one finished piece of work, or nil.

   What the run did, in words, for the Activity row of a success or a cancel.
   Only the types with a `:summary-fn` publish one; the rest show their last
   done/total, or nothing."
  [type uid work-key]
  (when-some [{:keys [summary-fn]} (activity-type type)]
    (when summary-fn (summary-fn uid work-key))))

(defn work-retry
  "How to run one finished piece of work again, or nil: `{:command kw :payload map}`.

   Only the types with a `:retry-fn` offer it, and only where a command can start
   the same run from the work key alone. The reporter stores it on a failed row,
   so the banner shows Retry (`activity/retry!`)."
  [type work-key]
  (when-some [{:keys [retry-fn]} (activity-type type)]
    (when retry-fn (retry-fn work-key))))

(defn server-tier-types
  "The type strings the reporter is responsible for ticking. Pushed-tier rows are
   excluded because no server atom describes them — their driver reports instead,
   so ticking them here would advance `updated_at` on evidence of nothing."
  []
  (into #{} (keep (fn [[t {:keys [tier read]}]]
                    (when (and (= :server tier) read) (name t))))
    registry))

(defn read-state
  "Live state of one activity, or nil when its owner has forgotten it.

   Pre : `type` is registered and server-tier (violation = caller bug — the
         reporter filters by `server-tier-types`).
   Post: nil, or a map carrying at least `:phase`.
   Invariant: never terminates anything. A nil value proves only that this
         process has no owner state. The reporter must establish local ownership
         before it assigns a terminal outcome."
  [type uid work-key]
  (when-some [read (:read (activity-type type))]
    (read uid work-key)))

(defn owner-cancel-fn
  "The owner's missionary cancel fn for this work, or nil.

   Pulled-tier cancellation needs no owner namespace for the same reason reading
   does not: the fn itself sits in a per-user atom. Nil means not cancellable
   right now — the task already settled, or this type never had a canceller.

   Pre : `type` is registered (violation = caller bug).
   Post: nil, or a 0-arity fn that cancels the task."
  [type uid work-key]
  (when-some [{:keys [canceller-key key-fn]} (activity-type type)]
    (when canceller-key
      (when-some [owner-key ((or key-fn key->id) work-key)]
        (get @(us/get-atom uid canceller-key) owner-key)))))
