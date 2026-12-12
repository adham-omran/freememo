(ns freememo.import-batch-dialog
  "The Import Batch on the Import page: its dialog, its client runner, and the
   root driver that commits each file (ADR-0010,
   plans/add-ability-to-upload-multiple-files.md).

   Its own namespace because `import_modal.cljc` is near the method size limit.

   The state is ONE module-level atom, `!batch`, holding a
   `freememo.import-batch` value. Module level, so the batch outlives the
   dialog and a change of tab. Every change goes through `apply-event!`, which
   applies the pure `step` and then starts the upload of the row that the step
   moved into `:uploading` (`batch/to-upload`). Two writers feed it:

   - the upload, a plain client fn, which reports progress and the reply. Its
     transport is the one the row's registry group takes (`batch/route`): one
     multipart request to `/api/upload-file` (`post-upload!`), or an EPUB
     upload session against `/api/epub/*` (`upload-epub-session!`);
   - the commit, which `batch/commit-for` chooses. A staged upload or an EPUB
     session commits in `ImportBatchRunner`, an `e/defn` at the app root,
     through `web-import/confirm-staged-upload!*` or
     `web-import/confirm-epub-session!*`, the commits the single-file confirm
     calls today. A plain fn cannot call the server, so those commits live in
     Electric, keyed by the row's upload or session id. The text of an HTML or
     Markdown file commits from the client through `/api/upload-paste`
     (`post-paste!`), the path the single-file title review posts to, with the
     suggested title. It sends no `import-run-id`, so the server opens and
     closes its own HTML Activity run, and the batch leaves no run open.

   So the files go one at a time: the next upload starts only after the commit
   of the last one returned. The batch never touches `!staging-upload`, so it
   publishes no per-file Activity row.

   Cancel and the quota stop are events of the pure step: `cancel-batch!`
   applies `{:event :cancel}`, and an upload or commit reply with the code
   `over-quota` stops the batch. Either way the file in flight finishes and no
   further file starts (D8, D9).

   The batch has ONE Activity monitor row (D10), `ImportBatchActivity`, a
   pushed-tier `import-batch` row mirrored from the app root through
   `ActivityMirror`, keyed by the `:run-id` that `start-batch!` mints. Its
   canceller is `cancel-batch!`, so Cancel in the monitor stops the batch from
   any tab of the app. It reads `!activity`, not `!batch`, so a dialog that
   forgets a finished batch cannot unmount the row before it closes. The row is
   unrecoverable while it runs, so the leave warning knows a batch runs: a
   closed browser tab stops it after the file in flight."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.activity-client :as ac]
   [freememo.file-selection :as sel]
   [freememo.import-batch :as batch]
   [freememo.import-types :as itypes]
   #?(:cljs [freememo.chunked-upload :as cu])
   [freememo.modal-shell :as modal]
   [freememo.navigation :as nav]
   [freememo.tooltip :as tooltip]
   [freememo.video-format :refer [format-bytes]]
   #?(:clj [freememo.web-import :as web-import])))

(defonce !batch
  ;; nil, or a `freememo.import-batch` value. Only one batch at a time.
  (atom nil))

(defonce !activity
  ;; nil, or the last started batch's `batch/activity-reading` with its
  ;; `:run-id`. Kept after `discard!`, so the Activity row can still close.
  (atom nil))

(defn- publish-activity!
  "Mirror a started batch into `!activity`. A draft, or no batch, leaves the
   last run's reading in place."
  [_ _ _ b]
  (when-some [run-id (:run-id b)]
    (reset! !activity (assoc (batch/activity-reading b) :run-id run-id))))

(defonce ^:private activity-watch
  (do (add-watch !batch ::activity publish-activity!) :installed))

;; ── Client runner ──────────────────────────────────────────────────

#?(:cljs
   (defn- post-upload!
     "POST `file` to `/api/upload-file`, the multipart upload the single-file
      path uses, through XMLHttpRequest, because `fetch` reports no upload
      progress.

      Post: `on-progress` gets [sent total] while bytes move, then exactly one
            of `on-reply` [http-status body-or-nil] or `on-error` [message]."
     [^js file on-progress on-reply on-error]
     (let [xhr (js/XMLHttpRequest.)
           fd (js/FormData.)]
       (.append fd "file" file)
       (set! (.. xhr -upload -onprogress)
         (fn [^js ev]
           (when (.-lengthComputable ev)
             (on-progress (.-loaded ev) (.-total ev)))))
       (set! (.-onload xhr)
         (fn [_]
           (on-reply (.-status xhr)
             (try (js->clj (js/JSON.parse (.-responseText xhr)) :keywordize-keys true)
                  (catch :default _ nil)))))
       (set! (.-onerror xhr)
         (fn [_] (on-error "The upload stopped. Check the connection and import the file again.")))
       (.open xhr "POST" "/api/upload-file")
       (.send xhr fd)
       nil)))

#?(:cljs
   (defn- upload-epub-session!
     "Chunk-upload the EPUB `file` against `/api/epub`, the transport of
      `import-modal/upload-epub!`.

      Post: `on-progress` gets [sent total] per chunk, then exactly one of
            `on-reply` [finalize-reply] or `on-error` [message code], where
            code is the server's code, such as \"over-quota\", or nil.
            `cu/upload!` has POSTed `abort` before a failure reaches
            `on-error`, so no reservation survives it."
     [^js file on-progress on-reply on-error]
     (-> (cu/upload! {:file file
                      :base "/api/epub"
                      :error-id :epub/upload
                      :init-params {:filename (.-name file)}
                      :finalize-params {}
                      :on-progress on-progress})
       (.then (fn [^js d] (on-reply (js->clj d :keywordize-keys true))))
       (.catch (fn [^js e]
                 (on-error (or (some-> e .-message not-empty)
                             "The upload failed. Import the file again.")
                   (some-> e .-code)))))
     nil))

#?(:cljs
   (defn- post-paste!
     "POST the text commit `params` to `url` (`/api/upload-paste`).

      Post: exactly one of `on-reply` [body-or-nil] or `on-error` [message]."
     [url params on-reply on-error]
     (let [fd (js/FormData.)]
       (doseq [[k v] params] (when (some? v) (.append fd k (str v))))
       (-> (js/fetch url #js {:method "POST" :body fd})
         (.then (fn [^js r] (-> (.json r) (.catch (fn [_] nil)))))
         (.then (fn [^js d] (on-reply (when d (js->clj d :keywordize-keys true)))))
         (.catch (fn [_]
                   (on-error "The import stopped. Check the connection and import the file again.")))))
     nil))

(declare apply-event!)

#?(:cljs
   (defn- start-upload-of!
     "Start the transfer of the row that `old` → `new` moved into `:uploading`,
      if any, through the transport of its registry group. Exactly one caller
      per step, so a row uploads once."
     [old new]
     (when-some [id (batch/to-upload old new)]
       (let [row (first (filter #(= id (:id %)) (:entries new)))
             progress! (fn [sent total]
                         (apply-event! {:event :progress :id id :sent sent :total total}))
             error! (fn
                     ([message] (apply-event! {:event :error :id id :error message}))
                     ([message code]
                      (apply-event! (cond-> {:event :error :id id :error message}
                                      code (assoc :code code)))))]
         (if-some [file (:file row)]
           (case (:transport (batch/route (:kind row)))
             :epub-session
             (upload-epub-session! file progress!
               (fn [reply] (apply-event! (batch/session-reply->event id reply)))
               error!)

             :multipart
             (post-upload! file progress!
               (fn [status reply] (apply-event! (batch/upload-reply->event id status reply)))
               error!)

             (error! "FreeMemo cannot import this file in a batch."))
           (error! "The file is no longer available."))))))

#?(:cljs
   (defn- start-commit-of!
     "Post the client commit of the row that `old` → `new` moved into
      `:staged`, if it has one (the text of an HTML or Markdown file).
      Exactly one caller per step, so a row commits once."
     [old new]
     (when-some [{:keys [id commit]} (batch/to-commit-on-client old new)]
       (post-paste! (:url commit) (:params commit)
         (fn [reply] (apply-event! (batch/paste-reply->event id reply)))
         (fn [message] (apply-event! {:event :error :id id :error message}))))))

#?(:cljs
   (defn- dispatch!
     "Start whatever the step `old` → `new` made due: an upload, or a client
      commit."
     [old new]
     (start-commit-of! old new)
     (start-upload-of! old new)))

(defn apply-event!
  "Apply one batch event, then start whatever upload it made due."
  [ev]
  #?(:cljs (let [[old new] (swap-vals! !batch (fn [b] (when b (batch/step b ev))))]
             (dispatch! old new)
             nil)
     :clj (do ev nil)))

(defn open-draft!
  "Make a draft batch of the `:batch` plan of `batch/plan-drop` (its accepted
   files, its excluded rows and its duplicates) unless a batch is running.
   Post: true when the draft is in `!batch`, false when a batch runs."
  [plan]
  (if (batch/running? @!batch)
    false
    (do (reset! !batch (batch/new-batch (:entries plan) plan)) true)))

(defn pick-files!
  "The Import dialog's file picker took the browser FileList `file-list`
   (or nil), through its OS dialog or a drop (D12). One file goes to
   `on-single`, the dialog's single-file path, as before. Several open a
   draft, and `open-batch!` shows it.
   Post: nil when it did one of those or nothing, else the message that says
         why nothing imports (`batch/plan-pick`)."
  [file-list ceilings on-single open-batch!]
  (let [files #?(:cljs (vec (array-seq (or file-list #js [])))
                 :clj (vec file-list))
        plan (batch/plan-pick (mapv sel/file->entry files) ceilings)]
    (case (:action plan)
      :single (do (on-single (:file (:entry plan))) nil)
      :batch (if (open-draft! plan)
               (do (open-batch!) nil)
               batch/running-message)
      :message (:message plan)
      nil)))

(defn draft?
  "Whether `!batch` holds a draft, which takes more files."
  []
  (= :draft (:phase @!batch)))

(defn add-files!
  "Merge the selection `entries` into the draft under the planner's rules
   (`batch/add-files`). The draft's `:notice` says what it left out."
  [entries ceilings]
  (swap! !batch (fn [b] (when b (batch/add-files b ceilings entries))))
  nil)

(defn start-batch!
  "The reader confirmed the draft: start it under a new run id, the work key
   of its Activity row, and upload its first file."
  []
  #?(:cljs (let [run-id (str (random-uuid))
                 [old new] (swap-vals! !batch
                             (fn [b]
                               (when b
                                 (let [s (batch/start b)]
                                   (cond-> s (batch/running? s) (assoc :run-id run-id))))))]
             (dispatch! old new)
             nil)
     :clj nil))

(defn cancel-batch!
  "Stop the running batch before its next file (D9). The file in flight
   finishes, the files already imported stay, and every row that did not run
   reads Not imported. The dialog's Cancel and the Activity row's Cancel both
   call this."
  []
  (apply-event! {:event :cancel}))

(defn discard!
  "Forget a draft or a finished batch. A running batch is never dropped."
  []
  (swap! !batch (fn [b] (when (batch/running? b) b)))
  nil)

(defn remove-row! [id] (swap! !batch batch/remove-entry id) nil)

(defn set-image-mode!
  "The draft's one EPUB image choice. A running batch keeps its own."
  [mode]
  (swap! !batch (fn [b] (when b (batch/set-image-mode b mode))))
  nil)

(defn commit-result!
  "The commit of the staged row `id` returned `result`."
  [id upload-id result]
  (apply-event! {:event :committed :id id :upload-id upload-id :result result}))

(defn row-key
  "The key of a `[index row]` pair: the row's file identity, so a removal moves
   rows rather than rewriting them."
  [pair]
  (:id (second pair)))

;; ── Root driver ────────────────────────────────────────────────────

(defn commit-on-server!*
  "Run the server commit `c` (`batch/commit-for`) for `user-id`.

   Post: {:ok true :topic-id N} or {:ok false :error S}, as the two commits
         return them."
  [user-id c]
  #?(:clj (let [{:keys [commit upload-id session-id image-mode]} c]
            (case commit
              :epub-session (web-import/confirm-epub-session!* user-id session-id image-mode)
              :staged-upload (web-import/confirm-staged-upload!* user-id upload-id image-mode)
              {:ok false :error (str "FreeMemo cannot commit " (pr-str c) ".")}))
     :cljs (do user-id c nil)))

(e/defn ImportBatchRunner
  "Commit each staged row of the batch whose commit runs on the server (a
   staged upload, or an EPUB session with the batch's image choice). Mounted at
   the APP ROOT, beside `StagingUploadActivity`, so the batch goes on when the
   dialog closes or the tab changes.

   One frame per such row, keyed by its upload or session id. The Offload's
   subject is that row's commit, which its own write does not change, and the client reads it
   through `(peek (e/as-vec …))`, so the empty first value reads as nil. A
   replayed result is harmless: `step` takes a commit result only from a row
   that is still staged with that upload id."
  [user-id]
  (e/client
    (let [b (e/watch !batch)]
      (e/for-by :upload-id [{:keys [id upload-id commit]} (batch/server-commits b)]
        (let [r (peek (e/as-vec
                        (e/server
                          (e/Offload #(commit-on-server!* user-id commit)))))]
          (when (some? r)
            (commit-result! id upload-id r)))))))

;; ── Activity monitor row ───────────────────────────────────────────

(e/defn ImportBatchActivity
  "Mirror the batch into its one Activity monitor row (D10). Mounted at the
   APP ROOT, beside `ImportBatchRunner`, so the row outlives the dialog.

   The row reads `File k of n: name`, with the bytes of that file as its
   progress, so it keeps reporting while bytes move. Its canceller is
   `cancel-batch!`, built here in client scope and handed to `ActivityMirror`,
   which keeps it on this peer: it never appears inside an `e/server` form.
   `unrecoverable?` is true, so the leave warning arms while the batch runs.
   The row ends in success, failure or cancelled (`batch/activity-reading`)."
  [user-id]
  (e/client
    (let [{:keys [run-id running? phase done total outcome error summary]}
          (e/watch !activity)]
      (when (some? run-id)
        (ac/ActivityMirror user-id "import-batch" run-id
          (boolean running?)
          phase
          done total
          (fn [] (cancel-batch!))
          true
          nil
          outcome
          error
          summary)))))

;; ── Dialog ─────────────────────────────────────────────────────────

(defn- row-status
  "The status text of a row while the batch runs or after it."
  [{:keys [status sent total error]}]
  (case status
    :waiting "Waiting"
    :uploading (str "Uploading ("
                 (if (and total (pos? total)) (quot (* 100 (min sent total)) total) 0)
                 "%)")
    :staged "Importing"
    :done "Done"
    :failed (str "Failed: " error)
    :not-imported "Not imported"
    ""))

(e/defn BatchRow
  "One file of the batch: its name, kind and size, then a remove button in the
   draft, its status while it runs, and Open once it is done."
  [i row phase remove! open!]
  (e/client
    (let [{:keys [id kind size status]} row
          nm (:name row)]
      (dom/li
        (dom/props {:class (str "import-batch__row is-" (name status))
                    :data-position (inc i)})
        (dom/span
          (dom/props {:class "import-batch__name"})
          (tooltip/Tooltip! nm)
          (dom/text nm))
        (dom/span
          (dom/props {:class "import-batch__meta"})
          (dom/text (str kind ", " (format-bytes size))))
        (dom/span
          (dom/props {:class "import-batch__status"})
          (dom/text (if (= :draft phase) "" (row-status row))))
        (when (= :draft phase)
          (dom/button
            (dom/props {:type "button" :class "btn btn-sm btn-secondary"
                        :aria-label (str "Remove " nm)})
            (dom/text "Remove")
            (dom/On "click" (fn [_] (remove! id)) nil)))
        (when (= :done status)
          (dom/button
            (dom/props {:type "button" :class "btn btn-sm btn-primary"
                        :aria-label (str "Open " nm)})
            (dom/text "Open")
            (dom/On "click" (fn [_] (open! row)) nil)))))))

(e/defn BatchList
  "Every file of the batch in natural order. The rows mount in a list of their
   own, keyed by file identity, with the index carried as a value."
  [rows phase remove! open!]
  (e/client
    (dom/ol
      (dom/props {:class "import-batch__list" :aria-label "Files in this import"})
      (e/for [[i row] (e/diff-by row-key (map-indexed vector rows))]
        (BatchRow i row phase remove! open!)))))

(e/defn ExcludedRow
  "A file the batch leaves out (D7): its name and the reason, with a remove
   button in the draft. It never uploads."
  [i row phase remove!]
  (e/client
    (let [{:keys [id reason]} row
          nm (:name row)]
      (dom/li
        (dom/props {:class "import-batch__row is-excluded" :data-position (inc i)})
        (dom/span
          (dom/props {:class "import-batch__name"})
          (tooltip/Tooltip! nm)
          (dom/text nm))
        (dom/span
          (dom/props {:class "import-batch__status"})
          (dom/text (str "Not imported: " reason)))
        (when (= :draft phase)
          (dom/button
            (dom/props {:type "button" :class "btn btn-sm btn-secondary"
                        :aria-label (str "Remove " nm)})
            (dom/text "Remove")
            (dom/On "click" (fn [_] (remove! id)) nil)))))))

(e/defn ExcludedList
  "The files the batch leaves out, each with its reason. Mounted always, in
   a list of its own, and hidden while it holds no row."
  [rows phase remove!]
  (e/client
    (dom/ul
      (dom/props {:class "import-batch__list import-batch__excluded"
                  :aria-label "Files left out of this import"
                  :style {:display (if (seq rows) "" "none")}})
      (e/for [[i row] (e/diff-by row-key (map-indexed vector rows))]
        (ExcludedRow i row phase remove!)))))

#?(:cljs
   (defn- picked-entries
     "The files of a file input's change event, as selection entries that
      carry their `File`."
     [^js e]
     (mapv sel/file->entry (array-seq (or (some-> e .-target .-files) #js []))))
   :clj
   (defn- picked-entries [_e] []))

(e/defn AddFiles
  "The draft's Add files button and its hidden multi-file input. A drop on
   the dialog takes the same path, through the Import page's drop listener.
   The notice beside it says what the last add or drop left out."
  [notice !ceilings]
  (e/client
    (let [!input (atom nil)]
      (dom/div
        (dom/props {:class "import-batch__add"})
        (dom/input
          (dom/props {:type "file" :multiple true :style {:display "none"}
                      :aria-hidden "true" :tabindex "-1"
                      :accept (itypes/accept-attr batch/batch-kinds)})
          (reset! !input dom/node)
          (dom/On "change"
            (fn [^js e]
              (add-files! (picked-entries e) @!ceilings)
              ;; Clear the value so picking the same file again fires again.
              (set! (-> e .-target .-value) ""))
            nil))
        (dom/button
          (dom/props {:type "button" :class "btn btn-sm btn-secondary"})
          (dom/text "Add files")
          (dom/On "click" (fn [_] (when-some [el @!input] (.click el))) nil))
        (dom/span
          (dom/props {:class "import-batch__notice" :role "status"})
          (dom/text (or notice "")))))))

(e/defn BatchProgress
  "File k of n, the file name and its percentage, with a bar."
  [{:keys [index count name percent]}]
  (e/client
    (dom/div
      (dom/props {:class "import-batch__progress" :aria-live "polite"})
      (dom/div
        (dom/props {:class "import-batch__progress-text"})
        (dom/text (if index
                    (str "File " index " of " count ": " name " (" percent "%)")
                    "Finishing")))
      (dom/div
        (dom/props {:class "import-batch__bar" :role "progressbar"
                    :aria-label "Upload of the current file"
                    :aria-valuemin 0 :aria-valuemax 100 :aria-valuenow percent})
        (dom/div
          (dom/props {:class "import-batch__bar-fill" :style {:width (str percent "%")}}))))))

(e/defn BatchImageChoice
  "Under Advanced, the one image choice that every EPUB of the batch takes
   (D15). The dialog mounts it only for a draft that holds an EPUB."
  [image-mode]
  (e/client
    (dom/details
      (dom/props {:class "import-batch__advanced"})
      (dom/summary (dom/text "Advanced"))
      (dom/fieldset
        (dom/props {:class "import-batch__choice"})
        (dom/legend (dom/text "Images in EPUB files"))
        (dom/label
          (dom/input
            (dom/props {:type "radio" :name "import-batch-image-mode" :value "reduce"})
            (set! (.-checked dom/node) (= :reduce image-mode))
            (dom/On "change" (fn [_] (set-image-mode! :reduce)) nil))
          (dom/text "Reduce their size for faster loading"))
        (dom/label
          (dom/input
            (dom/props {:type "radio" :name "import-batch-image-mode" :value "strip"})
            (set! (.-checked dom/node) (= :strip image-mode))
            (dom/On "change" (fn [_] (set-image-mode! :strip)) nil))
          (dom/text "Strip them and keep the text"))))))

(e/defn BatchDraftActions
  "The draft's total size and its one Import button (D5, D20: a size, no cost)."
  [n total-bytes close!]
  (e/client
    (dom/p
      (dom/props {:class "import-batch__total"})
      (dom/text (str n (if (= 1 n) " file, " " files, ") (format-bytes total-bytes) " in total")))
    (dom/div
      (dom/props {:class "import-batch__actions"})
      (dom/button
        (dom/props {:type "button" :class "btn btn-secondary"})
        (dom/text "Cancel")
        (dom/On "click" (fn [_] (close!)) nil))
      (dom/button
        (dom/props {:type "button" :class "btn btn-primary" :disabled (zero? n)})
        (dom/text (str "Import " n (if (= 1 n) " file" " files")))
        (dom/On "click" (fn [_] (when (pos? n) (start-batch!))) nil)))))

(defn results-text
  "The line at the end of a batch: why it stopped, if it stopped, then the
   counts."
  [{:keys [done failed not-imported stopped]}]
  (str (case stopped
         :cancelled "Import cancelled. "
         :over-quota "Your storage is full, so the import stopped. "
         "")
    "Imported " done (if (= 1 done) " file" " files")
    (when (pos? failed) (str ", " failed " failed"))
    (when (pos? not-imported) (str ", " not-imported " not imported"))
    "."))

(e/defn BatchResults
  "The end of the batch: the counts, and one button that opens the Library."
  [summary open-library! close!]
  (e/client
    (dom/p
      (dom/props {:class "import-batch__total" :role "status"})
      (dom/text (results-text summary)))
    (dom/div
      (dom/props {:class "import-batch__actions"})
      (dom/button
        (dom/props {:type "button" :class "btn btn-secondary"})
        (dom/text "Close")
        (dom/On "click" (fn [_] (close!)) nil))
      (dom/button
        (dom/props {:type "button" :class "btn btn-primary"})
        (dom/text "Open Library")
        (dom/On "click" (fn [_] (open-library!)) nil)))))

(e/defn BatchRunningActions
  "The running view's note and its two buttons. Cancel stops the batch before
   its next file, and once pressed it reads that the batch is stopping."
  [stopped close!]
  (e/client
    (dom/p
      (dom/props {:class "import-batch__note"})
      (dom/text (if stopped
                  "The import stops when the current file is done. The files already imported stay."
                  "The import goes on if you close this dialog or change tab.")))
    (dom/div
      (dom/props {:class "import-batch__actions"})
      (dom/button
        (dom/props {:type "button" :class "btn btn-secondary" :disabled (some? stopped)})
        (dom/text (if stopped "Stopping" "Cancel import"))
        (dom/On "click" (fn [_] (cancel-batch!)) nil))
      (dom/button
        (dom/props {:type "button" :class "btn btn-secondary"})
        (dom/text "Close")
        (dom/On "click" (fn [_] (close!)) nil)))))

(e/defn ImportBatchModal
  "The Import dialog for an Import Batch: the list before the confirm, the
   running view, and the results (D5, D6, D11).

   Pre : `!batch` holds a batch. `!open-source` is the Import page's open-modal
         atom, which this writes `false` to close. `!ceilings` holds the
         `itypes/ceilings*` result or nil, for Add files.
   Post: closing a draft or a finished batch forgets it. Closing a running one
         leaves it running, and the Import page says so."
  [!open-source navigate! !ceilings]
  (e/client
    (let [b (e/watch !batch)
          phase (:phase b)
          rows (:entries b)
          excluded (:excluded b)
          close! (fn []
                   (discard!)
                   (reset! !open-source false))
          open! (fn [row]
                  (discard!)
                  (reset! !open-source false)
                  (navigate! :viewer (nav/nav-topic (:topic-id row) nil)))
          open-library! (fn []
                          (discard!)
                          (reset! !open-source false)
                          (navigate! :library))]
      (dom/div
        (dom/props {:class "modal-backdrop" :tabindex "-1"})
        (modal/ModalEscape close! "Import files")
        (dom/On "click" (fn [e] (when (= (.-target e) (.-currentTarget e)) (close!))) nil)
        (dom/div
          (dom/props {:class "modal-content import-batch"
                      :style {:width "560px" :max-width "90%"}})
          (dom/h3
            (dom/props {:class "import-batch__title"})
            (dom/text (case phase
                        :running "Importing files"
                        :finished "Import finished"
                        "Import files")))
          (when (= :running phase)
            (BatchProgress (batch/summary b)))
          (BatchList (or rows []) phase remove-row! open!)
          (ExcludedList (or excluded []) phase remove-row!)
          (when (= :draft phase)
            (AddFiles (:notice b) !ceilings))
          (when (and (= :draft phase) (batch/holds-epub? b))
            (BatchImageChoice (:image-mode b)))
          (case phase
            :running (BatchRunningActions (:stopped b) close!)
            :finished (BatchResults (batch/summary b) open-library! close!)
            (BatchDraftActions (batch/import-count b) (batch/total-size b) close!)))))))

(e/defn BatchStatusLine
  "On the intake area: a running batch, or the results of the last one, with a
   button that shows the dialog. A new batch cannot start while one runs, and
   this line is where the page says so."
  [show!]
  (e/client
    (let [b (e/watch !batch)
          phase (:phase b)
          {:keys [index count] :as summary} (batch/summary b)]
      (dom/div
        (dom/props {:class "import-batch-status" :role "status"
                    :style {:display (if (#{:running :finished} phase) "" "none")}})
        (dom/span
          (dom/text (case phase
                      :running (str "Importing " count " files"
                                 (when index (str ": file " index " of " count))
                                 ". A new batch can start when this one ends.")
                      :finished (results-text summary)
                      "")))
        (dom/button
          (dom/props {:type "button" :class "btn btn-sm btn-secondary"})
          (dom/text (if (= :finished phase) "Show results" "Show progress"))
          (dom/On "click" (fn [_] (show!)) nil))))))
