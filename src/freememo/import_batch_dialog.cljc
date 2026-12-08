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

   - the upload, a plain client fn (`post-upload!`), which reports progress and
     the reply of `/api/upload-file`;
   - `ImportBatchRunner`, an `e/defn` at the app root, which commits each staged
     row through `web-import/confirm-staged-upload!*`, the commit that the
     single-file confirm calls today. A plain fn cannot call the server, so the
     commit lives in Electric, keyed by the row's upload id.

   So the files go one at a time: the next upload starts only after the commit
   of the last one returned. The batch never touches `!staging-upload`, so it
   publishes no per-file Activity row (the batch's own row is ticket 05)."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.import-batch :as batch]
   [freememo.modal-shell :as modal]
   [freememo.navigation :as nav]
   [freememo.tooltip :as tooltip]
   [freememo.video-format :refer [format-bytes]]
   #?(:clj [freememo.web-import :as web-import])))

(defonce !batch
  ;; nil, or a `freememo.import-batch` value. Only one batch at a time.
  (atom nil))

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

(declare apply-event!)

#?(:cljs
   (defn- start-upload-of!
     "Start the transfer of the row that `old` → `new` moved into `:uploading`,
      if any. Exactly one caller per step, so a row uploads once."
     [old new]
     (when-some [id (batch/to-upload old new)]
       (let [row (first (filter #(= id (:id %)) (:entries new)))]
         (if-some [file (:file row)]
           (post-upload! file
             (fn [sent total] (apply-event! {:event :progress :id id :sent sent :total total}))
             (fn [status reply] (apply-event! (batch/upload-reply->event id status reply)))
             (fn [message] (apply-event! {:event :error :id id :error message})))
           (apply-event! {:event :error :id id :error "The file is no longer available."}))))))

(defn apply-event!
  "Apply one batch event, then start whatever upload it made due."
  [ev]
  #?(:cljs (let [[old new] (swap-vals! !batch (fn [b] (when b (batch/step b ev))))]
             (start-upload-of! old new)
             nil)
     :clj (do ev nil)))

(defn open-draft!
  "Make a draft batch of `entries` unless a batch is running.
   Post: true when the draft is in `!batch`, false when a batch runs."
  [entries]
  (if (batch/running? @!batch)
    false
    (do (reset! !batch (batch/new-batch entries)) true)))

(defn start-batch!
  "The reader confirmed the draft: start it and upload its first file."
  []
  #?(:cljs (let [[old new] (swap-vals! !batch (fn [b] (when b (batch/start b))))]
             (start-upload-of! old new)
             nil)
     :clj nil))

(defn discard!
  "Forget a draft or a finished batch. A running batch is never dropped."
  []
  (swap! !batch (fn [b] (when (batch/running? b) b)))
  nil)

(defn remove-row! [id] (swap! !batch batch/remove-entry id) nil)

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

(e/defn ImportBatchRunner
  "Commit each staged row of the batch. Mounted at the APP ROOT, beside
   `StagingUploadActivity`, so the batch goes on when the dialog closes or the
   tab changes.

   One frame per staged row, keyed by its upload id. The Offload's subject is
   that id, which its own write does not change, and the client reads it
   through `(peek (e/as-vec …))`, so the empty first value reads as nil. A
   replayed result is harmless: `step` takes a commit result only from a row
   that is still staged with that upload id."
  [user-id]
  (e/client
    (let [b (e/watch !batch)]
      (e/for-by :upload-id [{:keys [id upload-id]} (batch/staged-rows b)]
        (let [r (peek (e/as-vec
                        (e/server
                          (e/Offload #(web-import/confirm-staged-upload!* user-id upload-id :reduce)))))]
          (when (some? r)
            (commit-result! id upload-id r)))))))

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

(e/defn BatchResults
  "The end of the batch: the counts, and one button that opens the Library."
  [{:keys [done failed]} open-library! close!]
  (e/client
    (dom/p
      (dom/props {:class "import-batch__total" :role "status"})
      (dom/text (str "Imported " done (if (= 1 done) " file" " files")
                  (when (pos? failed) (str ", " failed " failed"))
                  ".")))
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

(e/defn BatchRunningActions [close!]
  (e/client
    (dom/p
      (dom/props {:class "import-batch__note"})
      (dom/text "The import goes on if you close this dialog or change tab."))
    (dom/div
      (dom/props {:class "import-batch__actions"})
      (dom/button
        (dom/props {:type "button" :class "btn btn-secondary"})
        (dom/text "Close")
        (dom/On "click" (fn [_] (close!)) nil)))))

(e/defn ImportBatchModal
  "The Import dialog for an Import Batch: the list before the confirm, the
   running view, and the results (D5, D6, D11).

   Pre : `!batch` holds a batch. `!open-source` is the Import page's open-modal
         atom, which this writes `false` to close.
   Post: closing a draft or a finished batch forgets it. Closing a running one
         leaves it running, and the Import page says so."
  [!open-source navigate!]
  (e/client
    (let [b (e/watch !batch)
          phase (:phase b)
          rows (:entries b)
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
          (case phase
            :running (BatchRunningActions close!)
            :finished (BatchResults (batch/summary b) open-library! close!)
            (BatchDraftActions (count rows) (batch/total-size b) close!)))))))

(e/defn BatchStatusLine
  "On the intake area: a running batch, or the results of the last one, with a
   button that shows the dialog. A new batch cannot start while one runs, and
   this line is where the page says so."
  [show!]
  (e/client
    (let [b (e/watch !batch)
          phase (:phase b)
          {:keys [index count done failed]} (batch/summary b)]
      (dom/div
        (dom/props {:class "import-batch-status" :role "status"
                    :style {:display (if (#{:running :finished} phase) "" "none")}})
        (dom/span
          (dom/text (case phase
                      :running (str "Importing " count " files"
                                 (when index (str ": file " index " of " count))
                                 ". A new batch can start when this one ends.")
                      :finished (str "Import finished: " done " of " count " files imported"
                                  (when (pos? failed) (str ", " failed " failed"))
                                  ".")
                      "")))
        (dom/button
          (dom/props {:type "button" :class "btn btn-sm btn-secondary"})
          (dom/text (if (= :finished phase) "Show results" "Show progress"))
          (dom/On "click" (fn [_] (show!)) nil))))))
