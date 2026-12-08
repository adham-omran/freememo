(ns freememo.import-batch
  "The pure core of the Import Batch (ADR-0010,
   plans/add-ability-to-upload-multiple-files.md).

   Two things live here, both plain data in and plain data out, so the JVM tests
   them and the reactive layer only applies them:

   - `plan-drop`: what a dropped or picked set of files means. It takes selection
     entries (`freememo.file-selection/entry`), never browser `File`s, and the
     ceilings map. Extra keys on an entry, such as the `File` under `:file`,
     ride along untouched, which is how the page maps the plan back to Files.
     A file FreeMemo cannot read, or over its ceiling, is an excluded row with
     its reason (D7). A duplicate is reported, not listed (D17). A video or an
     archive with other files, and more than `max-files` files, import nothing
     (D13, D14, D16). `add-files` applies the same rules to the dialog's Add
     files and to a drop on it.
   - The batch state and its `step` function. A batch is
     `{:phase :draft|:running|:finished :entries [entry …]}`, one entry per file
     in natural filename order, each with a `:status`:

       :waiting    not started
       :uploading  bytes moving, with `:sent` and `:total`
       :staged     uploaded, the commit is running, with `:upload-id` (a
                   staged upload's id or an EPUB session's id), or with
                   `:text` for an HTML or Markdown file
       :done          a root Source Document, with `:topic-id`
       :failed        with `:error`
       :not-imported  never ran, because the batch stopped first (D8, D9)

   `:stopped` is nil while nothing stopped the batch, `:cancelled` after the
   reader's Cancel, or `:over-quota` after a reply with the code `over-quota`
   (D8, D21). It is the cancel flag the runner reads before each file: a
   stopped batch starts no further file, the file in flight finishes, and
   every row still waiting reads Not imported. `:run-id` names the batch's one
   Activity monitor row (D10).

   The files the batch leaves out sit apart, under `:excluded`, each with
   `:status :excluded` and its `:reason`. They never upload, and `File k of n`
   and `Import N files` count only `:entries`. `:notice` holds what the dialog
   says about the files the last drop or add left out, or nil.

   The batch also holds `:image-mode` (`:reduce` or `:strip`), the one EPUB
   image choice that every EPUB commit of the batch takes (D15).

   Invariant: at most one entry is `:uploading` or `:staged` at a time. The
   staging area holds the bytes of one file of the batch, never more (D2).

   - `route` and `commit-for`: how each file travels and which commit turns it
     into a topic, from its registry group and, for text, from the upload's
     reply. The runner only dispatches on what they return."
  (:require
   [clojure.string :as str]
   [freememo.file-selection :as sel]
   [freememo.import-types :as itypes]
   [freememo.video-format :refer [format-bytes]]))

;; ── Drop planner ───────────────────────────────────────────────────

(def ^:private commit-of-kind
  "The commit each registry group takes in a batch, the one its single-file
   confirm calls today:

     :staged-upload  `web-import/confirm-staged-upload!*` (PDF, audio)
     :epub-session   `web-import/confirm-epub-session!*`
     :paste          `/api/upload-paste` with the suggested title (HTML,
                     Markdown), which sanitizes HTML as the title review does"
  {"PDF" :staged-upload
   "Audio" :staged-upload
   "EPUB" :epub-session
   "HTML" :paste
   "Markdown" :paste})

(def batch-kinds
  "The registry groups an Import Batch carries, in any mix (D3)."
  (set (keys commit-of-kind)))

(defn route
  "How a file of registry group `kind` travels and commits in a batch.

   Post: {:transport T :commit C}, where T is the group's registry transport
         (`:multipart` or `:epub-session`) and C a key of `commit-of-kind`; nil
         for a kind the batch does not carry."
  [kind]
  (when-some [c (commit-of-kind kind)]
    {:transport (:transport (first (filter #(= kind (:label %)) itypes/groups)))
     :commit c}))

;; ── Exclusions, duplicates and limits ─────────────────────────────

(def max-files
  "The most files one Import Batch takes (D16). A larger selection imports
   nothing, and adding past it in the dialog adds nothing."
  50)

(defn limit-message
  "The message for a selection of `n` files, over `max-files` (D16). The drop
   and the dialog's Add files say the same words."
  [n]
  (str "An import takes at most " max-files " files at a time, and this selection holds "
    n " files. Pick fewer files."))

(def ^:private archive-message
  "D14: an archive becomes one of several kinds, each with its own confirm, so
   it never joins other files."
  "Import one archive at a time, with no other files. Drop the archive by itself.")

(defn- mixed-message
  "§6.9.3: naming the groups tells the user to drop them separately."
  [labels]
  (str "Drop one kind of file at a time. This selection holds "
    (str/join " and " (sort labels))
    "."))

(defn exclusion-reason
  "Why `entry` cannot be in a batch, or nil when it can (D7).

   Pre : `ceilings` is a `itypes/ceilings*` result, or nil before it arrives
         (then no file is over a limit, and the server's check still holds).
   Post: a sentence for a file of a type FreeMemo cannot read, or for a file
         over the ceiling of its type, which names that ceiling."
  [ceilings {:keys [size] :as entry}]
  (let [nm (:name entry)
        group (itypes/group-for nm)]
    (cond
      (nil? group)
      (str "FreeMemo cannot read this file type"
        (when-some [ext (itypes/extension-of nm)] (str " (" ext ")"))
        ".")

      (when-some [cap (itypes/ceiling-for ceilings nm)] (> (or size 0) cap))
      (str "Over the " (format-bytes (itypes/ceiling-for ceilings nm))
        " limit for " (:label group) " files.")

      :else nil)))

(defn- refusal
  "The message that imports nothing for a set of files that cannot be one
   batch, or nil. `labels` are the registry groups of the files, and `n` how
   many files the list would hold."
  [labels n]
  (cond
    ;; D13: videos keep their own import, and never mix with documents.
    (labels "Video")
    (if (> (count labels) 1)
      (mixed-message labels)
      "Drop videos on the Import page by themselves, so that they open the video import.")
    ;; D14
    (labels "ZIP/7z") archive-message
    ;; D16
    (> n max-files) (limit-message n)
    :else nil))

(defn- sort-out
  "Split `incoming` against the rows already `listed`: the fresh entries (no
   duplicate of a listed row or of each other) and the duplicate names. The
   selection rules of `freememo.file-selection` (D17)."
  [listed incoming]
  (let [{:keys [accepted duplicates]} (sel/add-to-selection (constantly true) listed incoming)]
    {:fresh (subvec accepted (count listed)) :duplicates duplicates}))

(defn- split-excluded
  "The `fresh` entries as {:accepted [e …] :excluded [e+reason …]}, each in
   natural order."
  [ceilings fresh]
  (let [reasons (map #(exclusion-reason ceilings %) fresh)]
    {:accepted (sel/natural-order (keep (fn [[e r]] (when-not r e)) (map vector fresh reasons)))
     :excluded (sel/natural-order (keep (fn [[e r]] (when r (assoc e :reason r)))
                                    (map vector fresh reasons)))}))

(defn plan-drop
  "What a dropped or picked set of files means.

   Pre : `entries` is a vector of selection entries (possibly empty).
         `ceilings` is a `itypes/ceilings*` result, or nil before it arrives.
   Post: exactly one of
           {:action :none}
           {:action :video   :entries [e …]}           the video import (§6.9.1)
           {:action :single  :entry e}                 today's single-file path
           {:action :batch   :entries [e …]            an Import Batch, natural order
                             :excluded [e+:reason …]   listed, never imported (D7)
                             :duplicates [name …]}     reported, not listed (D17)
           {:action :message :message S}               import nothing
   Invariant: `:video` carries only videos, `:batch` only `batch-kinds` in any
         mix in `:entries`, with at least one of them. A video with any other
         file (D13), an archive with any other file (D14) and more than
         `max-files` files (D16) are a `:message`.
         One file alone is `:single` with no message (D25), or today's
         rejection when FreeMemo cannot read it."
  ([entries] (plan-drop entries nil))
  ([entries ceilings]
   (let [{:keys [fresh duplicates]} (sort-out [] entries)
         known (filter (comp itypes/group-for :name) fresh)
         unknown (remove (comp itypes/group-for :name) fresh)
         labels (into #{} (map (comp :label itypes/group-for :name)) known)]
     (cond
       (empty? fresh)
       {:action :none}

       (and (= 1 (count fresh)) (seq unknown))
       {:action :message :message (itypes/rejection-message (:name (first unknown)))}

       (= 1 (count fresh))
       {:action :single :entry (first fresh)}

       ;; §6.9.1: every video stages together, for a playlist or separate
       ;; videos. A video with an unreadable file keeps today's rejection.
       (= #{"Video"} labels)
       (if (seq unknown)
         {:action :message :message (itypes/rejection-message (:name (first unknown)))}
         {:action :video :entries (vec fresh)})

       :else
       (if-some [m (refusal labels (count fresh))]
         {:action :message :message m}
         (let [{:keys [accepted excluded]} (split-excluded ceilings fresh)]
           (if (empty? accepted)
             {:action :message
              :message (if (seq unknown)
                         (itypes/rejection-message (:name (first unknown)))
                         (str (:name (first excluded)) ": " (:reason (first excluded))))}
             {:action :batch :entries accepted :excluded excluded
              :duplicates duplicates})))))))

(def running-message
  "Why a pick of several files opened nothing while a batch runs: one batch
   runs at a time."
  "An import of several files is running. Choose these files again when it ends.")

(def ^:private video-pick-message
  "Videos have their own import, which the Import dialog does not open."
  "Import videos from the Video card on the Import page.")

(defn plan-pick
  "What a pick or a drop of files means on the Import dialog's file picker
   (D12, user story 3).

   Pre : as `plan-drop`.
   Post: as `plan-drop`, except that one file alone is always
         `{:action :single :entry e}`, so the dialog's own single-file path
         takes it exactly as before (D25), and several videos are a
         `:message` that names the Video card, because the dialog cannot open
         the video import."
  [entries ceilings]
  (let [plan (plan-drop entries ceilings)]
    (cond
      (= 1 (count entries)) {:action :single :entry (first entries)}
      (= :video (:action plan)) {:action :message :message video-pick-message}
      :else plan)))

;; ── Batch state ────────────────────────────────────────────────────

(def ^:private in-flight #{:uploading :staged})

(defn- as-row
  "An entry as a batch row: `:id` (its `file-identity`, the key of its row
   everywhere) and `:kind` (the registry label the dialog shows)."
  [e status]
  (assoc e
    :id (sel/file-identity e)
    :kind (:label (itypes/group-for (:name e)))
    :status status))

(defn duplicates-notice
  "What the dialog says about the files it left out as duplicates (D17), or
   nil for none."
  [names]
  (when (seq names)
    (str "Already in the list, so not added again: " (str/join ", " (distinct names)) ".")))

(defn new-batch
  "A draft batch over `entries`, in natural filename order, every row waiting.

   `plan` is the `plan-drop` result the entries came from, or absent: its
   `:excluded` files become rows with `:status :excluded` and their `:reason`
   under `:excluded`, never uploaded (D7), and its `:duplicates` become the
   dialog's `:notice` (D17)."
  ([entries] (new-batch entries nil))
  ([entries {:keys [excluded duplicates]}]
   {:phase :draft
    :image-mode :reduce
    :entries (mapv #(as-row % :waiting) (sel/natural-order entries))
    :excluded (mapv #(as-row % :excluded) (sel/natural-order excluded))
    :notice (duplicates-notice duplicates)}))

(defn import-count
  "How many files `Import N files` imports: the accepted rows only."
  [batch]
  (count (:entries batch)))

(defn- listed
  "Every row the list shows, accepted and excluded, as selection entries."
  [batch]
  (into (vec (:entries batch)) (:excluded batch)))

(defn add-files
  "The draft with the selection entries `incoming` merged in (Add files, or a
   drop on the dialog), under the planner's rules.

   Pre : `ceilings` as for `plan-drop`.
   Post: a duplicate of a listed row (accepted or excluded) or of another
         incoming file is not added, and `:notice` names it (D17). A file
         FreeMemo cannot read, or over its ceiling, joins `:excluded` with its
         reason (D7). The rest join `:entries`, and both stay in natural order.
         A video, an archive, or a list past `max-files` adds nothing, and
         `:notice` holds the message the drop would give (D13, D14, D16).
         A batch that is not a draft is unchanged."
  [batch ceilings incoming]
  (if-not (= :draft (:phase batch))
    batch
    (let [rows (listed batch)
          {:keys [fresh duplicates]} (sort-out rows incoming)
          labels (into #{} (keep (comp :label itypes/group-for :name)) (concat rows fresh))]
      (if-some [m (when (seq fresh) (refusal labels (+ (count rows) (count fresh))))]
        (assoc batch :notice m)
        (let [{:keys [accepted excluded]} (split-excluded ceilings fresh)]
          (-> batch
            (update :entries #(sel/natural-order (into % (map (fn [e] (as-row e :waiting))) accepted)))
            (update :excluded #(sel/natural-order (into (vec %) (map (fn [e] (as-row e :excluded))) excluded)))
            (assoc :notice (duplicates-notice duplicates))))))))

(defn remove-entry
  "The draft without the row whose id is `id`, accepted or excluded. A running
   batch is unchanged: its rows are what the reader confirmed."
  [batch id]
  (if (= :draft (:phase batch))
    (let [keep-row (fn [es] (filterv #(not= id (:id %)) es))]
      (-> batch (update :entries keep-row) (update :excluded keep-row)))
    batch))

(def image-modes
  "The EPUB image choices, as `epub/process-epub` takes them. `:reduce` is the
   default, as in the single-file confirm."
  #{:reduce :strip})

(defn set-image-mode
  "The draft with the EPUB image choice `mode`. A running batch keeps the
   choice it started with, and an unknown mode changes nothing."
  [batch mode]
  (if (and (= :draft (:phase batch)) (image-modes mode))
    (assoc batch :image-mode mode)
    batch))

(defn holds-epub?
  "Whether a row of the batch is an EPUB, so the dialog shows the image choice."
  [batch]
  (boolean (some #(= "EPUB" (:kind %)) (:entries batch))))

(defn- stop
  "The running `batch`, stopped for `reason` unless it already stopped: no row
   that waits will run, and each reads Not imported. The file in flight is left
   to finish. The first stop wins, so a cancel then a full quota stays a cancel."
  [batch reason]
  (if (or (not= :running (:phase batch)) (:stopped batch))
    batch
    (-> batch
      (assoc :stopped reason)
      (update :entries
        (fn [es] (mapv #(if (= :waiting (:status %)) (assoc % :status :not-imported) %) es))))))

(defn- advance
  "Start the next file when none is in flight and the batch has not stopped, or
   finish the batch when no file will start. Post: at most one row is in flight."
  [{:keys [phase entries stopped] :as batch}]
  (cond
    (not= :running phase) batch
    (some (comp in-flight :status) entries) batch
    :else
    (if-some [i (when-not stopped
                  (first (keep-indexed (fn [i e] (when (= :waiting (:status e)) i))
                           entries)))]
      (update-in batch [:entries i]
        (fn [e] (assoc e :status :uploading :sent 0 :total (:size e))))
      (assoc batch :phase :finished))))

(defn start
  "The reader confirmed: the batch runs, and its first file starts uploading.
   A batch that is not a draft, or holds no row, is unchanged."
  [batch]
  (if (and (= :draft (:phase batch)) (seq (:entries batch)))
    (advance (assoc batch :phase :running))
    batch))

(defn- update-row
  "Apply `f` to the row with `id` when `ok?` holds for it."
  [batch id ok? f]
  (update batch :entries
    (fn [es] (mapv (fn [e] (if (and (= id (:id e)) (ok? e)) (f e) e)) es))))

(def over-quota-code
  "The `code` of an upload or commit reply refused for the storage quota."
  "over-quota")

(defn- quota-stop
  "`after`, the batch once `ev` moved its row out of `before`, stopped when
   `ev` failed that row with the code `over-quota` (D8). Any other failure
   fails only its row, and an event that moved nothing (a replay) stops
   nothing."
  [before ev after]
  (if (and (= over-quota-code (or (:code ev) (get-in ev [:result :code])))
        (not= before after))
    (stop after :over-quota)
    after))

(defn step
  "The batch after `event`. Each event names its row by `:id`:

     {:event :progress  :id :sent :total}
     {:event :staged    :id :upload-id}         a staged upload or an EPUB session
     {:event :staged    :id :text {:format :title :content}}   HTML or Markdown
     {:event :committed :id :upload-id? :result {:ok true :topic-id N}|{:ok false :error S :code C?}}
     {:event :error     :id :error :code C?}
     {:event :cancel}                           the reader's Cancel, from any tab

   Post: an event moves only its own row, and only from the status it can
         follow, so a late or replayed event (a second commit result, a progress
         after an error) changes nothing. After a row ends, the next file
         starts, and when none waits the batch is finished. A failed row stops
         the batch only when its code is `over-quota` (D8). `:cancel` stops a
         running batch before its next file (D9). A stopped batch marks every
         waiting row Not imported and finishes when the file in flight ends."
  [batch {:keys [event id] :as ev}]
  (advance
    (case event
      :cancel
      (stop batch :cancelled)

      :progress
      (update-row batch id #(= :uploading (:status %))
        #(assoc % :sent (:sent ev) :total (:total ev)))

      :staged
      (update-row batch id #(= :uploading (:status %))
        #(cond-> (assoc % :status :staged :upload-id (:upload-id ev) :sent (:total %))
           (:text ev) (assoc :text (:text ev))))

      :committed
      (quota-stop batch ev
        (update-row batch id
          #(and (in-flight (:status %)) (= (:upload-id ev) (:upload-id %)))
          (fn [e]
            (let [{:keys [ok topic-id error]} (:result ev)]
              (if ok
                (assoc e :status :done :topic-id topic-id)
                (assoc e :status :failed :error (or error "The import failed.")))))))

      :error
      (quota-stop batch ev
        (update-row batch id #(in-flight (:status %))
          #(assoc % :status :failed :error (or (:error ev) "The upload failed."))))

      batch)))

(defn to-upload
  "The id of the row that `old` → `new` moved into `:uploading`, or nil. The
   runner starts the transfer of exactly that file, so a step that starts
   nothing starts no upload. `old` nil reads as a batch with no upload."
  [old new]
  (when-some [e (first (filter #(= :uploading (:status %)) (:entries new)))]
    (let [before (first (filter #(= (:id e) (:id %)) (:entries old)))]
      (when-not (= :uploading (:status before))
        (:id e)))))

(defn staged-rows
  "The rows whose upload has landed and whose commit is owed."
  [batch]
  (filterv #(= :staged (:status %)) (:entries batch)))

(defn running? [batch] (= :running (:phase batch)))

(defn- file-stem
  "`filename` without its extension."
  [filename]
  (let [ext (itypes/extension-of filename)]
    (if ext (subs filename 0 (- (count filename) (count ext))) (or filename ""))))

(defn commit-for
  "The commit that turns the staged `row` of `batch` into a topic.

   Pre : `row` is `:staged`.
   Post: one of
           {:commit :staged-upload :upload-id U :image-mode M}   on the server
           {:commit :epub-session  :session-id S :image-mode M}  on the server
           {:commit :paste :url \"/api/upload-paste\" :params P}   from the client
         The choice follows the row's registry group (`route`), and a row that
         holds the text of an upload reply commits that text with the title
         the server suggested, or the file name when it suggested none, with
         no title review (D15). M is the batch's one image choice."
  [batch {:keys [kind upload-id text] :as row}]
  (let [mode (or (:image-mode batch) :reduce)]
    (if text
      {:commit :paste
       :url "/api/upload-paste"
       :params {"format" (:format text)
                "title" (let [t (some-> (:title text) str/trim)]
                          (if (str/blank? t) (file-stem (:name row)) t))
                "content" (:content text)}}
      (case (:commit (route kind))
        :epub-session {:commit :epub-session :session-id upload-id :image-mode mode}
        {:commit :staged-upload :upload-id upload-id :image-mode mode}))))

(defn- client-commit? [c] (= :paste (:commit c)))

(defn server-commits
  "The commits the server owes: one `{:id :upload-id :commit}` for each staged
   row whose commit runs on the server, keyed by its upload or session id."
  [batch]
  (into []
    (keep (fn [row]
            (let [c (commit-for batch row)]
              (when-not (client-commit? c)
                {:id (:id row) :upload-id (:upload-id row) :commit c}))))
    (staged-rows batch)))

(defn to-commit-on-client
  "The `{:id :commit}` of the row that `old` → `new` moved into `:staged`, when
   its commit runs on the client, or nil. The runner posts exactly that commit,
   so a step that stages nothing posts nothing."
  [old new]
  (when-some [row (first (staged-rows new))]
    (let [before (first (filter #(= (:id row) (:id %)) (:entries old)))
          c (commit-for new row)]
      (when (and (client-commit? c) (not= :staged (:status before)))
        {:id (:id row) :commit c}))))

(defn upload-reply->event
  "The event for the reply of `/api/upload-file` about row `id`.

   Pre : `reply` is the parsed JSON body as a keyword map, or nil when the body
         was not JSON (a proxy's 413 or 502).
   Post: `:staged` for a staged upload, `:staged` with `:text` for the text of
         an HTML or Markdown file with the suggested title, `:committed` for a reply that
         names a topic already, and `:error` with a cause otherwise. An error
         carries the reply's `:code`, so `over-quota` stops the batch."
  [id http-status reply]
  (cond
    (and (:success reply) (:upload_id reply))
    {:event :staged :id id :upload-id (:upload_id reply)}

    (and (:success reply) (some? (:content reply)))
    (if (#{"html" "markdown"} (:flow reply))
      {:event :staged :id id
       :text {:format (:flow reply)
              :title (:default_title reply)
              :content (:content reply)}}
      {:event :error :id id :error "Unexpected reply from the server."})

    (and (:success reply) (:doc_id reply))
    {:event :committed :id id :result {:ok true :topic-id (:doc_id reply)}}

    (:success reply)
    {:event :error :id id :error "Unexpected reply from the server."}

    :else
    (cond-> {:event :error :id id
             :error (or (not-empty (:error reply))
                      (str "The upload failed (HTTP " http-status ")."))}
      (:code reply) (assoc :code (:code reply)))))

(defn session-reply->event
  "The event for the finalize reply of an EPUB upload session about row `id`.

   Pre : `reply` is the finalize JSON as a keyword map. A failed session never
         replies here: `chunked-upload/upload!` rejects, and the runner sends
         `:error`.
   Post: `:staged` with the session id, or `:error` when the reply names none."
  [id reply]
  (if-some [sid (not-empty (:session_id reply))]
    {:event :staged :id id :upload-id sid}
    {:event :error :id id :error "Unexpected reply from the server."}))

(defn paste-reply->event
  "The event for the reply of `/api/upload-paste` about row `id`, whose text
   commit has no upload id.

   Post: `:committed` with the topic, or with the server's error."
  [id reply]
  {:event :committed :id id
   :result (if (and (:success reply) (:doc_id reply))
             {:ok true :topic-id (:doc_id reply)}
             (cond-> {:ok false :error (or (not-empty (:error reply)) "The import failed.")}
               (:code reply) (assoc :code (:code reply))))})

(defn summary
  "What the running view shows: the file in flight as `File k of n` with its
   percentage, and the counts of done and failed rows.

   Post: {:index k :count n :name S :percent P :done N :failed N
          :not-imported N :stopped R}. `:index` and `:name` are nil when no
         file is in flight, and `:stopped` is the batch's `:stopped`."
  [{:keys [entries stopped]}]
  (let [i (first (keep-indexed (fn [i e] (when (in-flight (:status e)) i)) entries))
        e (when i (nth entries i))
        {:keys [sent total]} e]
    {:index (when i (inc i))
     :count (count entries)
     :name (:name e)
     :percent (if (and sent total (pos? total))
                (long (quot (* 100 (min sent total)) total))
                0)
     :done (count (filter #(= :done (:status %)) entries))
     :failed (count (filter #(= :failed (:status %)) entries))
     :not-imported (count (filter #(= :not-imported (:status %)) entries))
     :stopped stopped}))

(defn- failure-text
  "The error of a batch that ended with failed rows: the one quota error that
   stopped it, or the failed files with their errors."
  [{:keys [entries stopped]}]
  (let [failed (filter #(= :failed (:status %)) entries)]
    (if (= :over-quota stopped)
      (:error (last failed))
      (str (count failed) " of " (count entries) " files failed: "
        (str/join ", " (map #(str (:name %) " (" (:error %) ")") failed))))))

(defn activity-reading
  "What the batch's one Activity monitor row shows (D10), from the batch `b`.

   Post: {:running? R :phase P :done D :total T :outcome O :error E :summary S}.
         While a file is in flight, P reads `File k of n: name`, and D and T
         are the bytes of that file, so the row keeps reporting while bytes
         move. Once the batch ends, O is `cancelled` after a Cancel, `failure`
         when a row failed (E names why), and `success` otherwise. S counts
         the files imported. A draft or no batch is not running."
  [b]
  (let [{:keys [index name done not-imported] n :count} (summary b)
        row (when index (nth (:entries b) (dec index)))
        failed? (some #(= :failed (:status %)) (:entries b))
        outcome (cond (= :cancelled (:stopped b)) "cancelled"
                      failed? "failure"
                      :else "success")]
    {:running? (running? b)
     :phase (if index (str "File " index " of " n ": " name) "Finishing")
     :done (when row (:sent row))
     :total (when row (:total row))
     :outcome outcome
     :error (when (and failed? (not= "cancelled" outcome)) (failure-text b))
     :summary (str "Imported " done " of " n " files"
                (when (pos? not-imported) (str ", " not-imported " not imported"))
                ".")}))

(defn total-size
  "The bytes of every row, for the draft list's total (D20: a size, no cost)."
  [batch]
  (reduce + 0 (keep :size (:entries batch))))
