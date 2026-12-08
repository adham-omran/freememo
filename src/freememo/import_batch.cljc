(ns freememo.import-batch
  "The pure core of the Import Batch (ADR-0010,
   plans/add-ability-to-upload-multiple-files.md).

   Two things live here, both plain data in and plain data out, so the JVM tests
   them and the reactive layer only applies them:

   - `plan-drop`: what a dropped or picked set of files means. It takes selection
     entries (`freememo.file-selection/entry`), never browser `File`s. Extra keys
     on an entry, such as the `File` under `:file`, ride along untouched, which
     is how the page maps the plan back to Files.
   - The batch state and its `step` function. A batch is
     `{:phase :draft|:running|:finished :entries [entry …]}`, one entry per file
     in natural filename order, each with a `:status`:

       :waiting    not started
       :uploading  bytes moving, with `:sent` and `:total`
       :staged     uploaded, the commit is running, with `:upload-id` (a
                   staged upload's id or an EPUB session's id), or with
                   `:text` for an HTML or Markdown file
       :done       a root Source Document, with `:topic-id`
       :failed     with `:error`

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
   [freememo.import-types :as itypes]))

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

(defn- first-file-plan
  "Today's rule for several files of one transport that cannot be a batch: the
   first file imports, and the message names the rest."
  [entries]
  (let [skipped (mapv :name (rest entries))]
    (cond-> {:action :single :entry (first entries)}
      (seq skipped)
      (assoc :message (str "Imported the first file. FreeMemo did not use "
                        (str/join ", " skipped)
                        " — drop one file at a time for these.")))))

(defn plan-drop
  "What a dropped or picked set of files means.

   Pre : `entries` is a vector of selection entries (possibly empty).
   Post: exactly one of
           {:action :none}
           {:action :video   :entries [e …]}           the video import (§6.9.1)
           {:action :single  :entry e :message S?}     today's single-file path
           {:action :batch   :entries [e …]}           an Import Batch, natural order
           {:action :message :message S}               import nothing (§6.8, §6.9.3)
   Invariant: `:video` carries only videos, `:batch` only `batch-kinds` in any
         mix, and any other mix of transports is a `:message`, because no flow
         takes it.
         One accepted file alone is `:single` with no message (D25)."
  [entries]
  (let [unknown (remove (comp itypes/group-for :name) entries)
        transports (into #{} (map (comp itypes/transport-for :name)) entries)
        labels (into #{} (map (comp :label itypes/group-for :name)) entries)]
    (cond
      (empty? entries)
      {:action :none}

      ;; §6.8: one unreadable file refuses the whole drop. Ticket 04 turns this
      ;; into an excluded row for a batch.
      (seq unknown)
      {:action :message :message (itypes/rejection-message (:name (first unknown)))}

      ;; §6.9.1: every video stages together, for a playlist or separate videos.
      (= #{:video-session} transports)
      {:action :video :entries (vec entries)}

      (= 1 (count entries))
      {:action :single :entry (first entries)}

      ;; Before the transport check: a batch carries files of two transports
      ;; (PDF over multipart, EPUB over its session), one at a time.
      (every? batch-kinds labels)
      {:action :batch :entries (sel/natural-order entries)}

      ;; §6.9.3: mixed transports. Naming the groups tells the user to drop them
      ;; separately.
      (> (count transports) 1)
      {:action :message
       :message (str "Drop one kind of file at a time. This selection holds "
                  (str/join " and " (sort labels))
                  ".")}

      :else
      (first-file-plan entries))))

;; ── Batch state ────────────────────────────────────────────────────

(def ^:private in-flight #{:uploading :staged})

(defn new-batch
  "A draft batch over `entries`, in natural filename order, every row waiting.

   Each row gains `:id` (its `file-identity`, the key of its row everywhere) and
   `:kind` (the registry label the dialog shows)."
  [entries]
  {:phase :draft
   :image-mode :reduce
   :entries (mapv (fn [e]
                    (assoc e
                      :id (sel/file-identity e)
                      :kind (:label (itypes/group-for (:name e)))
                      :status :waiting))
              (sel/natural-order entries))})

(defn remove-entry
  "The draft without the row whose id is `id`. A running batch is unchanged:
   its rows are what the reader confirmed."
  [batch id]
  (if (= :draft (:phase batch))
    (update batch :entries (fn [es] (filterv #(not= id (:id %)) es)))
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

(defn- advance
  "Start the next file when none is in flight, or finish the batch when no file
   waits. Post: at most one row is in flight."
  [{:keys [phase entries] :as batch}]
  (cond
    (not= :running phase) batch
    (some (comp in-flight :status) entries) batch
    :else
    (if-some [i (first (keep-indexed (fn [i e] (when (= :waiting (:status e)) i))
                         entries))]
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

(defn step
  "The batch after `event`. Each event names its row by `:id`:

     {:event :progress  :id :sent :total}
     {:event :staged    :id :upload-id}         a staged upload or an EPUB session
     {:event :staged    :id :text {:format :title :content}}   HTML or Markdown
     {:event :committed :id :upload-id? :result {:ok true :topic-id N}|{:ok false :error S}}
     {:event :error     :id :error}

   Post: an event moves only its own row, and only from the status it can
         follow, so a late or replayed event (a second commit result, a progress
         after an error) changes nothing. After a row ends, the next file
         starts, and when none waits the batch is finished. A failed row never
         stops the batch."
  [batch {:keys [event id] :as ev}]
  (advance
    (case event
      :progress
      (update-row batch id #(= :uploading (:status %))
        #(assoc % :sent (:sent ev) :total (:total ev)))

      :staged
      (update-row batch id #(= :uploading (:status %))
        #(cond-> (assoc % :status :staged :upload-id (:upload-id ev) :sent (:total %))
           (:text ev) (assoc :text (:text ev))))

      :committed
      (update-row batch id
        #(and (in-flight (:status %)) (= (:upload-id ev) (:upload-id %)))
        (fn [e]
          (let [{:keys [ok topic-id error]} (:result ev)]
            (if ok
              (assoc e :status :done :topic-id topic-id)
              (assoc e :status :failed :error (or error "The import failed."))))))

      :error
      (update-row batch id #(in-flight (:status %))
        #(assoc % :status :failed :error (or (:error ev) "The upload failed.")))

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
         names a topic already, and `:error` with a cause otherwise."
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
    {:event :error :id id
     :error (or (not-empty (:error reply))
              (str "The upload failed (HTTP " http-status ")."))}))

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
             {:ok false :error (or (not-empty (:error reply)) "The import failed.")})})

(defn summary
  "What the running view shows: the file in flight as `File k of n` with its
   percentage, and the counts of done and failed rows.

   Post: {:index k :count n :name S :percent P :done N :failed N}. `:index` and
         `:name` are nil when no file is in flight."
  [{:keys [entries]}]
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
     :failed (count (filter #(= :failed (:status %)) entries))}))

(defn total-size
  "The bytes of every row, for the draft list's total (D20: a size, no cost)."
  [batch]
  (reduce + 0 (keep :size (:entries batch))))
