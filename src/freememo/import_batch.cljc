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
       :staged     uploaded, the commit is running, with `:upload-id`
       :done       a root Source Document, with `:topic-id`
       :failed     with `:error`

   Invariant: at most one entry is `:uploading` or `:staged` at a time. The
   staging area holds the bytes of one file of the batch, never more (D2)."
  (:require
   [clojure.string :as str]
   [freememo.file-selection :as sel]
   [freememo.import-types :as itypes]))

;; ── Drop planner ───────────────────────────────────────────────────

(def batch-kinds
  "The registry groups an Import Batch carries. EPUB, HTML and Markdown join in
   ticket 03; until then a drop that holds them keeps the first-file rule."
  #{"PDF" "Audio"})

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
   Invariant: `:video` carries only videos, `:batch` only `batch-kinds`, and a
         mix of transports is a `:message`, because no flow takes two at once.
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

      ;; §6.9.3: mixed transports. Naming the groups tells the user to drop them
      ;; separately.
      (> (count transports) 1)
      {:action :message
       :message (str "Drop one kind of file at a time. This selection holds "
                  (str/join " and " (sort labels))
                  ".")}

      ;; §6.9.1: every video stages together, for a playlist or separate videos.
      (= #{:video-session} transports)
      {:action :video :entries (vec entries)}

      (= 1 (count entries))
      {:action :single :entry (first entries)}

      (every? batch-kinds labels)
      {:action :batch :entries (sel/natural-order entries)}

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
     {:event :staged    :id :upload-id}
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
        #(assoc % :status :staged :upload-id (:upload-id ev) :sent (:total %)))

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

(defn upload-reply->event
  "The event for the reply of `/api/upload-file` about row `id`.

   Pre : `reply` is the parsed JSON body as a keyword map, or nil when the body
         was not JSON (a proxy's 413 or 502).
   Post: `:staged` for a staged upload, `:committed` for a reply that names a
         topic already, and `:error` with a cause otherwise."
  [id http-status reply]
  (cond
    (and (:success reply) (:upload_id reply))
    {:event :staged :id id :upload-id (:upload_id reply)}

    (and (:success reply) (:doc_id reply))
    {:event :committed :id id :result {:ok true :topic-id (:doc_id reply)}}

    (:success reply)
    {:event :error :id id :error "Unexpected reply from the server."}

    :else
    {:event :error :id id
     :error (or (not-empty (:error reply))
              (str "The upload failed (HTTP " http-status ")."))}))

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
