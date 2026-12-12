(ns freememo.save-order
  "The order gate of editor saves (ADR-0012, which replaces ADR-0007;
   plans/fix-open-risks/issues/02-editor-saves-ordered-per-document.md).

   Every editor save (Auto-save, Next, Postpone, Done) goes through
   `freememo.editor-pane/save-editor-html!*`, and that step writes through
   `ordered-write!`. A Card Page save goes through it as well, by way of
   `freememo.card-visit/ordered-card-write!`. Per key (the page load's client
   id and the subject: a merged root, a topic or a card), the
   gate takes a lock that an interrupt can break, and drops a save whose
   `:edit-seq` is not higher than the last one written for the key. So an older
   save whose thread `e/Offload` interrupted while its JDBC write ran can never
   commit after a newer one.

   Inv : the record lives in this JVM's memory. The saves of one page load
         travel one Electric session and reach one JVM, and a restart ends
         every save in flight. Two page loads have two client ids, so two tabs
         or two devices still end with the last write (D16).
   Inv : an entry that no save used for `idle-ms` goes at the next save. A
         removed entry only lets the next save write (D9)."
  (:import
   (java.util.concurrent.locks ReentrantLock)))

(def idle-ms
  "An entry no save used for this long is removed."
  (* 10 60 1000))

;; key -> {:lock ReentrantLock :seq last-written-or-nil :used-at ms}
(defonce ^:private !entries (atom {}))

(defn now-ms
  "The clock of `:used-at`. A var, so a test can move it."
  []
  (System/currentTimeMillis))

(defn reset-entries!
  "Forget every entry. For tests."
  []
  (reset! !entries {}))

(defn entry-count
  "How many keys the gate holds."
  []
  (count @!entries))

(defn save-key
  "The order key of an editor save, or nil when the save carries no client id.

   Post: `[client-id :card card-id]` for a card save (a map with `:card-id`),
         `[client-id :root pdf-root-id]` for a merged save, and
         `[client-id :topic topic-id]` for any other save. A merged save and a
         per-page save of a page of that root never share a key (D4). A card
         and a topic with the same id never share a key (ADR-0012)."
  [{:keys [client-id card-id merged? pdf-root-id topic-id]}]
  (when client-id
    (cond
      card-id [client-id :card card-id]
      merged? [client-id :root pdf-root-id]
      :else [client-id :topic topic-id])))

(defn- idle?
  [{:keys [^ReentrantLock lock used-at]} now]
  (and (> (- now used-at) idle-ms)
       (not (.isLocked lock))
       (not (.hasQueuedThreads lock))))

(defn- touch!
  "The entry of `k`, made when absent, with `:used-at` now. Removes idle
   entries in the same swap, so an entry that a save just touched is never
   removed under it."
  [k]
  (let [now (now-ms)]
    (-> (swap! !entries
          (fn [entries]
            (-> (into {} (remove (fn [[_ e]] (idle? e now))) entries)
                (update k (fn [e]
                            (assoc (or e {:lock (ReentrantLock.) :seq nil})
                              :used-at now))))))
        (get k))))

(defn- record-seq!
  [k edit-seq]
  (swap! !entries
    (fn [entries]
      (if (contains? entries k)
        (update-in entries [k :seq] (fnil max edit-seq) edit-seq)
        entries))))

(defn ordered-write!
  "Run `write!` in the order of `edit-seq` for key `k`.

   Pre : `write!` is a thunk that writes and commits, returns a map with
         `:success true`, and throws on a failure. `k` is `save-key`'s value.
   Post: with no `k` or no `edit-seq`, `write!`'s value, as before the gate.
         Otherwise `{:success true :superseded true}` with no write when the
         key already wrote an equal or higher seq, or `write!`'s value.
   Inv : the lock covers the write and its commit, so commit order follows seq
         order. A seq is recorded only after `write!` returned, so a failed
         write records nothing and a retry of its seq writes. A thread
         interrupted while it waits on the lock throws InterruptedException and
         writes nothing."
  [k edit-seq write!]
  (if (or (nil? k) (nil? edit-seq))
    (write!)
    (let [^ReentrantLock lock (:lock (touch! k))]
      (.lockInterruptibly lock)
      (try
        (let [last-seq (get-in @!entries [k :seq])]
          (if (and last-seq (<= edit-seq last-seq))
            {:success true :superseded true}
            (let [result (write!)]
              (when (:success result) (record-seq! k edit-seq))
              result)))
        (finally
          (.unlock lock))))))
