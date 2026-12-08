(ns freememo.card-visit
  "The server half of every Card Page save: its order and its visit version
   (ADR-0012, ADR-0011,
   plans/supermemo-like-view-of-cards/issues/01-card-saves-keep-their-order-and-write-one-version-per-visit.md).

   A Card Page saves each edit by itself. Two things hold for those saves:

   - Order. A save goes through `freememo.save-order` under the key
     `[client-id :card card-id]`, so an older `:edit-seq` of one card from one
     page load never lands after a newer one. It is never ordered against a
     save of another card or of a topic.
   - One version per visit. The first save of a card in a visit writes the
     `card_versions` row. Later saves in the same visit write none. A visit
     starts with its first save, and ends when the client says the reader left
     the card (`end-visit!`) or when the entry goes idle for `idle-ms`.

   Inv : the record lives in this JVM's memory, per page load (client id) and
         card, as the save-order record does. A restart starts a new visit, and
         its first save writes one more version (ADR-0011, Consequences).
   Inv : a visit is marked versioned only after a save that asked for a version
         returned `:success`. A failed or thrown first save leaves the version
         for the next save.
   Inv : `record-version!` never makes an entry. A visit that `end-visit!`
         removed while its save was in flight stays ended, and the next save
         starts a new visit."
  (:require
   [freememo.save-order :as save-order]))

(def idle-ms
  "A visit no save used for this long ends at the next save."
  save-order/idle-ms)

;; [client-id card-id] -> {:versioned? bool :used-at ms}
(defonce ^:private !visits (atom {}))

(defn reset-visits!
  "Forget every visit. For tests."
  []
  (reset! !visits {}))

(defn visit-count
  "How many visits the record holds."
  []
  (count @!visits))

(defn- idle?
  [{:keys [used-at]} now]
  (> (- now used-at) idle-ms))

(defn version-due?
  "Is the next save of `card-id` from page load `client-id` the first of its
   visit? Starts the visit when none is open, and removes idle visits.

   Post: true when the visit has not written its version yet, else false. The
         visit's `:used-at` is now."
  [client-id card-id]
  (let [k [client-id card-id]
        now (save-order/now-ms)]
    (-> (swap! !visits
          (fn [visits]
            (-> (into {} (remove (fn [[_ v]] (idle? v now))) visits)
                (update k (fn [v] (assoc (or v {:versioned? false}) :used-at now))))))
        (get-in [k :versioned?])
        not)))

(defn record-version!
  "Mark the open visit of `card-id` from `client-id` as versioned. Does
   nothing when no visit is open."
  [client-id card-id]
  (swap! !visits
    (fn [visits]
      (let [k [client-id card-id]]
        (if (contains? visits k)
          (assoc-in visits [k :versioned?] true)
          visits)))))

(defn end-visit!
  "The reader left `card-id` on page load `client-id`. The next save of it
   starts a new visit and writes a version."
  [client-id card-id]
  (swap! !visits dissoc [client-id card-id])
  nil)

(defn ordered-card-write!
  "Run one Card Page save of `card-id` in `:edit-seq` order, and tell it
   whether to write a card version.

   Pre : `write!` is a fn of one boolean, write-version?. It writes and
         commits, returns a map with `:success`, and may throw.
         `freememo.cards/update-card` with `{:write-version? v}` is one.
   Post: `{:success true :superseded true}` and no write when this page load
         already wrote an equal or higher seq for the card. Otherwise
         `write!`'s value. With no `client-id`, `write!` gets true, the
         Edit Card modal's one version per save, and no visit is recorded.
   Inv : the save-order lock of the card key covers the visit check and the
         write, so two saves of one visit cannot both see the visit unversioned
         unless they carry no `:edit-seq`."
  [{:keys [client-id card-id edit-seq]} write!]
  (save-order/ordered-write!
    (save-order/save-key {:client-id client-id :card-id card-id})
    edit-seq
    (fn []
      (if (nil? client-id)
        (write! true)
        (let [due? (version-due? client-id card-id)
              result (write! due?)]
          (when (and due? (:success result))
            (record-version! client-id card-id))
          result)))))
