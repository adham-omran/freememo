(ns freememo.occlusion
  "Image-occlusion card kind — server-side group orchestration and the
   optimistic-queue command methods (:add-occlusion / :update-occlusion).

   Data shape: one occlusion_groups row (image + mode + geometry) fans out to
   one 'occlusion' flashcards row per MASK GROUP — rects sharing a mask ordinal
   are one card (freememo.occlusion-ordinals). Geometry writes go through the
   transactional, ordinal-safe fns in freememo.db; this ns adds validation,
   sanitization, and the :pending-cards overlay bookkeeping.

   Mask SVGs are NOT stored — they are generated client-side at push time
   from the geometry here (freememo.occlusion-svg / freememo.occlusion-anki)."
  (:require
   [clojure.string :as str]
   [freememo.db :as db]
   [freememo.html-cleaner :as cleaner]
   [freememo.input-check :as input]
   [freememo.occlusion-ordinals :as ord]
   [freememo.optimistic :as opt]
   [taoensso.telemere :as tel]))

(def io-field-keys
  "The six user-editable FreeMemo IO text fields, as io_fields JSONB keys.
   Order matches the Anki model's field order (Header, Footer, Remarks,
   Sources, Extra 1, Extra 2)."
  [:header :footer :remarks :sources :extra1 :extra2])

(defn- sanitize-io-fields
  "Sanitize every text field; drop unknown keys; length-capped like other card
   fields. Sanitization happens here — the single server entry point — rather
   than per-field on the client.

   `clean-html-fragment`, matching `card-modals/sanitize-card-field`: these are
   card fields, so they carry no heading `id`."
  [io-fields]
  (into {}
    (map (fn [k]
           (let [v (get io-fields k)]
             (input/check-length! k v input/card-max)
             [k (or (some-> v cleaner/clean-html-fragment) "")])))
    io-field-keys))

(def ^:private element-keys
  "The keys one label element carries. Everything else is dropped, so a client
   cannot smuggle extra data into the geometry JSONB."
  [:type :x :y :size :text])

(defn- checked-element
  "Validate and normalize one label element.
   Pre (caller): {:type \"text\" :x :y :size :text} in natural-image pixels,
   with :text a non-blank string inside input/label-max.
   Post: exactly element-keys and nothing else.
   Blame: every throw here is a caller bug. The editor never emits a blank
   label — an empty commit destroys the node instead of keeping it."
  [{:keys [type x y size text] :as element}]
  (when-not (= "text" type)
    (throw (ex-info "Unknown occlusion element type" {:element element})))
  (when-not (and (number? x) (number? y) (not (neg? x)) (not (neg? y)))
    (throw (ex-info "Malformed occlusion label position" {:element element})))
  (when-not (and (number? size) (pos? size))
    (throw (ex-info "Malformed occlusion label size" {:element element})))
  (when-not (and (string? text) (not (str/blank? text)))
    (throw (ex-info "Occlusion label text is empty" {:element element})))
  (input/check-length! :label text input/label-max)
  (select-keys element element-keys))

(defn- checked-geometry
  "Throw on malformed geometry; otherwise return it with mask ordinals coerced
   to long — the one place incoming geometry is normalized, so no reader below
   has to.
   Pre (caller): geometry = {:width :height :rects [{:x :y :w :h} ...]} in
   natural-image pixels, at least one rect, each rect carrying at most one
   membership key (:ordinal for an existing mask group, :gid for a new one —
   see freememo.occlusion-ordinals). :elements is optional and holds the user's
   labels, which freememo.occlusion-svg emits into every generated svg.
   Post: same shape; every present :ordinal is a positive long; :elements is
   present only when the caller sent at least one label, so a label-free group
   still stores exactly the map it stored before labels existed."
  [{:keys [width height rects elements] :as geometry}]
  (when-not (and (number? width) (pos? width) (number? height) (pos? height))
    (throw (ex-info "Occlusion geometry is missing image dimensions" {:geometry geometry})))
  (when (empty? rects)
    (throw (ex-info "Occlusion needs at least one mask" {})))
  (doseq [{:keys [x y w h ordinal gid] :as rect} rects]
    (when-not (and (number? x) (number? y) (number? w) (number? h) (pos? w) (pos? h))
      (throw (ex-info "Malformed occlusion mask rectangle" {:geometry geometry})))
    (when (and (some? ordinal) (some? gid))
      (throw (ex-info "Occlusion mask carries both a mask ordinal and a group tag"
               {:rect rect})))
    (when (and (some? ordinal)
            (not (and (number? ordinal) (pos? ordinal) (== ordinal (long ordinal)))))
      (throw (ex-info "Malformed occlusion mask ordinal" {:rect rect})))
    (when (and (some? gid) (or (not (string? gid)) (str/blank? gid)))
      (throw (ex-info "Malformed occlusion mask group tag" {:rect rect}))))
  (cond-> (update geometry :rects
            (fn [rects]
              (mapv (fn [rect]
                      (cond-> rect
                        (some? (:ordinal rect)) (update :ordinal long)))
                rects)))
    (seq elements) (assoc :elements (mapv checked-element elements))
    (empty? elements) (dissoc :elements)))

(defn create-group!
  "Create a group + its per-mask cards.
   payload = {:topic-id :root-topic-id :image-media-id :mode :geometry :io-fields}
   Post: {:success true :group-id id :ids [card-id ...]} or {:success false :error}."
  [user-id payload]
  (try
    (when-not (db/owns-topic? user-id (:root-topic-id payload))
      (throw (ex-info "Not authorized for this topic" {:type ::not-owner})))
    (let [result (db/insert-occlusion-group!
                   (assoc payload
                     :geometry (checked-geometry (:geometry payload))
                     :io-fields (sanitize-io-fields (:io-fields payload))))]
      {:success true :group-id (:group-id result) :ids (:ids result)})
    (catch Exception e
      (tel/error! {:id ::create-group!} e)
      {:success false :error (.getMessage e)})))

(defn update-group!
  "Full reconcile of a group edit (see db/reconcile-occlusion-group!).
   payload = {:group-id :mode :geometry :io-fields}, and an optional
   :write-version? (default true, ADR-0011) that the reconcile takes as is.
   Post: {:success true :added-ids [..] :removed [{:id :anki-note-id} ..]}."
  [user-id payload]
  (try
    (when-not (= user-id (db/occlusion-group-owner (:group-id payload)))
      (throw (ex-info "Not authorized for this group" {:type ::not-owner})))
    (let [result (db/reconcile-occlusion-group!
                   {:group-id (:group-id payload)
                    :mode (:mode payload)
                    :geometry (checked-geometry (:geometry payload))
                    :io-fields (sanitize-io-fields (:io-fields payload))
                    :write-version? (:write-version? payload true)})]
      (assoc result :success true))
    (catch Exception e
      (tel/error! {:id ::update-group! :data {:group-id (:group-id payload)}} e)
      {:success false :error (.getMessage e)})))

(defn update-group-fields!
  "Write a group's six text fields and keep its masks: the Card Page's save
   (plans/supermemo-like-view-of-cards.md D11, ticket 07).

   The same writer as update-group!, the occlusion modal's, so the fields are
   sanitized here, reach every card of the group, write the group's
   `occlusion_group` version and restamp each card's digest. The geometry and
   mode are not taken from the caller: the reconcile reads the stored ones
   inside its transaction (`:keep-geometry?`), so a text save can never move,
   drop or re-add a mask, even one the modal saved a moment before.

   payload = {:group-id :io-fields}, and an optional :write-version? (default
   true, ADR-0011).
   Post: {:success true :added-ids [] :removed []} or {:success false :error}.
         Another account's group writes nothing."
  [user-id payload]
  (try
    (when-not (= user-id (db/occlusion-group-owner (:group-id payload)))
      (throw (ex-info "Not authorized for this group" {:type ::not-owner})))
    (let [result (db/reconcile-occlusion-group!
                   {:group-id (:group-id payload)
                    :keep-geometry? true
                    :io-fields (sanitize-io-fields (:io-fields payload))
                    :write-version? (:write-version? payload true)})]
      (assoc result :success true))
    (catch Exception e
      (tel/error! {:id ::update-group-fields! :data {:group-id (:group-id payload)}} e)
      {:success false :error (.getMessage e)})))

(defn duplicate-group!
  "Create a NEW group over the SAME image, holding the given mask placement.

   payload = {:group-id :mode :geometry :io-fields}, where :geometry is the
   editor's current buffer — so a duplicate carries unsaved mask moves, the
   same way Create copy… carries unsaved text.

   Pre : `user-id` owns :group-id.
   Post: {:success true :group-id id :ids [card-id ...]} or
         {:success false :error msg}.
   Invariant: the copy lands on the SOURCE CARDS' topic, read here rather than
         taken from the client. The card table on a root topic lists every
         descendant's cards, so an ambient topic id would put the copy on the
         root instead of the page the masks belong to.
   Invariant: the image is SHARED, not duplicated. media is unique per
         (user_id, sha256), so re-inserting the same bytes returns the same row
         and duplication is not reachable anyway. Deleting either group leaves
         the bytes — the foreign key runs group → media, never the reverse.
   Invariant: rects are re-keyed as new mask groups (ord/rekey-as-new-groups)
         so the copy mints its own ordinals from 1 and its next_ordinal lands
         past them. Passing stored geometry through unchanged is the defect
         that function exists to prevent.

   A new anki_key is minted by db/insert-occlusion-group!, so the copy's Anki
   media filenames and note ids do not collide with the source's. The same
   image bytes therefore upload to Anki a second time, under the new key."
  [user-id payload]
  (try
    (if (not= user-id (db/occlusion-group-owner (:group-id payload)))
      {:success false :error "Occlusion group not found"}
      (let [source (db/get-occlusion-group (:group-id payload))
            origin-card (first (db/get-occlusion-cards (:group-id payload)))]
        (if (or (nil? source) (nil? origin-card))
          {:success false :error "Occlusion group not found"}
          (create-group! user-id
            {:topic-id (:flashcards/topic_id origin-card)
             :root-topic-id (:flashcards/root_topic_id origin-card)
             :image-media-id (:occlusion_groups/image_media_id source)
             :mode (:mode payload)
             :geometry (update (:geometry payload) :rects ord/rekey-as-new-groups)
             :io-fields (:io-fields payload)}))))
    (catch Exception e
      (tel/error! {:id ::duplicate-group! :data {:group-id (:group-id payload)}} e)
      {:success false :error (.getMessage e)})))

(defn get-group-for-edit
  "Everything the occlusion modal needs to reopen a group.
   Post: {:success true :group {:group-id :image-media-id :mode :geometry
                                :io-fields :note-ids-by-ordinal}}
   io-fields come from the lowest-ordinal row — the modal edits fields
   group-wide, so per-row divergence (Anki-side pulls) is squashed on the
   next group save."
  [user-id group-id]
  (try
    (if (not= user-id (db/occlusion-group-owner group-id))
      {:success false :error "Occlusion group not found"}
    (if-let [group (db/get-occlusion-group group-id)]
      (let [cards (db/get-occlusion-cards group-id)]
        {:success true
         :group {:group-id group-id
                 :image-media-id (:occlusion_groups/image_media_id group)
                 :mode (:occlusion_groups/mode group)
                 :geometry (:occlusion_groups/geometry group)
                 :io-fields (or (:flashcards/io_fields (first cards)) {})
                 :note-ids-by-ordinal
                 (into {}
                   (keep (fn [c]
                           (when-let [nid (:flashcards/anki_note_id c)]
                             [(:flashcards/mask_ordinal c) nid])))
                   cards)}})
      {:success false :error "Occlusion group not found"}))
    (catch Exception e
      (tel/error! {:id ::get-group-for-edit :data {:group-id group-id}} e)
      {:success false :error (.getMessage e)})))

;; ---------------------------------------------------------------------------
;; Optimistic-queue commands. Contract (see freememo.optimistic ns docstring):
;; methods own the effect and return the outcome; run-command-effect! bumps the
;; registry :views. The update commands are not queued: their modals wait for
;; the result (score_toolbar.cljc, occlusion_modal.cljc).
;; ---------------------------------------------------------------------------

(defmethod opt/run-command! :add-occlusion [user-id {:keys [payload]}]
  (let [result (create-group! user-id payload)]
    (if (:success result)
      {:ok? true :real-ids (:ids result)}
      {:ok? false :error (or (not-empty (str (:error result)))
                             "Could not add occlusion cards.")})))
