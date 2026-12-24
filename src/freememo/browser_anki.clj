(ns freememo.browser-anki
  "The Anki reconcile for the app at `/app/`. The server decides each step, and the page
   of the browser is the one that reaches Anki, because Anki runs on the computer of the
   person. `freememo.anki-reconcile-server` has the plan and each write, so this
   namespace only gives them the shape of a request.

   | Route under /api/web/anki | Takes                                        | Answers                                                |
   |---------------------------|----------------------------------------------|--------------------------------------------------------|
   | GET  unsynced             |                                              | {cards, busy, missing}: the ids of the unsynced cards, and of those that wait for an answer |
   | GET  settings             | `topic`                                      | what the dialog of a document shows                    |
   | POST settings             | `topic` with `header` or `tags`, or `deck`   | {ok}                                                   |
   | POST claim                |                                              | {run}, or {busy} while another run goes                |
   | POST renew                | `run`                                        | {verdict}                                              |
   | POST targets              | `run`                                        | {notes: [[note, kind]], recipe}: what to read in Anki  |
   | POST plan                 | `run`, `digests`, `absent`                   | what each later step does, or {aborted}                |
   | POST write                | `run`, `cards`                               | the notes, the models and the media of one batch       |
   | POST record               | `run`, `notes`, `local`, `done`, `total`     | {verdict}, after it kept the notes of the batch        |
   | POST pull                 | `run`, `pulls`                               | {count, conflicts}                                     |
   | POST deleted              | `run`, `notes`                               | {count}                                                |
   | POST finish               | `run`, `backfill`, `conflicts`, `gone`, `missing` | {success, counts, report}                         |
   | POST release              | `run`, `end`, `error` and the counts         | {released, line}: the closing line of the run          |
   | GET  conflicts            |                                              | {conflicts: [{card, note, kind}], recipe}              |
   | POST conflicts            | `side`, `cards`, `digests`                   | {count}                                                |
   | GET  missing              |                                              | {cards: [{card, kind, text}]}: the cards that the person deleted in Anki |
   | POST missing              | `side` (`delete` or `keep`), `cards`         | {count}                                                |

   Each route takes the token of the browser, or its web session. A step that did not work
   answers {error} with a text for the person. `verdict` is `continue`, `cancel` (the person
   cancelled the run in the Electric app) or `not-owner` (the lease is with another run, or it
   ended). Without `continue`, a step did nothing, but for `record`: the notes of its batch
   are in Anki already.

   THE LEASE is the one of the Electric app (`freememo.anki-lease`), so a run here and a run there
   exclude each other. Its Activity row shows a run of a browser too."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [freememo.anki-fields :as fields]
            [freememo.anki-lease :as lease]
            [freememo.anki-reconcile :as rec]
            [freememo.anki-reconcile-server :as recon]
            [freememo.anki-sync-helpers :as helpers]
            [freememo.anki-sync-server :as sync]
            [freememo.browser-jobs :refer [json-response]]
            [freememo.card-row-label :as card-row-label]
            [freememo.db :as db]
            [freememo.desktop-auth :as desktop-auth]
            [freememo.local-http :as local-http]
            [freememo.settings :as settings]
            [freememo.util :as util]
            [taoensso.telemere :as tel]))

;; ── The request ────────────────────────────────────────────────────

(defn- bad! [] (throw (ex-info "bad request" {::bad true})))
(defn- check [ok? value] (if (ok? value) value (bad!)))
(def ^:private id (partial check integer?))
(def ^:private text (partial check string?))
(defn- ids [value] (mapv id (check sequential? value)))
(defn- by-id
  "A JSON object whose keys are ids, as {id text}."
  [value]
  (into {} (map (fn [[k v]] [(id (parse-long k)) (text v)])) (check map? value)))
(defn- amount [value] (if (nat-int? value) value 0))

(defn- answering
  "A handler. `answer` gets the user id and what `params-of` read, and it gives the body."
  [params-of answer]
  (fn [request]
    (if-let [{:keys [user-id]} (desktop-auth/requester request)]
      (try
        (let [body (answer user-id (params-of request))]
          (if (= ::not-found body)
            (json-response 404 {:error "not-found"})
            (json-response 200 body)))
        (catch clojure.lang.ExceptionInfo e
          (if (::bad (ex-data e)) (json-response 400 {:error "bad-anki"}) (throw e))))
      (json-response 401 {:error "unauthorized"}))))

(def ^:private posted (partial answering desktop-auth/request-params))
(def ^:private asked (partial answering identity))

(defn- of-run
  "A handler of a step of the run `run`. A run with no lease, and one that the person
   cancelled, does nothing. `phase` is what the Activity row then shows, or nil. `step`
   gets the user id, the run and what `read-params` made of the parameters."
  [phase read-params step]
  (posted (fn [user-id {:strs [run] :as params}]
            (let [values (read-params params)
                  verdict (lease/report-progress! user-id (text run) (if phase {:phase phase} {}))]
              (if (= :continue verdict)
                (merge {:verdict verdict} (step user-id run values))
                {:verdict verdict})))))

;; ── The lease ──────────────────────────────────────────────────────

(def claim-handler
  "POST /api/web/anki/claim"
  (posted (fn [user-id _]
            (let [claim (recon/claim-run! user-id nil)]
              (if (= :busy claim) {:busy true} {:run (:run-id claim)})))))

(def renew-handler
  "POST /api/web/anki/renew. A page that lives calls it every 20 s, and before each step that
   changes something in Anki."
  (of-run nil (constantly nil) (constantly nil)))

(def ^:private longest-error 500)

(def release-handler
  "POST /api/web/anki/release. `end` is `done`, `cancelled` or `error`. `counts` are the sums of
   the counts that the steps gave."
  (posted (fn [user-id {:strs [run end error written planned refused counts]}]
            (let [phase (get {"done" :done "cancelled" :cancelled "error" :error} end)
                  error (when (= :error phase) (let [e (text error)] (subs e 0 (min longest-error (count e)))))
                  line (fn [places]
                         (rec/closing-line phase
                           (merge {:written (amount written) :planned (amount planned)
                                   :counts (into {} (map (fn [k] [k (amount (get counts (name k)))]))
                                             [:pulls :tombstones :backfilled :conflicts :missing])}
                             places)))]
              (check some? phase)
              (recon/record-refused! user-id (amount refused))
              {:released (= :released (recon/release-run! user-id (text run) error (line {})))
               :line (line {:decide-at "in Anki Sync" :answer-at "in Anki Sync"})}))))

;; ── The plan ───────────────────────────────────────────────────────

(def ^:private recipe
  "How the page makes the digest of a note, as `anki-digest/anki-digest` does. It has the fields of
   each card kind and the kind for each app-owned model. `:decorations` has the patterns of what a
   push adds to a field."
  {:fields fields/content-field-names
   :kinds helpers/kind-by-model
   :decorations (mapv str fields/push-decoration-patterns)})

(def targets-handler
  "POST /api/web/anki/targets. The note of a deleted card has no kind."
  (of-run nil (constantly nil)
    (fn [user-id _ _]
      (let [{:keys [note-ids kind-by-note]} (recon/scan-targets user-id)]
        {:notes (mapv (juxt identity kind-by-note) note-ids) :recipe recipe}))))

(defn- plan-for-page [{:keys [aborted? write-card-ids pull-kind-by-card pull-versions backfill conflict-card-ids
                              missing-card-ids note-ids-to-delete note-ids-to-drop pull-card-ids]}]
  (if aborted?
    {:aborted true}
    {:aborted false
     :write write-card-ids
     :pull (mapv (fn [card] (let [{:keys [note-id local-digest]} (pull-versions card)]
                              {:card card :note note-id :kind (pull-kind-by-card card) :local local-digest}))
             pull-card-ids)
     :backfill (mapv (fn [{:keys [card-id note-id]}] {:card card-id :note note-id}) backfill)
     :conflicts conflict-card-ids
     :missing missing-card-ids
     :delete note-ids-to-delete
     :gone note-ids-to-drop}))

(def plan-handler
  "POST /api/web/anki/plan. `digests` is {note, digest} of each note that Anki has, and `absent`
   names the others. `aborted` says that Anki has another profile open: the page does nothing."
  (of-run "planning" (fn [{:strs [digests absent]}] [(by-id digests) (set (ids absent))])
    (fn [user-id run [digests absent]]
      (let [plan (plan-for-page (recon/plan user-id digests absent))
            total (count (:write plan))]
        (merge plan
          (when-not (:aborted plan)
            {:verdict (lease/report-progress! user-id run
                        (if (pos? total) {:phase "writing" :done 0 :total total} {:phase "finishing"}))}))))))

;; ── One batch of notes ─────────────────────────────────────────────

(def ^:private stylesheet
  (delay (slurp (io/resource (str "public" helpers/app-anki-css-url)))))

(defn- model-for-page [{:keys [model-name template-name field-names is-cloze front back renames removals]}]
  {:name model-name :template template-name :fields field-names :cloze is-cloze :front front :back back
   :renames renames :removals removals :css @stylesheet})

(defn- note-for-page
  "What the page writes for `card`: `add` is the note of an `addNote`, and a card that is in
   Anki has the parts of its update instead. `media` has the ids of its files."
  [{:keys [settings]} filenames {kind :flashcards/kind card-id :flashcards/id note-id :flashcards/anki_note_id :as card}]
  (try
    (merge {:card card-id :kind kind :media (filterv filenames (helpers/collect-card-media-ids card))}
      (if note-id
        {:note note-id :model (helpers/owned-model-name kind)
         :fields (helpers/build-update-fields card settings filenames)
         :tags (:tags settings) :carry (get helpers/migrate-carry-fields kind [])}
        {:add (helpers/build-note card settings filenames)}))
    (catch Exception e
      (tel/error! {:id ::note-for-page :data {:user-id (:user-id settings) :card-id card-id}} e)
      {:card card-id :error (str "FreeMemo could not build this note: " (.getMessage e))})))

(defn- batch-for-page [user-id {:keys [bundles local-digests]}]
  (let [cards (mapcat :cards bundles)
        kinds (helpers/kinds-to-ensure cards)
        media (db/get-media-info-for-user user-id (into [] (comp (mapcat helpers/collect-card-media-ids) (distinct) (keep parse-long)) cards))
        filenames (into {} (map (fn [[media-id {:keys [mime_type]}]] [(str media-id) (str media-id "." (util/mime->ext mime_type))])) media)]
    {:models (mapv (comp model-for-page helpers/owned-models) (filter kinds helpers/model-order))
     :masks (helpers/io-mask-upload-plan (filter :occlusion-group cards))
     :files filenames
     :notes (into [] (mapcat (fn [bundle] (map #(note-for-page bundle filenames %) (:cards bundle)))) bundles)
     :localDigests local-digests}))

(def write-handler
  "POST /api/web/anki/write. The page writes `masks` and the files of `files` ({media id, name})
   to the media of Anki, and then the notes."
  (of-run nil (fn [{:strs [cards]}] (ids cards))
    (fn [user-id _ cards]
      (let [{:keys [success error] :as bundles} (sync/anki-write-bundles user-id cards)]
        (if success (batch-for-page user-id bundles) {:error error})))))

(def record-handler
  "POST /api/web/anki/record. `notes` has what the page read back from Anki after the write, and
   `local` is the `localDigests` of the batch. A second request with the same notes changes nothing.
   A new note that the page could not read back has no `digest`: its card keeps the id only."
  (posted (fn [user-id {:strs [run notes local done total]}]
            (let [entries (mapv (fn [{:strs [card note digest mod]}]
                                  {:card-id (id card) :note-id (id note) :anki-digest (some-> digest text) :anki-mod mod})
                            (check sequential? notes))
                  {:keys [recorded verdict]} (recon/record-batch! user-id (text run) nil entries (by-id local)
                                               {:phase "writing" :done (id done) :total (id total)})]
              (if (:success recorded) {:verdict verdict} {:verdict verdict :error (:error recorded)})))))

;; ── The end of a run ───────────────────────────────────────────────

(defn- counted [{:keys [verdict success count error conflict-card-ids]}]
  (cond
    verdict {:verdict verdict}
    success (cond-> {:count count} conflict-card-ids (assoc :conflicts conflict-card-ids))
    :else {:error (or error "The server could not save this step.")}))

(def pull-handler
  "POST /api/web/anki/pull. Each of `pulls` is one of the plan, with the `digest` and the `fields`
   of the note as Anki has them now."
  (posted (fn [user-id {:strs [run pulls]}]
            (let [pulls (mapv (fn [{:strs [card note local digest fields]}]
                                {:card (id card) :note (id note) :local (text local) :digest (text digest)
                                 :fields (into {} (map (fn [[k v]] [(keyword k) {:value (text (get v "value")) :order (check int? (get v "order"))}])) (check map? fields))})
                          (check sequential? pulls))
                  by (fn [k f] (into {} (map (juxt k f)) pulls))]
              (counted (recon/finish-request! user-id (text run) nil
                         {:op :pull
                          :card-ids (mapv :card pulls)
                          :versions (by :card (fn [{:keys [note local]}] {:note-id note :local-digest local}))
                          :digests (by :note :digest)
                          :notes (by :note (fn [{:keys [note fields]}] {:noteId note :fields fields}))}))))))

(def deleted-handler
  "POST /api/web/anki/deleted. Anki has none of `notes` any more, so this counts also after the
   lease went."
  (posted (fn [user-id {:strs [run notes]}]
            (counted (recon/finish-request! user-id (text run) nil {:op :deleted :note-ids (ids notes)})))))

(def finish-handler
  "POST /api/web/anki/finish. `gone` has the notes of deleted cards that Anki did not have.
   `missing` has the cards whose note is gone. A page of an older release does not send it."
  (posted (fn [user-id {:strs [run backfill conflicts gone missing]}]
            (let [backfill (mapv (fn [{:strs [card note digest]}] {:card-id (id card) :note-id (id note) :digest (text digest)})
                             (check sequential? backfill))
                  result (recon/finish-run! user-id (text run)
                           {:pull-card-ids [] :pull-versions {} :pull-notes {}
                            :backfill (mapv #(dissoc % :digest) backfill)
                            :digests (into {} (map (juxt :note-id :digest)) backfill)
                            :conflict-card-ids (ids conflicts)
                            :missing-card-ids (some-> missing ids)
                            :finished-note-ids (ids gone)})]
              (if-let [verdict (:verdict result)]
                {:verdict verdict}
                (select-keys result [:success :counts :report]))))))

;; ── The cards, the conflicts and the settings ──────────────────────

(def unsynced-handler
  "GET /api/web/anki/unsynced"
  (asked (fn [user-id _] {:cards (db/list-unsynced-cards user-id) :busy (lease/busy? user-id)
                          :missing (mapv :flashcards/id (db/list-missing-notes user-id))})))

(def missing-handler
  "GET /api/web/anki/missing"
  (asked (fn [user-id _]
           {:cards (mapv (fn [{:flashcards/keys [id kind] :as card}] {:card id :kind kind :text (card-row-label/card-label card)})
                     (db/list-missing-notes user-id))})))

(def answer-missing-handler
  "POST /api/web/anki/missing. The page deletes a card itself when it can, so a person can undo that
   there. `delete` is for the others."
  (posted (fn [user-id {:strs [side cards]}]
            (counted (recon/settle-missing-notes! user-id (ids cards)
                       (or (get {"delete" :delete "keep" :keep} side) (bad!)))))))

(def conflicts-handler
  "GET /api/web/anki/conflicts"
  (asked (fn [user-id _]
           {:conflicts (mapv (fn [[card {:keys [note-id kind]}]] {:card card :note note-id :kind kind})
                         (recon/conflicts-for-resolution user-id))
            :recipe recipe})))

(def resolve-handler
  "POST /api/web/anki/conflicts. `side` is `freememo` or `anki`: the text that stays. The first one
   needs the digest of each note as Anki has it now. The next run carries the choice out."
  (posted (fn [user-id {:strs [side cards digests]}]
            (counted (recon/resolve-conflicts! user-id (ids cards)
                       (or (get {"freememo" :freememo "anki" :anki} side) (bad!))
                       (by-id (or digests {})))))))

(defn- root-of
  "The Source Document of `topic`, if it is one of the account."
  [user-id topic]
  (when (and topic (db/owns-topic? user-id topic)) (db/get-root-topic-id topic)))

(def settings-handler
  "GET /api/web/anki/settings. The header and the tags are those of the Source Document. `preset`
   says that this document has a deck of its own."
  (asked (fn [user-id request]
           (if-let [root (root-of user-id (some-> (local-http/query-param request "topic") parse-long))]
             (let [{:keys [mode preset? deck allow-dupes]} (sync/resolve-modal-prefs user-id root)
                   {:keys [use-header header-text]} (settings/resolve-anki-header user-id root)
                   {:keys [use-tags tags]} (settings/resolve-anki-tags user-id root)]
               {:deck deck :allowDupes (boolean allow-dupes) :preset (boolean (and (= "per-item" mode) preset?))
                :header {:on (boolean use-header) :text (or header-text "")}
                :tags {:on (boolean use-tags) :tags (vec tags)}
                :busy (lease/busy? user-id)})
             ::not-found))))

(def save-settings-handler
  "POST /api/web/anki/settings. The header and the tags go to the Source Document of `topic`. The
   deck is the one of the account."
  (posted (fn [user-id {:strs [topic header tags deck allowDupes]}]
            (let [root (when (or header tags) (root-of user-id (id topic)))
                  on (fn [m] (check boolean? (get m "on")))
                  saved (cond
                          (and (or header tags) (nil? root)) ::not-found
                          header (settings/save-anki-header-for-topic! user-id root (on header) (text (get header "text")))
                          tags (settings/save-anki-tags-for-topic! user-id root (on tags) (mapv text (check sequential? (get tags "tags"))))
                          :else (settings/save-anki-sync-settings user-id
                                  {:deck (check (complement str/blank?) (text deck)) :allow-dupes (check boolean? allowDupes)}))]
              (cond
                (= ::not-found saved) saved
                (:success saved) {:ok true}
                :else {:error (:error saved)})))))
