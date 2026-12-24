(ns freememo.settings
  "Business logic for application settings."
  (:require
   [freememo.db :as db]
   [freememo.ai-tiers :as ai-tiers]
   [freememo.anki-sync-helpers :as anki-helpers]
   [freememo.card-models :as card-models]
   [freememo.config :as config]
   [freememo.fsrs :as fsrs]
   [freememo.input-check :as input]
   [freememo.pre-prompt-mode :as ppm]
   [freememo.transcribe-language :as tlang]
   [taoensso.telemere :as tel]
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.string :as str]))

(def app-base-url
  "Public base URL for self-references (e.g. Anki card source links).
   Override with APP_BASE_URL env."
  (or (System/getenv "APP_BASE_URL") "https://freememo.net"))

;; Setting keys (constants)
(def MODEL "model")
(def CARD_COUNT "card_count")
(def REASONING "reasoning")
(def VERBOSITY "verbosity")
(def CONTEXT_ENABLED "context_enabled")
(def CONTEXT_PAGES "context_pages")
(def ASSISTANT_PDF_WINDOW "assistant_pdf_window")
(def CARD_TYPE "card_type")
(def ACTIVE_TAB "active_tab")
(def ANKI_SCOPE "anki_scope")
(def ANKI_DECK "anki_deck")
(def ANKI_ALLOW_DUPES "anki_allow_dupes")
;; Tags are per-document, in their own rows — see `resolve-anki-tags` below.
;; `anki_use_tags` and `anki_tags` were account-wide keys that
;; `anki-write-bundles` read as a fallback for every document with no preset,
;; which applied one document's tag to the whole collection. Both are gone.
(def ANKI_AUTO_LOAD_MODE "anki_auto_load_mode")
(def LLM_ENABLED "llm_enabled")
(def LAST_DOCUMENT "last_document")
(def PRE_PROMPT_HISTORY "pre_prompt_history")
(def PRE_PROMPT_MODE "pre_prompt_mode")
(def CARD_FONT_SIZE "card_font_size")
(def CODE_BLOCK_FONT_SIZE "code_block_font_size")

;; Whether a link Import follows the page when it finds one already imported.
;; The key `freememo.editor-pane/link-import-navigates?*` reads on the click
;; path; kept here so the two halves cannot name different strings.
(def LINK_IMPORT_NAVIGATES "link_import_navigates")
(def SCAN_DPI "scan_dpi")
(def TRANSCRIBE_LANGUAGE "transcribe_language")
(def VIDEO_TRANSCRIBE_ON_UPLOAD "video_transcribe_on_upload")
(def CARD_GEN_MAX_RETRIES "card_gen_max_retries")
(def PROMPT_SYSTEM "prompt_system")
(def PROMPT_OCR "prompt_ocr")
;; Hex SHA-256 of the default a saved prompt was based on. Written with the
;; prompt, so the Advanced view can say when the default changed under a saved
;; prompt. No topic id, so no settings-key-prefixes entry.
(def PROMPT_SYSTEM_BASE "prompt_system_base")
(def PROMPT_OCR_BASE "prompt_ocr_base")
(def EMAIL_UPDATES "email_updates")
(def THEME "theme")
;; Account-wide, so it carries no topic id and needs no settings-key-prefixes
;; entry (plans/nav-stage-rail.md 1.6.2).
(def NAV_RAIL_KEPT "nav_rail_kept")
;; Account-wide and carries no topic id, like NAV_RAIL_KEPT. Present only as
;; "true"; the Show getting started command deletes the row
;; (plans/getting-started-checklist.md 1.3).
(def GETTING_STARTED_DISMISSED "getting_started_dismissed")
(def ZOTERO_ENABLED "zotero_enabled")
(def CARD_SPLIT "card_split")
(def CARD_TABLE_OPEN "card_table_open")
;; Cards in Hierarchy (plans/supermemo-like-view-of-cards.md D13). Account-wide
;; and carries no topic id, so account transfer needs no prefix entry.
(def CARDS_IN_HIERARCHY "cards_in_hierarchy")
(def ASSISTANT_MODEL "assistant_model")
(def ASSISTANT_REASONING "assistant_reasoning")
(def ASSISTANT_FULL_HEIGHT "assistant_full_height")
;; Account-wide and carries no topic id, so account transfer needs no prefix entry.
(def TRY_BROWSER_APP "try_browser_app")
(def FSRS_RETENTION "fsrs_retention")
(def FSRS_NEW_PER_DAY "fsrs_new_per_day")
(def FSRS_REVIEW_PER_DAY "fsrs_review_per_day")
(def FSRS_FUZZ "fsrs_fuzz")
(def CARD_QUIZ_LLM_GRADING "card_quiz_llm_grading")
(def USE_FACTS_FOR_CARD_GENERATION "use_facts_for_card_generation")
(def KG_DEDUP_ENABLED "kg_dedup_enabled")
(def KG_DEDUP_FLAT_TRIGRAM "kg_dedup_flat_trigram")
(def KG_DEDUP_OBJECT_TRIGRAM "kg_dedup_object_trigram")
(def KG_DEDUP_CONTAINMENT "kg_dedup_containment")
; Per-document page keys are dynamic: (str "last_page_" doc-id)
; The per-PDF fit key is dynamic too: (str "pdf_fit_" doc-id)

(def kg-default-model-id
  "Default model for every knowledge-graph step when the user has no saved
   selection (product decision — a cheap, fast model for high-volume KG work).
   Gemini 3 Flash until it retired from the picker on 2026-09-23."
  "gemini-3.8-flash")

(def kg-model-steps
  "Per-step KG model knobs — the single source for both resolution
   (get/save-kg-model) and the Settings selectors; order = display order.
   :step is the id threaded through kg-llm/resolve-model+gate!; :setting is the
   db/get-setting key."
  [{:step :extract     :setting "kg_extract_model"            :label "Fact extraction (distill)"}
   {:step :link        :setting "kg_link_model"               :label "Entity linking"}
   {:step :atomic      :setting "kg_atomic_question_model"    :label "Atomic questions"}
   {:step :synthesis   :setting "kg_synthesis_question_model" :label "Synthesis questions"}
   {:step :grade       :setting "kg_grade_model"              :label "Answer grading"}
   {:step :fact-select :setting "kg_fact_select_model"        :label "Fact selection (cards)"}])

(def ^:private kg-step->setting
  (into {} (map (juxt :step :setting)) kg-model-steps))

;; ── AI levels ────────────────────────────────────────────────────────────────
;;
;; freememo.ai-tiers owns the data. These fns read and write the rows. Every
;; getter below that a level controls asks `level-value` first, and falls back
;; to the task's own row only when the task is `custom` (or the preset names a
;; model this deployment does not allow).

(defn get-ai-tiers
  "{task level} for every AI task, from one query.
   Post: every task in ai-tiers/tasks maps to a named level or \"custom\"."
  [user-id]
  (let [rows (db/get-settings user-id (ai-tiers/all-keys))]
    (into {} (map (juxt identity #(ai-tiers/task-level rows %))) ai-tiers/tasks)))

(defn get-ai-tier
  "`task`'s level. Post: a named level or \"custom\"."
  [user-id task]
  (let [rows (db/get-settings user-id
               (vec (concat [(ai-tiers/level-key task)]
                       (ai-tiers/task-settings task)
                       (ai-tiers/legacy-settings task))))]
    (ai-tiers/task-level rows task)))

(defn- level-value
  "The value `task`'s named level gives settings key `k`, or nil when the task
   is custom."
  [user-id task k]
  (ai-tiers/preset-value task (get-ai-tier user-id task) k))

(defn save-ai-tier
  "Set one task's level.
   Pre: `task` ∈ ai-tiers/tasks and `level` a named level (else rejected —
   caller bug). Post: {:success true} or {:success false :error}."
  [user-id task level]
  (if-not (and (some #{task} ai-tiers/tasks) (ai-tiers/level? level))
    {:success false :error (str "Unknown level " level " for " task)}
    (try
      (db/set-setting user-id (ai-tiers/level-key task) level)
      {:success true}
      (catch Exception e
        (tel/error! {:id ::save-ai-tier} e)
        {:success false :error "Failed to save the level"}))))

(defn save-ai-tier-all
  "Set every task to one level, in one transaction — Simple's single choice.
   Pre: `level` a named level. Post: {:success true} or {:success false :error}."
  [user-id level]
  (if-not (ai-tiers/level? level)
    {:success false :error (str "Unknown level " level)}
    (try
      (db/set-settings! user-id
        (into {} (map (fn [task] [(ai-tiers/level-key task) level])) ai-tiers/tasks))
      {:success true}
      (catch Exception e
        (tel/error! {:id ::save-ai-tier-all} e)
        {:success false :error "Failed to save the level"}))))

(defn- write-setting!
  "Write settings key `k`. When a level controls `k` and the task is on a named
   level, first copy that level's values into the task's rows and mark the task
   custom, all in one transaction. So an edit in Advanced changes the one value
   the user touched: every other setting of the task keeps the value the level
   was giving it, rather than falling back to whatever row it held before.

   The same write also stores every level that was only implied — a task with no
   level row reads the default, or custom from its rows. Without that, writing
   the shared `reasoning` row for cards would turn a default assistant custom
   (see ai-tiers/legacy-settings)."
  [user-id k v]
  (if-let [task (ai-tiers/task-of-setting k)]
    (let [rows (db/get-settings user-id (ai-tiers/all-keys))
          implied (into {}
                    (keep (fn [t]
                            (let [lk (ai-tiers/level-key t)]
                              (when-not (get rows lk)
                                [lk (ai-tiers/task-level rows t)]))))
                    ai-tiers/tasks)
          level (ai-tiers/task-level rows task)]
      (db/set-settings! user-id
        (merge implied
               (get-in ai-tiers/presets [task level])
               {(ai-tiers/level-key task) ai-tiers/custom
                k v})))
    (db/set-setting user-id k v)))

(defn get-email-updates [user-id]
  (= "true" (db/get-setting user-id EMAIL_UPDATES)))

(defn save-email-updates [user-id value]
  (try
    (db/set-setting user-id EMAIL_UPDATES (str (boolean value)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-email-updates} e)
      {:success false :error "Failed to save email updates preference"})))

(defn get-try-browser-app
  "Whether Settings shows the account a link to the browser app at `/app/`."
  [user-id]
  (= "true" (db/get-setting user-id TRY_BROWSER_APP)))

(defn save-try-browser-app [user-id value]
  (try
    (db/set-setting user-id TRY_BROWSER_APP (str (boolean value)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-try-browser-app} e)
      {:success false :error "Failed to save the beta version setting"})))

(defn get-video-transcribe-on-upload
  "Whether an uploaded video is transcribed as part of its pipeline (§15.3 1.2).

   Absent ⇒ TRUE: transcription is the default, so a user who has never touched
   the checkbox gets the behaviour that shipped before it existed. The nil-is-true
   shape is `get-llm-enabled`'s.

   Post: boolean. Governs ONLY the upload path — the Transcribe button always
   passes true, so this can never make that button a no-op."
  [user-id]
  (let [v (db/get-setting user-id VIDEO_TRANSCRIBE_ON_UPLOAD)]
    (or (nil? v) (= "true" v))))

(defn save-video-transcribe-on-upload
  "Persist the upload-time transcription default (§15.3 1.3).

   Pre:  `value` is truthy or falsey — anything, coerced by `boolean`.
   Post: {:success true}, or {:success false :error S} with the exception logged.
   Bumps nothing: the modal seeds its checkbox once at mount and drives display
   from a local atom, exactly as the transcription-language field does. A
   reactivity bump here would buy a re-read no one performs."
  [user-id value]
  (try
    (db/set-setting user-id VIDEO_TRANSCRIBE_ON_UPLOAD (str (boolean value)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-video-transcribe-on-upload} e)
      {:success false :error "Failed to save the transcription preference"})))

(defn get-openrouter-api-key
  "Resolve the OpenRouter key — the single provider key for OCR, card generation,
   and transcription (topology A1). The platform key serves both official and
   self-host; self-host operators set :secrets :platform-openrouter-api-key (or
   env PLATFORM_OPENROUTER_API_KEY). `user-id` is accepted for a future per-user
   BYOK path.
   Post: the key string, or nil when unconfigured (caller refuses the action)."
  [_user-id]
  (config/platform-openrouter-api-key))

(defn get-openrouter-key-status
  "Whether the OpenRouter key is configured, for the settings + home UI. There is
   no per-user BYOK — a single operator-set key backs both modes.
   Post: {:source :platform :configured? bool}."
  [user-id]
  {:source :platform
   :configured? (some? (get-openrouter-api-key user-id))})

(defn card-model-ids
  "Card-generation model :ids a user may pick (single source of truth for the
   resolver + picker). Credits-mode: config/card-model-allowlist when non-empty,
   else all registry ids (an unset allow-list means \"no restriction\"). Self-host:
   all registry ids.
   Post: a non-empty vector of registry ids (registry is never empty)."
  []
  (let [all (mapv :id card-models/registry)]
    (if (config/credits-enabled?)
      (let [allow (config/card-model-allowlist)]
        (if (seq allow) (vec allow) all))
      all)))

(defn get-model
  "Effective card-generation model :id for a user.
   Precedence among allowed ids: the Flashcards level's model → per-user saved
   id → prod default (!prod-model in
   credits mode) or registry default → first allowed. Mirrors
   `ocr/effective-ocr-model`; !prod-model is now the default, not a hard pin.
   Post: an :id present in (card-model-ids)."
  [user-id]
  (let [allowed (card-model-ids)
        level-id (level-value user-id :cards MODEL)
        saved (card-models/effective-id (db/get-setting user-id MODEL))
        default (if (config/credits-enabled?)
                  (or @config/!prod-model card-models/default-id)
                  card-models/default-id)]
    (cond
      (some #{level-id} allowed) level-id
      (some #{saved} allowed) saved
      (some #{default} allowed) default
      :else (first allowed))))

(def assistant-default-model-id
  "Default assistant model when the user has no saved selection. Distinct from
   card-models/default-id (the card-generation default) by product decision.
   Gemini 3 Flash until it retired from the picker on 2026-09-23."
  "gemini-3.8-flash")

(defn assistant-model-ids
  "Model :ids the Reading Assistant may use: (card-model-ids) filtered to the
   models that read images (card-models/image-input?, ADR 0008), in the same
   order. Feeds the assistant picker in Settings and `get-assistant-model`.
   Post: a vector, a subset of (card-model-ids). Empty only when a credits
   allow-list names no image-input model."
  []
  (filterv card-models/image-input? (card-model-ids)))

(defn get-assistant-model
  "Effective assistant-chat model :id for a user: the Reading assistant level's
   model if allowed, else saved id if allowed, else assistant-default-model-id
   if allowed, else the first allowed id. Allowed means in
   (assistant-model-ids), so a level's model or a saved id that cannot read
   images falls through to the default, as a retired id does.
   Post: an :id present in (assistant-model-ids), or
   assistant-default-model-id when that list is empty."
  [user-id]
  (let [allowed (assistant-model-ids)
        level-id (level-value user-id :assistant ASSISTANT_MODEL)
        saved (card-models/effective-id (db/get-setting user-id ASSISTANT_MODEL))]
    (cond
      (some #{level-id} allowed) level-id
      (some #{saved} allowed) saved
      (some #{assistant-default-model-id} allowed) assistant-default-model-id
      :else (or (first allowed) assistant-default-model-id))))

(defn card-model-choices
  "[[id label] …] for the allowed card-generation models, feeding the A1-select
   pickers (card-models is server-only, so options are built here and shipped as
   data). Post: non-empty vec; every id ∈ (card-model-ids)."
  []
  (let [labels (into {} (map (juxt :id :label)) card-models/registry)]
    (mapv (fn [id] [id (labels id id)]) (card-model-ids))))

(defn get-kg-model
  "Effective model :id for KG pipeline `step`. The level's model if allowed
   (:grade belongs to Quiz grading, the other steps to Knowledge graph), else
   saved id if ∈ (card-model-ids),
   else kg-default-model-id if allowed, else first allowed.
   Pre:  step ∈ (map :step kg-model-steps) — else caller bug.
   Post: an :id ∈ (card-model-ids); never nil."
  [user-id step]
  (let [setting (or (kg-step->setting step)
                    (throw (ex-info (str "Unknown KG model step: " step) {:step step})))
        allowed (card-model-ids)
        level-id (level-value user-id
                   (ai-tiers/task-of-setting setting) setting)
        saved (card-models/effective-id (db/get-setting user-id setting))]
    (cond
      (some #{level-id} allowed) level-id
      (some #{saved} allowed) saved
      (some #{kg-default-model-id} allowed) kg-default-model-id
      :else (first allowed))))

(defn kg-model-step-choices
  "[[step-keyword label] …] in display order — ships the KG step list + labels
   to the Settings UI (kg-model-steps is server-only)."
  []
  (mapv (juxt :step :label) kg-model-steps))

(defn get-card-count [user-id]
  (try
    (Integer/parseInt (or (db/get-setting user-id CARD_COUNT) "2"))
    (catch Exception e
      (tel/error! {:id ::get-card-count} e)
      2)))

(defn get-reasoning
  "Reasoning effort for card generation."
  [user-id]
  (or (level-value user-id :cards REASONING)
      (db/get-setting user-id REASONING)
      "low"))

(defn get-assistant-reasoning
  "Reasoning effort for the reading assistant. A custom assistant with no row of
   its own reads the card setting, because both lanes shared that one setting
   before levels existed."
  [user-id]
  (or (level-value user-id :assistant ASSISTANT_REASONING)
      (db/get-setting user-id ASSISTANT_REASONING)
      (db/get-setting user-id REASONING)
      "low"))

(defn get-verbosity [user-id]
  (or (db/get-setting user-id VERBOSITY) "low"))

(defn get-context-enabled [user-id]
  (try
    (= "true" (or (db/get-setting user-id CONTEXT_ENABLED) "true"))
    (catch Exception e
      (tel/error! {:id ::get-context-enabled} e)
      true)))

(defn get-context-pages [user-id]
  (try
    (Integer/parseInt (or (db/get-setting user-id CONTEXT_PAGES) "1"))
    (catch Exception e
      (tel/error! {:id ::get-context-pages} e)
      1)))

(defn get-assistant-pdf-window
  "Pages before AND after the current PDF page the assistant reads as context.
   Default 20. Post: integer in [0,50] (clamped defensively on read)."
  [user-id]
  (try
    (let [v (Integer/parseInt (or (db/get-setting user-id ASSISTANT_PDF_WINDOW) "20"))]
      (max 0 (min 50 v)))
    (catch Exception e
      (tel/error! {:id ::get-assistant-pdf-window} e)
      20)))

(defn get-active-tab [user-id]
  (try
    (let [raw (db/get-setting user-id ACTIVE_TAB)
          valid #{"home" "settings" "library" "import" "learn" "queue" "status" "help"}]
      (if (valid raw)
        (keyword raw)
        (case raw
          "pdf" :library
          "contents" :library
          "workspace" :learn
          :home)))
    (catch Exception e
      (tel/error! {:id ::get-active-tab} e)
      :home)))

(defn get-card-type [user-id]
  (try
    (or (db/get-setting user-id CARD_TYPE) "basic")
    (catch Exception e
      (tel/error! {:id ::get-card-type} e)
      "basic")))

(defn get-llm-enabled
  "Whether AI features show for `user-id`."
  [user-id]
  (let [v (db/get-setting user-id LLM_ENABLED)]
    (or (nil? v) (= "true" v))))

(defn save-llm-enabled [user-id value]
  (try
    (db/set-setting user-id LLM_ENABLED (str (boolean value)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-llm-enabled} e)
      {:success false :error "Failed to save LLM enabled"})))

(defn get-use-facts-for-card-generation
  "Return the account default for fact-aware card generation.
   An absent setting keeps the existing behavior enabled."
  [user-id]
  (let [v (db/get-setting user-id USE_FACTS_FOR_CARD_GENERATION)]
    (or (nil? v) (= "true" v))))

(defn save-use-facts-for-card-generation [user-id value]
  (try
    (db/set-setting user-id USE_FACTS_FOR_CARD_GENERATION (str (boolean value)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-use-facts-for-card-generation} e)
      {:success false :error "Failed to save the fact usage setting"})))

(defn normalize-scope
  "Map any stored/legacy Anki-sync scope value to a current key:
   'self' | 'subtree' | 'document'. Legacy 'Current Page' → 'self',
   'Entire Doc' → 'document'; nil/unknown → 'self' (narrowest default)."
  [v]
  (case v
    ("self" "subtree" "document") v
    "Current Page" "self"
    "Entire Doc"   "document"
    "self"))

(defn get-anki-scope [user-id]
  (normalize-scope (db/get-setting user-id ANKI_SCOPE)))

(defn get-anki-deck [user-id]
  (db/get-setting user-id ANKI_DECK))

(defn get-anki-allow-dupes [user-id]
  (= "true" (or (db/get-setting user-id ANKI_ALLOW_DUPES) "false")))

(defn get-anki-auto-load-mode
  "Returns one of \"per-item\", \"global\", or \"none\". Defaults to \"per-item\"."
  [user-id]
  (let [v (db/get-setting user-id ANKI_AUTO_LOAD_MODE)]
    (if (#{"per-item" "global" "none"} v) v "per-item")))

(defn save-anki-auto-load-mode [user-id value]
  (try
    (when-not (#{"per-item" "global" "none"} value)
      (throw (Exception. "Invalid auto-load mode")))
    (db/set-setting user-id ANKI_AUTO_LOAD_MODE value)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-anki-auto-load-mode} e)
      {:success false :error "Failed to save auto-load mode"})))

;; Save functions with validation
(defn save-model
  "Persist a card-generation model selection. Pre: `value` is a card-models :id
   (else rejected — caller bug). Post: MODEL setting stored, or {:success false}."
  [user-id value]
  (if-not (card-models/resolve-model value)
    {:success false :error (str "Unknown card model: " value)}
    (try
      (write-setting! user-id MODEL value)
      {:success true}
      (catch Exception e
        (tel/error! {:id ::save-model} e)
        {:success false :error "Failed to save model"}))))

(defn save-assistant-model
  "Persist an assistant model selection. Pre: `value` is a card-models :id that
   reads images (else rejected — caller bug, the picker offers only those).
   Post: ASSISTANT_MODEL stored, or {:success false}."
  [user-id value]
  (if-not (card-models/image-input? value)
    {:success false :error (str "Unknown assistant model: " value)}
    (try
      (write-setting! user-id ASSISTANT_MODEL value)
      {:success true}
      (catch Exception e
        (tel/error! {:id ::save-assistant-model} e)
        {:success false :error "Failed to save assistant model"}))))

(defn get-assistant-full-height
  "Whether the Viewer assistant spans the content and card-table rows."
  [user-id]
  (= "true" (db/get-setting user-id ASSISTANT_FULL_HEIGHT)))

(defn save-assistant-full-height
  "Save the Viewer assistant height preference."
  [user-id full-height?]
  (try
    (db/set-setting user-id ASSISTANT_FULL_HEIGHT (str (boolean full-height?)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-assistant-full-height} e)
      {:success false :error "Failed to save the assistant panel layout"})))

(defn save-kg-model
  "Persist a KG step model selection. Pre: `step` known and `value` a
   card-models :id (else rejected — caller bug). Post: the step's setting
   stored, or {:success false}."
  [user-id step value]
  (let [setting (kg-step->setting step)]
    (cond
      (nil? setting)
      {:success false :error (str "Unknown KG model step: " step)}
      (not (card-models/resolve-model value))
      {:success false :error (str "Unknown model: " value)}
      :else
      (try
        (write-setting! user-id setting value)
        {:success true}
        (catch Exception e
          (tel/error! {:id ::save-kg-model} e)
          {:success false :error "Failed to save KG model"})))))

(defn save-reasoning [user-id value]
  (try
    (write-setting! user-id REASONING value)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-reasoning} e)
      {:success false :error "Failed to save reasoning"})))

(defn save-assistant-reasoning [user-id value]
  (try
    (write-setting! user-id ASSISTANT_REASONING value)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-assistant-reasoning} e)
      {:success false :error "Failed to save reasoning"})))

(defn save-verbosity [user-id value]
  (try
    (db/set-setting user-id VERBOSITY value)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-verbosity} e)
      {:success false :error "Failed to save verbosity"})))

(defn save-context-enabled [user-id value]
  (try
    (db/set-setting user-id CONTEXT_ENABLED (str value))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-context-enabled} e)
      {:success false :error "Failed to save context enabled"})))

(defn save-context-pages [user-id value]
  (try
    (let [parsed (Integer/parseInt (str value))
          clamped (max 1 (min 10 parsed))] ; Enforce 1-10 range
      (db/set-setting user-id CONTEXT_PAGES (str clamped))
      {:success true})
    (catch Exception e
      (tel/error! {:id ::save-context-pages} e)
      {:success false :error "Failed to save context pages"})))

(defn save-assistant-pdf-window [user-id value]
  (try
    (let [parsed (Integer/parseInt (str value))
          clamped (max 0 (min 50 parsed))] ; Enforce 0-50 range
      (db/set-setting user-id ASSISTANT_PDF_WINDOW (str clamped))
      {:success true})
    (catch Exception e
      (tel/error! {:id ::save-assistant-pdf-window} e)
      {:success false :error "Failed to save assistant PDF context"})))

(defn save-card-type [user-id value]
  (try
    (when-not (#{"basic" "cloze" "overlapping"} value)
      (throw (Exception. "Invalid card type")))
    (db/set-setting user-id CARD_TYPE value)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-card-type} e)
      {:success false :error "Failed to save card type"})))

(defn save-active-tab [user-id tab]
  (try
    (db/set-setting user-id ACTIVE_TAB (name tab))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-active-tab} e)
      {:success false :error "Failed to save active tab"})))

(defn save-card-count [user-id value]
  (try
    (let [parsed (Integer/parseInt (str value))
          clamped (max 1 (min 20 parsed))] ; Enforce 1-20 range
      (db/set-setting user-id CARD_COUNT (str clamped))
      {:success true})
    (catch Exception e
      (tel/error! {:id ::save-card-count} e)
      {:success false :error "Failed to save card count"})))

(defn get-generate-settings
  "The four settings a Generate action reads, in the shape of
   `freememo.gen-settings/defaults`."
  [user-id]
  {:count (get-card-count user-id)
   :kind (get-card-type user-id)
   :context? (get-context-enabled user-id)
   :context-pages (get-context-pages user-id)})

(defn save-generate-settings!
  "Save every key of a `freememo.gen-settings` map.
   Post: {:success true} when all four saves succeeded, else the first error."
  [user-id {card-count :count :keys [kind context? context-pages]}]
  (let [results [(save-card-count user-id card-count)
                 (save-card-type user-id kind)
                 (save-context-enabled user-id (boolean context?))
                 (save-context-pages user-id context-pages)]]
    (or (first (remove :success results)) {:success true})))

(defn get-last-document [user-id]
  (try
    (when-let [v (db/get-setting user-id LAST_DOCUMENT)]
      (let [n (parse-long v)]
        (when (and n (pos? n)) n)))
    (catch Exception _ nil)))

(defn save-last-document [user-id doc-id]
  (try
    (db/set-setting user-id LAST_DOCUMENT (str doc-id))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-last-document} e)
      {:success false})))

(defn get-last-page [user-id doc-id]
  (try
    (let [v (db/get-setting user-id (str "last_page_" doc-id))]
      (if v (max 1 (Integer/parseInt v)) 1))
    (catch Exception _ 1)))

(defn save-last-page [user-id doc-id page]
  (try
    (db/set-setting user-id (str "last_page_" doc-id) (str page))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-last-page} e)
      {:success false})))

(defn get-pdf-layout [user-id doc-id]
  (try
    (or (db/get-setting user-id (str "pdf_layout_" doc-id)) "left-right")
    (catch Exception _ "left-right")))

(defn save-pdf-layout [user-id doc-id layout]
  (try
    (db/set-setting user-id (str "pdf_layout_" doc-id) layout)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-pdf-layout} e)
      {:success false})))

;; Each PDF stores the fit it opens at: "page-width" or "page-fit". The toolbar's
;; fit toggle is the only writer. A numeric zoom is not stored, so a document
;; zoomed to 150% opens at its last chosen fit.
(def pdf-fits #{"page-width" "page-fit"})
(def default-pdf-fit "page-width")

(defn get-pdf-fit [user-id doc-id]
  (try
    (let [v (db/get-setting user-id (str "pdf_fit_" doc-id))]
      (if (contains? pdf-fits v) v default-pdf-fit))
    (catch Exception _ default-pdf-fit)))

(defn save-pdf-fit [user-id doc-id fit]
  (if-not (contains? pdf-fits fit)
    {:success false :error (str "Unknown PDF fit: " fit)}
    (try
      (db/set-setting user-id (str "pdf_fit_" doc-id) fit)
      {:success true}
      (catch Exception e
        (tel/error! {:id ::save-pdf-fit} e)
        {:success false :error "Failed to save PDF fit"}))))

;; Each supported document stores one focus-reader flag. Read the old PDF key
;; as a fallback so existing PDF preferences continue to work.
(defn get-focus-reader [user-id doc-id]
  (try
    (= "true" (or (db/get-setting user-id (str "focus_reader_" doc-id))
                   (db/get-setting user-id (str "pdf_focus_" doc-id))))
    (catch Exception _ false)))

(defn save-focus-reader [user-id doc-id focus?]
  (try
    (db/set-setting user-id (str "focus_reader_" doc-id) (str (boolean focus?)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-focus-reader} e)
      {:success false})))

;; Each document with a source pane stores one hidden-editor flag
;; (plans/editor-pane-toggle.md). `doc-id` is the PDF root on a PDF — the
;; focus-reader scope, because the two flags exclude each other — and the
;; document root otherwise. A missing row means the editor shows.
(defn get-editor-hidden [user-id doc-id]
  (try
    (= "true" (db/get-setting user-id (str "editor_hidden_" doc-id)))
    (catch Exception _ false)))

(defn save-editor-hidden [user-id doc-id hidden?]
  (try
    (db/set-setting user-id (str "editor_hidden_" doc-id) (str (boolean hidden?)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-editor-hidden} e)
      {:success false})))

;; Each repo Markdown file stores how the code pane shows it: "rendered" or
;; "source" (plans/markdown-rendered-code-pane.md §3). Unset reads "rendered".
(def code-views #{"rendered" "source"})
(def default-code-view "rendered")

(defn get-code-view [user-id topic-id]
  (try
    (let [v (db/get-setting user-id (str "code_view_" topic-id))]
      (if (contains? code-views v) v default-code-view))
    (catch Exception _ default-code-view)))

(defn save-code-view [user-id topic-id view]
  (if-not (contains? code-views view)
    {:success false :error (str "Unknown code view: " view)}
    (try
      (db/set-setting user-id (str "code_view_" topic-id) view)
      {:success true}
      (catch Exception e
        (tel/error! {:id ::save-code-view} e)
        {:success false :error "Failed to save the view"}))))

;; Per-PDF quick-text-extraction engine: "client" (PDF.js) | "remote" (PDFBox).
;; nil = unset → Copy-text runs both and shows the compare modal.
(defn get-extract-style [user-id doc-id]
  (db/get-setting user-id (str "extract_style_" doc-id)))

;; Document options saves its fields as the user types. Each keystroke during a
;; save restarts that save's e/Offload, which interrupts the thread. The JDBC
;; pool then throws, and Hikari sets the interrupt flag again before it does.
(defn- cancelled?
  "True when an e/Offload cancelled the save running on this thread. A
   cancelled save is not a failure, so the save fns below do not log it."
  []
  (.isInterrupted (Thread/currentThread)))

(defn save-extract-style [user-id doc-id style]
  (try
    (db/set-setting user-id (str "extract_style_" doc-id) style)
    {:success true}
    (catch Exception e
      (when-not (cancelled?) (tel/error! {:id ::save-extract-style} e))
      {:success false :error "Failed to save extraction style"})))

;; Per-document model overrides (card_model_<root>, assistant_model_<root>,
;; ocr_model_<root>) were removed on 2026-09-23: a task's level, or the user's
;; own Advanced setting, now decides the model for every document. Rows written
;; before stay in the table, unread. account-import still remaps their keys, so
;; an archive that carries them imports cleanly.

(defn get-learning-goal
  "Per-document learning goal — the learner's reason for studying this document,
   keyed by root-topic-id. nil/\"\" when unset. Grounds the Socratic assistant and
   card generation."
  [user-id root-topic-id]
  (db/get-setting user-id (str "goal_" root-topic-id)))

(defn save-learning-goal
  "Persist the per-document learning goal (root-topic-id). `value` is free text;
   \"\" clears it. Rejects text over 2000 chars (the UI caps input at the same).
   Pre:  root-topic-id owned by user-id (settings are per-user-keyed regardless).
   Post: setting stored, or {:success false :error}."
  [user-id root-topic-id value]
  (let [v (str/trim (or value ""))]
    (if (> (count v) 2000)
      {:success false :error "Learning goal is too long (max 2000 characters)."}
      (try
        (db/set-setting user-id (str "goal_" root-topic-id) v)
        {:success true}
        (catch Exception e
          (when-not (cancelled?) (tel/error! {:id ::save-learning-goal} e))
          {:success false :error "Failed to save learning goal"})))))

(defn get-use-facts-for-document
  "Return the raw per-document override: true, false, or nil for the account default."
  [user-id root-topic-id]
  (case (db/get-setting user-id (str "use_facts_for_card_generation_" root-topic-id))
    "true" true
    "false" false
    nil))

(defn save-use-facts-for-document
  "Save a per-document fact usage override. A nil value clears the override."
  [user-id root-topic-id value]
  (try
    (db/set-setting user-id (str "use_facts_for_card_generation_" root-topic-id)
      (case value true "true" false "false" ""))
    {:success true}
    (catch Exception e
      (when-not (cancelled?) (tel/error! {:id ::save-use-facts-for-document} e))
      {:success false :error "Failed to save the document fact usage setting"})))

(defn effective-use-facts-for-card-generation
  "Use the document override when present. Otherwise, use the account default."
  [user-id root-topic-id]
  (let [per-doc (get-use-facts-for-document user-id root-topic-id)]
    (if (some? per-doc)
      per-doc
      (get-use-facts-for-card-generation user-id))))

;; User's global default OCR model (an :id from freememo.ocr-models/registry).
;; nil = unset → registry default.
(defn get-ocr-model-default
  "The Page scanning level's OCR model, else the user's own row, else nil."
  [user-id]
  (or (level-value user-id :scan "ocr_model_default")
      (db/get-setting user-id "ocr_model_default")))

(defn save-ocr-model-default [user-id model-id]
  (try
    (write-setting! user-id "ocr_model_default" model-id)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-ocr-model-default} e)
      {:success false :error "Failed to save default OCR model"})))

;; Per-document pane open/closed state. Keys: "hierarchy_open_<root-id>",
;; "pins_open_<root-id>". State is shared across every topic in the same
;; document tree (PDF root + pages + extracts) so collapsing the panel on
;; one page persists when navigating to a sibling page. Missing key →
;; default open (true).
(defn- pane-scope-id
  "Resolves the topic-id under which pane state is keyed: the document root
   (topmost ancestor via parent_id), or `topic-id` itself when the ancestor
   walk yields nil (orphan / unknown row)."
  [topic-id]
  (or (db/get-root-topic-id topic-id) topic-id))

(defn get-hierarchy-open
  "A missing key reads as `default-open?`, which is true unless the caller
   passes one. A phone passes false, because an open panel covers its document."
  ([user-id topic-id] (get-hierarchy-open user-id topic-id true))
  ([user-id topic-id default-open?]
   (try
     (let [v (db/get-setting user-id (str "hierarchy_open_" (pane-scope-id topic-id)))]
       (if (nil? v) default-open? (= v "true")))
     (catch Exception _ default-open?))))

(defn save-hierarchy-open [user-id topic-id open?]
  (try
    (db/set-setting user-id (str "hierarchy_open_" (pane-scope-id topic-id)) (str (boolean open?)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-hierarchy-open} e)
      {:success false})))

(defn get-pins-open
  "A missing key reads as `default-open?`, as in `get-hierarchy-open`."
  ([user-id topic-id] (get-pins-open user-id topic-id true))
  ([user-id topic-id default-open?]
   (try
     (let [v (db/get-setting user-id (str "pins_open_" (pane-scope-id topic-id)))]
       (if (nil? v) default-open? (= v "true")))
     (catch Exception _ default-open?))))

(defn save-pins-open [user-id topic-id open?]
  (try
    (db/set-setting user-id (str "pins_open_" (pane-scope-id topic-id)) (str (boolean open?)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-pins-open} e)
      {:success false})))

;; Per-document pane widths in pixels. Keys: "hierarchy_width_<root-id>",
;; "pins_width_<root-id>", scoped like the open/closed state above. Missing or
;; unparseable value → panel default.
(defn- get-pane-width [user-id topic-id key-prefix default-px]
  (try
    (let [v (db/get-setting user-id (str key-prefix (pane-scope-id topic-id)))]
      (if v (Long/parseLong v) default-px))
    (catch Exception _ default-px)))

(defn- save-pane-width [user-id topic-id key-prefix px error-id]
  (try
    (db/set-setting user-id (str key-prefix (pane-scope-id topic-id)) (str (long px)))
    {:success true}
    (catch Exception e
      (tel/error! {:id error-id} e)
      {:success false})))

(defn get-hierarchy-width [user-id topic-id]
  (get-pane-width user-id topic-id "hierarchy_width_" 280))

(defn save-hierarchy-width [user-id topic-id px]
  (save-pane-width user-id topic-id "hierarchy_width_" px ::save-hierarchy-width))

(defn get-pins-width [user-id topic-id]
  (get-pane-width user-id topic-id "pins_width_" 180))

(defn save-pins-width [user-id topic-id px]
  (save-pane-width user-id topic-id "pins_width_" px ::save-pins-width))

;; The assistant keeps the former right-panel open and width keys. This preserves
;; each user's layout after Pins moves to the left panel.
(defn get-assistant-open
  ([user-id topic-id] (get-pins-open user-id topic-id))
  ([user-id topic-id default-open?] (get-pins-open user-id topic-id default-open?)))

(defn save-assistant-open [user-id topic-id open?]
  (save-pins-open user-id topic-id open?))

(defn get-assistant-width [user-id topic-id]
  (get-pane-width user-id topic-id "pins_width_" 360))

(defn save-assistant-width [user-id topic-id px]
  (save-pins-width user-id topic-id px))

(def left-panel-tabs #{"hierarchy" "pins"})

(defn get-left-panel-tab
  "Get the saved left-panel tab. The default is Hierarchy."
  [user-id topic-id]
  (try
    (let [value (db/get-setting user-id
                  (str "left_panel_tab_" (pane-scope-id topic-id)))]
      (if (left-panel-tabs value) value "hierarchy"))
    (catch Exception _ "hierarchy")))

(defn save-left-panel-tab
  "Save the left-panel tab for a document."
  [user-id topic-id tab]
  (try
    (db/set-setting user-id (str "left_panel_tab_" (pane-scope-id topic-id))
      (if (left-panel-tabs tab) tab "hierarchy"))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-left-panel-tab} e)
      {:success false :error "Failed to save the left panel tab"})))

(def right-panel-tabs #{"assistant" "poem"})

(defn get-right-panel-tab
  "Get the saved right-panel tab. The default is Assistant, which is the only
   tab a non-poem topic has.

   Mirrors get-left-panel-tab, including its key shape: the prefix
   \"right_panel_tab_\" is listed in account-import's settings-key-prefixes, so
   an account transfer remaps the topic id inside it rather than carrying a
   pointer at another user's topic."
  [user-id topic-id]
  (try
    (let [value (db/get-setting user-id
                  (str "right_panel_tab_" (pane-scope-id topic-id)))]
      (if (right-panel-tabs value) value "assistant"))
    (catch Exception _ "assistant")))

(defn save-right-panel-tab
  "Save the right-panel tab for a document."
  [user-id topic-id tab]
  (try
    (db/set-setting user-id (str "right_panel_tab_" (pane-scope-id topic-id))
      (if (right-panel-tabs tab) tab "assistant"))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-right-panel-tab} e)
      {:success false :error "Failed to save the right panel tab"})))

(defn add-to-history [history new-prompt]
  (->> (cons new-prompt history)
    (distinct)
    (take 50)
    (vec)))

(defn get-pre-prompt-history [user-id]
  (try
    (let [raw (db/get-setting user-id PRE_PROMPT_HISTORY)]
      (if (seq raw)
        (vec (remove str/blank? (str/split-lines raw)))
        []))
    (catch Exception e
      (tel/error! {:id ::get-pre-prompt-history} e)
      [])))

(defn save-pre-prompt-history [user-id history-vec]
  (try
    (db/set-setting user-id PRE_PROMPT_HISTORY (str/join "\n" history-vec))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-pre-prompt-history} e)
      {:success false :error "Failed to save prompt history"})))

;; How literally card generation reads the pre-prompt — see
;; freememo.pre-prompt-mode for the vocabulary. Normalized on BOTH sides of the
;; database: a read never returns a value the wrapper table has no file for, and
;; a write never stores one. No channel bump, like save-reasoning — generation
;; reads the value fresh server-side and the dialog re-reads it on mount.
(defn get-pre-prompt-mode [user-id]
  (ppm/normalize (db/get-setting user-id PRE_PROMPT_MODE)))

(defn save-pre-prompt-mode [user-id value]
  (try
    (db/set-setting user-id PRE_PROMPT_MODE (ppm/normalize value))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-pre-prompt-mode} e)
      {:success false :error "Failed to save pre-prompt strictness"})))

(defn get-card-font-size [user-id]
  (try
    (Integer/parseInt (or (db/get-setting user-id CARD_FONT_SIZE) "13"))
    (catch Exception _ 13)))

(defn save-card-font-size [user-id value]
  (try
    (let [parsed (Integer/parseInt (str value))
          clamped (max 10 (min 20 parsed))]
      (db/set-setting user-id CARD_FONT_SIZE (str clamped))
      {:success true})
    (catch Exception e
      (tel/error! {:id ::save-card-font-size} e)
      {:success false :error "Failed to save card font size"})))

(def code-block-font-sizes
  #{"extra-small" "small" "regular" "large"})

(defn get-code-block-font-size [user-id]
  (let [value (db/get-setting user-id CODE_BLOCK_FONT_SIZE)]
    (if (code-block-font-sizes value) value "regular")))

(defn save-code-block-font-size [user-id value]
  (try
    (when-not (code-block-font-sizes value)
      (throw (Exception. "Invalid code block font size")))
    (db/set-setting user-id CODE_BLOCK_FONT_SIZE value)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-code-block-font-size} e)
      {:success false :error "Failed to save the code block font size"})))

(defn get-link-import-navigates
  "Whether Import opens a page it found already imported.
   Post: true unless the user turned it off. Defaults ON, which is what the
         behaviour was before the setting existed."
  [user-id]
  (not= "false" (db/get-setting user-id LINK_IMPORT_NAVIGATES)))

(defn save-link-import-navigates
  "Pre : `value` is a boolean.
   Post: {:success true}. The Settings checkbox reflects it at once from its
         own atom.

   The editor reads this on a `:settings-refresh` watch, and `db/set-setting`
   bumps NO channel — only `freememo.commands` may — so an editor already
   mounted keeps the old value until it remounts. That is the whole cost, and
   it is small: changing this means being on the Settings page, and leaving it
   remounts the editor before any link can be clicked. Routing the write
   through a command would fix it and would add a registry entry, which moves
   a Coverage-counts figure for a preference nothing else reads."
  [user-id value]
  (try
    (db/set-setting user-id LINK_IMPORT_NAVIGATES (str (boolean value)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-link-import-navigates} e)
      {:success false :error "Failed to save link import navigation"})))

(defn get-card-split
  "Global per-user content↕card-table split, as a percentage in [15,85].
   Returns nil when unset — caller falls back to the client default
   (default-split-pct, which depends on window height)."
  [user-id]
  (try
    (when-let [v (db/get-setting user-id CARD_SPLIT)]
      (-> (Double/parseDouble v) (max 15.0) (min 85.0)))
    (catch Exception _ nil)))

(defn save-card-split [user-id value]
  (try
    (let [clamped (-> (Double/parseDouble (str value)) (max 15.0) (min 85.0))]
      (db/set-setting user-id CARD_SPLIT (str clamped))
      {:success true})
    (catch Exception e
      (tel/error! {:id ::save-card-split} e)
      {:success false :error "Failed to save card split"})))

(defn get-card-table-open
  "Whether the Viewer card table is visible. Missing means true, which preserves
   the layout users had before this preference existed."
  [user-id]
  (not= "false" (db/get-setting user-id CARD_TABLE_OPEN)))

(defn save-card-table-open
  "Persist the Viewer card-table visibility preference."
  [user-id open?]
  (try
    (db/set-setting user-id CARD_TABLE_OPEN (str (boolean open?)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-card-table-open} e)
      {:success false :error "Failed to save card table visibility"})))

(defn get-cards-in-hierarchy
  "Whether the reader has Cards in Hierarchy on. Missing means false: the mode
   removes the Card Table, so it stays off until the reader turns it on
   (plans/supermemo-like-view-of-cards.md D14). It never changes the Card
   Table setting, so turning it off restores the reader's earlier choice."
  [user-id]
  (= "true" (db/get-setting user-id CARDS_IN_HIERARCHY)))

(defn save-cards-in-hierarchy
  "Persist the Cards in Hierarchy mode."
  [user-id on?]
  (try
    (db/set-setting user-id CARDS_IN_HIERARCHY (str (boolean on?)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-cards-in-hierarchy} e)
      {:success false :error "Failed to save Cards in Hierarchy"})))

;; --- FSRS scheduling config (quiz Review flow) ---------------------------
;; Only retention / daily caps / fuzz are user-tunable; learning steps and
;; maximum interval stay at the FSRS-6 defaults baked into fsrs/make-scheduler.

(defn get-fsrs-retention
  "Desired retention in [0.7, 0.99]; default 0.9."
  [user-id]
  (try (-> (or (db/get-setting user-id FSRS_RETENTION) "0.9")
         Double/parseDouble (max 0.7) (min 0.99))
    (catch Exception _ 0.9)))

(defn get-fsrs-new-per-day
  "New cards introduced per day, in [0, 9999]; default 20."
  [user-id]
  (try (-> (or (db/get-setting user-id FSRS_NEW_PER_DAY) "20")
         Integer/parseInt (max 0) (min 9999))
    (catch Exception _ 20)))

(defn get-fsrs-review-per-day
  "Review cards per day, in [0, 99999]; default 9999 (effectively uncapped)."
  [user-id]
  (try (-> (or (db/get-setting user-id FSRS_REVIEW_PER_DAY) "9999")
         Integer/parseInt (max 0) (min 99999))
    (catch Exception _ 9999)))

(defn get-fsrs-fuzz
  "Whether interval fuzzing is on; default true."
  [user-id]
  (not= "false" (db/get-setting user-id FSRS_FUZZ)))

(defn fsrs-config
  "A user's FSRS scheduler + daily caps, resolved from settings (defaults when
   unset). Single owner of config assembly for the Review flow.
   Post: {:scheduler <fsrs scheduler map> :enable-fuzzing bool
          :new-per-day int :review-per-day int}."
  [user-id]
  (let [fuzz (get-fsrs-fuzz user-id)]
    {:scheduler (fsrs/make-scheduler {:desired-retention (get-fsrs-retention user-id)
                                      :enable-fuzzing fuzz})
     :enable-fuzzing fuzz
     :new-per-day (get-fsrs-new-per-day user-id)
     :review-per-day (get-fsrs-review-per-day user-id)}))

(defn get-card-quiz-llm-grading
  "Whether the Quiz grades CARD items with the LLM; default true.

   Off means the learner self-rates 1-4 instead (plans/cards-in-quiz-queue.md D3).
   Questions are always LLM-graded and never consult this. The master LLM switch
   outranks it — see card-quiz-llm-grading?, which every caller should use."
  [user-id]
  (not= "false" (db/get-setting user-id CARD_QUIZ_LLM_GRADING)))

(defn save-card-quiz-llm-grading [user-id value]
  (try
    (db/set-setting user-id CARD_QUIZ_LLM_GRADING (str (boolean value)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-card-quiz-llm-grading} e)
      {:success false :error "Failed to save card grading mode"})))

(defn card-quiz-llm-grading?
  "The EFFECTIVE card grading arm: LLM grading needs both the master LLM switch and
   the card-quiz setting. With LLM features off there is no grader to call, so the
   Quiz must fall back to self-rating whatever the card-quiz setting holds.
   Post: true ⇒ grade card items with the LLM; false ⇒ the learner rates 1-4."
  [user-id]
  (and (get-llm-enabled user-id) (get-card-quiz-llm-grading user-id)))

(defn get-scan-dpi [user-id]
  (try
    (Integer/parseInt (or (level-value user-id :scan SCAN_DPI)
                          (db/get-setting user-id SCAN_DPI)
                          "150"))
    (catch Exception _ 150)))

(defn save-scan-dpi [user-id value]
  (try
    (let [parsed (Integer/parseInt (str value))
          clamped (max 72 (min 300 parsed))]
      (write-setting! user-id SCAN_DPI (str clamped))
      {:success true})
    (catch Exception e
      (tel/error! {:id ::save-scan-dpi} e)
      {:success false :error "Failed to save scan DPI"})))

;; ── Transcription language ──────────────────────────────────────────────────
;;
;; Whisper auto-detects the spoken language when none is given, and on short or
;; quiet audio it gets it WRONG and then hallucinates fluent text in the language
;; it guessed. Observed: a 10 s English screen recording came back as three
;; Arabic segments, the last two identical. The same bytes with language="en"
;; transcribed correctly. Auto-detect stays the default because it is right on
;; most material; this setting is the escape hatch when it is not.

;; The offered list lives in `freememo.transcribe-language` (.cljc) because the
;; Settings picker renders it client-side. See that namespace for why.

(defn get-transcribe-language
  "The user's forced transcription language as an ISO-639-1 code, or nil for
   auto-detect. Unknown stored values read as nil — a code the API would reject
   must not be able to break every transcription until someone notices."
  [user-id]
  (let [v (some-> (db/get-setting user-id TRANSCRIBE_LANGUAGE) str/trim not-empty)]
    (when (tlang/code? v) v)))

(defn save-transcribe-language
  "Set or clear the forced transcription language.
   Pre:  `code` is one of `tlang/options`, or blank/nil for auto-detect.
   Post: {:success true}; an unrecognized code is rejected rather than stored."
  [user-id code]
  (let [v (some-> code str str/trim not-empty)]
    (cond
      (nil? v) (do (db/set-setting user-id TRANSCRIBE_LANGUAGE "") {:success true})
      (tlang/code? v) (do (db/set-setting user-id TRANSCRIBE_LANGUAGE v) {:success true})
      :else {:success false :error (str "Unknown language code: " v)})))

(defn get-card-gen-max-retries
  "Max card-generation attempts (1–3, default 2). Spent on any attempt-level
   failure: count mismatch, no usable content, or unparseable output. Every
   attempt of a SUCCESSFUL generation is billed (§5.4.5), so a lower value caps
   billed retries; a generation that fails on its last attempt bills nothing."
  [user-id]
  (try
    (max 1 (min 3 (Integer/parseInt (or (db/get-setting user-id CARD_GEN_MAX_RETRIES) "2"))))
    (catch Exception _ 2)))

(defn save-card-gen-max-retries [user-id value]
  (try
    (let [n (max 1 (min 3 (Integer/parseInt (str value))))]
      (db/set-setting user-id CARD_GEN_MAX_RETRIES (str n))
      {:success true})
    (catch Exception e
      (tel/error! {:id ::save-card-gen-max-retries} e)
      {:success false :error "Failed to save retry setting"})))

;; ── Near-duplicate fact detection ───────────────────────────────────────────
;;
;; Three thresholds and an on/off switch for freememo.kg-dedup's h3 detector.
;; The defaults are FITTED VALUES, not guesses: over 234 hand-labelled fact pairs
;; drawn from the four production documents that were distilled more than once,
;; this triple scored precision 0.90, recall 0.78, F1 0.84 — the best of 21
;; candidate detectors. Changing one changes what the sweep marks; a user who has
;; never opened this section MUST get exactly the measured behaviour, which is why
;; every read falls back to these numbers rather than to zero.
;; See plans/kg-duplicate-fact-sweep.md.

(def kg-dedup-defaults
  "Measured h3 thresholds. Keys mirror the branches of kg-dedup/duplicate-pair?."
  {:flat-trigram   0.55    ; branch 1 — whole-triple rewording
   :object-trigram 0.50    ; branch 2 — same subject, drifted object
   :containment    0.80})  ; branch 3 — one triple's words contain the other's

(defn- threshold-or-default
  "Parse a stored threshold, falling back to `fallback` on anything unusable.
   A blank, unparseable or out-of-range value MUST read as the default and never
   as 0.0: a zero threshold makes every pair on a page a duplicate, so a corrupt
   settings row would empty the user's graph on the next sweep."
  [s fallback]
  (let [v (try (Double/parseDouble (str s)) (catch Exception _ nil))]
    (if (and v (<= 0.0 v 1.0)) v fallback)))

(defn get-kg-dedup-thresholds
  "The user's h3 thresholds plus :enabled, in ONE query.
   Batched deliberately: the sweep compares O(n²) pairs per page and a per-pair
   read would put a round trip inside that loop. Callers read this once and pass
   the map down.
   Post: {:enabled bool :flat-trigram d :object-trigram d :containment d}, every
         threshold in [0.0, 1.0]."
  [user-id]
  (let [m (db/get-settings user-id [KG_DEDUP_ENABLED KG_DEDUP_FLAT_TRIGRAM
                                    KG_DEDUP_OBJECT_TRIGRAM KG_DEDUP_CONTAINMENT])]
    {:enabled (not= "false" (get m KG_DEDUP_ENABLED))   ; absent = on
     :flat-trigram   (threshold-or-default (get m KG_DEDUP_FLAT_TRIGRAM)
                       (:flat-trigram kg-dedup-defaults))
     :object-trigram (threshold-or-default (get m KG_DEDUP_OBJECT_TRIGRAM)
                       (:object-trigram kg-dedup-defaults))
     :containment    (threshold-or-default (get m KG_DEDUP_CONTAINMENT)
                       (:containment kg-dedup-defaults))}))

(defn save-kg-dedup-threshold
  "Persist one threshold, clamped to [0.0, 1.0] and rounded to 2dp.
   Pre:  `k` is one of :flat-trigram :object-trigram :containment.
   Post: {:success true :value clamped} or {:success false :error msg}."
  [user-id k value]
  (let [key-of {:flat-trigram   KG_DEDUP_FLAT_TRIGRAM
                :object-trigram KG_DEDUP_OBJECT_TRIGRAM
                :containment    KG_DEDUP_CONTAINMENT}]
    (try
      (if-let [setting-key (key-of k)]
        (let [parsed (Double/parseDouble (str value))
              clamped (/ (Math/round (* 100.0 (max 0.0 (min 1.0 parsed)))) 100.0)]
          (db/set-setting user-id setting-key (str clamped))
          {:success true :value clamped})
        {:success false :error (str "Unknown threshold: " k)})
      (catch Exception e
        (tel/error! {:id ::save-kg-dedup-threshold :data {:threshold k}} e)
        {:success false :error "Failed to save threshold"}))))

(defn save-kg-dedup-enabled [user-id on?]
  (try
    (db/set-setting user-id KG_DEDUP_ENABLED (if on? "true" "false"))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-kg-dedup-enabled} e)
      {:success false :error "Failed to save setting"})))

(defn reset-kg-dedup-thresholds
  "Delete all three threshold rows so every read returns the measured defaults."
  [user-id]
  (try
    (run! #(db/delete-setting user-id %)
      [KG_DEDUP_FLAT_TRIGRAM KG_DEDUP_OBJECT_TRIGRAM KG_DEDUP_CONTAINMENT])
    {:success true}
    (catch Exception e
      (tel/error! {:id ::reset-kg-dedup-thresholds} e)
      {:success false :error "Failed to reset thresholds"})))

(defn get-theme [user-id]
  (or (db/get-setting user-id THEME) "auto"))

(defn save-theme [user-id value]
  (try
    (when-not (#{"auto" "light" "dark"} value)
      (throw (Exception. "Invalid theme")))
    (db/set-setting user-id THEME value)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-theme} e)
      {:success false :error "Failed to save theme"})))

;; The nav rail's Keep open state. Read and written the way the viewer side
;; panels store their open state: one boolean row, and the write bumps no
;; channel, because the client atom it seeded is already authoritative.
(defn get-nav-rail-kept
  "Post: true only for a stored \"true\". A missing row or a failed read is false."
  [user-id]
  (try
    (= "true" (db/get-setting user-id NAV_RAIL_KEPT))
    (catch Exception _ false)))

(defn save-nav-rail-kept [user-id kept?]
  (try
    (db/set-setting user-id NAV_RAIL_KEPT (str (boolean kept?)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-nav-rail-kept} e)
      {:success false :error "Failed to save the sidebar state"})))

(defn get-getting-started-dismissed
  "True when the user dismissed the getting-started checklist."
  [user-id]
  (= "true" (db/get-setting user-id GETTING_STARTED_DISMISSED)))

(defn dismiss-getting-started!
  "Post: the checklist reads dismissed. Returns {:success bool}."
  [user-id]
  (try
    (db/set-setting user-id GETTING_STARTED_DISMISSED "true")
    {:success true}
    (catch Exception e
      (tel/error! {:id ::dismiss-getting-started} e)
      {:success false :error "Failed to hide the checklist"})))

(defn reopen-getting-started!
  "Post: no dismissed row remains, so the checklist shows while an item is
   open. Returns {:success bool}."
  [user-id]
  (try
    (db/delete-setting user-id GETTING_STARTED_DISMISSED)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::reopen-getting-started} e)
      {:success false :error "Failed to show the checklist"})))

;; Extraction button visibility toggles.
(defn save-anki-sync-settings [user-id {:keys [scope deck allow-dupes]}]
  (try
    (when scope (db/set-setting user-id ANKI_SCOPE scope))
    (when deck (db/set-setting user-id ANKI_DECK deck))
    (db/set-setting user-id ANKI_ALLOW_DUPES (str (boolean allow-dupes)))
    ;; Header and tags are per-document settings (see save-anki-header-for-topic!
    ;; and save-anki-tags-for-topic!), persisted on edit — NOT written here.
    ;; Neither has an account-wide row.
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-anki-sync-settings} e)
      {:success false :error "Failed to save Anki sync settings"})))

;; ── Per-item Anki sync presets ──

(defn anki-preset-key [root-topic-id]
  (str "anki_preset_" root-topic-id))

(defn get-anki-preset [user-id root-topic-id]
  (try
    (when-let [raw (db/get-setting user-id (anki-preset-key root-topic-id))]
      (edn/read-string raw))
    (catch Exception e
      (tel/error! {:id ::get-anki-preset} e)
      nil)))

(defn save-anki-preset [user-id root-topic-id preset-map]
  (try
    (db/set-setting user-id (anki-preset-key root-topic-id) (pr-str preset-map))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-anki-preset} e)
      {:success false :error "Failed to save item preset"})))

;; ── Per-PDF Anki header override ──
;;
;; Header (use-header + header-text) persists per root topic in its own
;; settings rows, independent of the per-item preset blob. An absent row means
;; "no per-PDF override" (nil), which resolve-anki-header treats as header off —
;; there is no account-wide/global header. Saved on edit (blur/toggle), on
;; modal close, and on push.

(defn anki-use-header-key [root-topic-id]
  (str "anki_use_header_" root-topic-id))

(defn anki-header-text-key [root-topic-id]
  (str "anki_header_text_" root-topic-id))

(defn get-anki-header-for-topic
  "Per-PDF header override for root-topic-id.
   {:use-header bool-or-nil, :header-text string-or-nil}; nil for a field means
   no override (resolve-anki-header treats this as header off)."
  [user-id root-topic-id]
  (let [raw-use (db/get-setting user-id (anki-use-header-key root-topic-id))
        raw-text (db/get-setting user-id (anki-header-text-key root-topic-id))]
    {:use-header (when (some? raw-use) (= "true" raw-use))
     :header-text raw-text}))

(defn save-anki-header-for-topic!
  "Persist the per-PDF header override. header-text is saved verbatim — an
   explicit empty string is a valid override, NOT a fallback-to-global signal.

   Also fans the EFFECTIVE header out onto every card under `root-topic-id`.
   Without that, this write touches no flashcards row and the change is invisible
   to the reconcile and to every unsynced count — the card would keep the header
   it was last pushed with, silently and for good. `db/set-anki-header-snapshot!`
   restamps the digests, so the cards read unsynced immediately.

   The fan-out is inside the same `try`. A failure leaves the settings rows
   written and the snapshot stale, which the push path's own
   `refresh-anki-settings-snapshot!` repairs on the next run — a stale snapshot is
   recoverable, an unsaved setting is not, so this order is the safe one."
  [user-id root-topic-id use-header header-text]
  (try
    (db/set-setting user-id (anki-use-header-key root-topic-id) (str (boolean use-header)))
    (db/set-setting user-id (anki-header-text-key root-topic-id) (or header-text ""))
    (db/set-anki-header-snapshot! user-id root-topic-id
      (anki-helpers/effective-header-text use-header header-text))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-anki-header-for-topic!} e)
      {:success false :error "Failed to save per-PDF header"})))

(defn resolve-anki-header
  "Effective header for a topic: the per-PDF override, else no header.
   A missing override (nil field) means header off — there is no account-wide
   default. Single source of truth for the modal's display and every push path."
  [user-id root-topic-id]
  (let [pdf (get-anki-header-for-topic user-id root-topic-id)]
    {:use-header  (boolean (:use-header pdf))
     :header-text (or (:header-text pdf) "")}))

;; ── Per-document Anki tags ──
;;
;; Same shape as the header above, for the same reason. Tags persist per root
;; topic in their own settings rows, an absent row means "no tags for this
;; document", and there is NO account-wide default to fall back to.
;;
;; The account-wide `anki_tags` row this replaces was read by
;; `anki-sync-server/anki-write-bundles` for every root with no per-item preset.
;; A reconcile covers the whole collection, so one document's tag reached every
;; note the run created — measured in production at 169 wrongly tagged notes
;; across 9 documents. Removing the fallback is what fixes it; a per-document
;; row is what keeps the feature. See plans/anki-tags-per-document.md.

(defn anki-use-tags-key [root-topic-id]
  (str "anki_use_tags_" root-topic-id))

(defn anki-tags-key [root-topic-id]
  (str "anki_tags_" root-topic-id))

(defn get-anki-tags-for-topic
  "Per-document tag setting for root-topic-id.
   {:use-tags bool-or-nil, :tags vector-or-nil}; nil for a field means no
   setting (resolve-anki-tags treats this as no tags).
   A malformed tag row reads as nil rather than throwing — the row is user data
   round-tripped through pr-str, and a push must not fail on it."
  [user-id root-topic-id]
  (let [raw-use (db/get-setting user-id (anki-use-tags-key root-topic-id))
        raw-tags (db/get-setting user-id (anki-tags-key root-topic-id))]
    {:use-tags (when (some? raw-use) (= "true" raw-use))
     :tags (try
             (when (seq raw-tags)
               (let [v (edn/read-string raw-tags)]
                 (when (sequential? v) (vec v))))
             (catch Exception e
               (tel/error! {:id ::get-anki-tags-for-topic} e)
               nil))}))

(defn save-anki-tags-for-topic!
  "Persist the per-document tag setting.
   `tags` is saved whatever `use-tags` says: a tag the user typed survives
   unticking the checkbox, so ticking it again restores the list rather than
   asking for it twice. `resolve-anki-tags` is what makes an unticked setting
   apply nothing."
  [user-id root-topic-id use-tags tags]
  (try
    (db/set-setting user-id (anki-use-tags-key root-topic-id) (str (boolean use-tags)))
    (db/set-setting user-id (anki-tags-key root-topic-id) (pr-str (vec (or tags []))))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-anki-tags-for-topic!} e)
      {:success false :error "Failed to save per-document tags"})))

(defn resolve-anki-tags
  "Effective tags for a topic: the per-document setting, else none.
   post: {:use-tags bool :tags [str]}. `:tags` is the stored list even when
   `:use-tags` is false — the modal needs it to repopulate the input, and the
   write path is what must consult `:use-tags` before sending anything.
   Single source of truth for the modal's display and every push path."
  [user-id root-topic-id]
  (let [doc (get-anki-tags-for-topic user-id root-topic-id)]
    {:use-tags (boolean (:use-tags doc))
     :tags (or (:tags doc) [])}))

;; ── Prompt overrides ──

(def default-system-prompt
  (delay
    (try (slurp (io/resource "prompts/system.md"))
      (catch Exception _ nil))))

;; Only the :chat lane sends this prompt. The Mistral :plugin lane never sees it
;; (ocr.clj sends "ok" plus the PDF), so a rule stated here reaches eight of the
;; nine registry models.
;;
;; The element list deliberately omits <br>, and REFLOW/HYPHENS are load-bearing.
;; Offering <br> as a general element read to a vision model as "transcribe the
;; page line by line": it emitted one <br> per typeset line, Quill's clipboard
;; turns each <br> into a Delta newline, and every line became its own <p> under
;; `.ql-editor p + p` paragraph spacing. See plans/ocr-prompt-reflow-hyphens.md.
(def default-ocr-prompt
  "Extract all text from this image and return it as clean, semantic HTML. Use:
- <h1>, <h2>, <h3> for headings
- <p> for paragraphs
- <ul><li> and <ol><li> for lists
- <strong> for bold/important text
- <em> for italic or emphasized prose. Italic letters in a formula are math, not emphasis.
- LaTeX between \\( and \\) for mathematical notation, e.g. \\(x \\times (y + z)\\)
Preserve the reading order and document structure. Return only the HTML body content (no <html> or <body> tags).
REFLOW: a line ending on the page is layout, not content. Join the lines the layout wrapped into one continuous <p>. Open a new <p> only where the source itself starts a new paragraph — a first-line indent, extra vertical space, or a heading above it. Never end a wrapped line with a line break.
HYPHENS: when a word is split across a line ending, rejoin it. Drop the hyphen when the joined word is not hyphenated in ordinary use (\"program-\" + \"ming\" -> \"programming\"). Keep the hyphen when the word is a real compound (\"tree-\" + \"like\" -> \"tree-like\"). Decide word by word.
<br> is only for a break the source itself forces — verse, an address block, a line of code. Never for a wrapped line.
Transcribe formulas as LaTeX in \\(...\\) whether they sit mid-sentence or on their own line. \\(...\\) is the only delimiter — never $...$, never $$...$$, never \\[...\\]. Do not convert prose into notation — only text that is already mathematical.
Never write math with <sub>, <sup>, <em>, <i> or HTML entities. Subscripts are _{…}, superscripts ^{…}, primes ', ∂ is \\partial. Keep an equation number outside the formula: (9) \\(vmh_m(q, m) - C'(m) = 0\\).
IMPORTANT: Do NOT wrap the HTML in markdown code fences (```html or ```). Return raw HTML only.")

(defn get-default-system-prompt [] @default-system-prompt)
(defn get-default-ocr-prompt [] default-ocr-prompt)

(defn get-system-prompt [user-id]
  (or (db/get-setting user-id PROMPT_SYSTEM)
    @default-system-prompt))

(defn get-ocr-prompt [user-id]
  (or (db/get-setting user-id PROMPT_OCR)
    default-ocr-prompt))

;; ── Saved prompts and their base stamp ──
;; A saved prompt freezes its text: a new default never reaches a user who has
;; one. The base stamp records which default the saved text was written against,
;; so the Advanced view can say "the default changed after you saved yours".
;; See plans/ocr-math-html-to-tex.md §5.

(def ^:private saved-prompts
  {:system {:key PROMPT_SYSTEM :base-key PROMPT_SYSTEM_BASE :field :system-prompt
            :label "System prompt" :noun "system prompt" :default get-default-system-prompt}
   :ocr    {:key PROMPT_OCR :base-key PROMPT_OCR_BASE :field :ocr-prompt
            :label "OCR prompt" :noun "OCR prompt" :default get-default-ocr-prompt}})

(defn- lf [s] (str/replace (or s "") "\r\n" "\n"))

(defn- prompt-digest
  "Hex SHA-256 of prompt text `s` (nil reads as \"\"), UTF-8, after CRLF → LF."
  [s]
  (->> (.digest (java.security.MessageDigest/getInstance "SHA-256")
         (.getBytes ^String (lf s) "UTF-8"))
    (map #(format "%02x" (bit-and % 0xff)))
    (apply str)))

(defn override-state
  "Where a saved prompt stands against the current default.
   Pre:  `saved` and `stamp` are the stored strings or nil; `default` is the
         current default text.
   Post: :default (nothing saved), :edited (saved against this default),
         :stale (saved against another default), or :unknown-base (saved before
         stamps existed)."
  [saved stamp default]
  (cond
    (nil? saved) :default
    (nil? stamp) :unknown-base
    (= stamp (prompt-digest default)) :edited
    :else :stale))

(defn prompt-override-state
  "`override-state` for `user-id`'s saved prompt of `kind` (:system or :ocr)."
  [user-id kind]
  (let [{:keys [key base-key default]} (saved-prompts kind)
        stored (db/get-settings user-id [key base-key])]
    (override-state (stored key) (stored base-key) (default))))

(defn- save-prompt!
  "Save `value` as `user-id`'s prompt of `kind`, stamped with the current
   default. Text equal to the default deletes the row instead, so a saved row
   exists iff it differs from the default it was written against.
   Pre: `value` is within input/prompt-max (throws ::length-exceeded)."
  [user-id kind value]
  (let [{:keys [key base-key field default]} (saved-prompts kind)
        current (default)]
    (input/check-length! field value input/prompt-max)
    (if (= (lf value) (lf current))
      ;; Prompt first: a stamp left behind reads :default, a prompt left
      ;; behind without its stamp would read :unknown-base.
      (do (db/delete-setting user-id key)
          (db/delete-setting user-id base-key))
      (db/set-settings! user-id {key value base-key (prompt-digest current)}))))

(defn- save-prompt-result
  "Run `save-prompt!`, mapped to {:success true} / {:success false :error msg}."
  [user-id kind value]
  (let [{:keys [noun]} (saved-prompts kind)
        log-id (keyword "freememo.settings" (str "save-" (name kind) "-prompt"))]
    (try
      (save-prompt! user-id kind value)
      {:success true}
      (catch clojure.lang.ExceptionInfo e
        (if (input/length-error? (ex-data e))
          {:success false :error (.getMessage e)}
          (do (tel/error! {:id log-id} e)
              {:success false :error (str "Failed to save " noun)})))
      (catch Exception e
        (tel/error! {:id log-id} e)
        {:success false :error (str "Failed to save " noun)}))))

(defn save-system-prompt [user-id value]
  (save-prompt-result user-id :system value))

(defn save-ocr-prompt [user-id value]
  (save-prompt-result user-id :ocr value))

(defn- reset-prompt!
  "Delete `user-id`'s saved prompt of `kind` and its stamp, snapshotting both
   for undo. No undo entry when nothing was saved."
  [user-id kind]
  (let [{:keys [key base-key label]} (saved-prompts kind)
        old (db/get-settings user-id [key base-key])]
    (db/delete-setting user-id key)
    (db/delete-setting user-id base-key)
    (when (contains? old key)
      (db/insert-undo-entry! user-id "reset-prompt" "setting"
        [key] (mapv (fn [[k v]] {:key k :value v}) old))
      nil)))

(defn reset-system-prompt [user-id]
  (try
    (reset-prompt! user-id :system)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::reset-system-prompt} e)
      {:success false :error "Failed to reset system prompt"})))

(defn reset-ocr-prompt [user-id]
  (try
    (reset-prompt! user-id :ocr)
    {:success true}
    (catch Exception e
      (tel/error! {:id ::reset-ocr-prompt} e)
      {:success false :error "Failed to reset OCR prompt"})))

;; ── Per-item custom prompt ──
;; Stored per-topic in the settings KV table, keyed "custom_prompt_<topic-id>".
;; Blank = inherit. Mirrors get/save-ocr-model: no refresh bump — the editor
;; re-reads on modal mount and generation reads fresh server-side.
(defn get-custom-prompt
  "This topic's OWN custom card-generation prompt (no ancestor walk). nil = unset."
  [user-id topic-id]
  (db/get-setting user-id (str "custom_prompt_" topic-id)))

(defn save-custom-prompt [user-id topic-id value]
  (try
    (input/check-length! :custom-prompt value input/prompt-max)
    (db/set-setting user-id (str "custom_prompt_" topic-id) value)
    {:success true}
    (catch clojure.lang.ExceptionInfo e
      (if (input/length-error? (ex-data e))
        {:success false :error (.getMessage e)}
        (do (when-not (cancelled?) (tel/error! {:id ::save-custom-prompt} e))
            {:success false :error "Failed to save custom prompt"})))
    (catch Exception e
      (when-not (cancelled?) (tel/error! {:id ::save-custom-prompt} e))
      {:success false :error "Failed to save custom prompt"})))

(defn get-effective-system-prompt
  "Global system prompt with this topic's nearest per-item custom prompt appended.
   Walks topic-id's ancestor chain (self→root) and appends the first non-blank
   custom prompt found; topic-id nil or no override → global prompt unchanged."
  [user-id topic-id]
  (let [base (get-system-prompt user-id)
        ancestor-ids (db/get-ancestor-ids topic-id)
        prompts (db/get-settings user-id (map #(str "custom_prompt_" %) ancestor-ids))
        override (some (fn [tid]
                         (let [v (get prompts (str "custom_prompt_" tid))]
                           (when-not (str/blank? v) v)))
                   ancestor-ids)]
    (if (str/blank? override)
      base
      (str base "\n\n## Document-specific instructions\n\n" override))))

;; ── Zotero (per-user; values are stored as strings) ─────────────────

(defn zotero-enabled?
  "Single read site for the per-user Zotero feature flag.
   Pre:  user-id non-nil.
   Post: boolean — true when the user has explicitly enabled Zotero import."
  [user-id]
  (= "true" (db/get-setting user-id ZOTERO_ENABLED)))

(defn save-zotero-enabled [user-id value]
  (try
    (db/set-setting user-id ZOTERO_ENABLED (str (boolean value)))
    {:success true}
    (catch Exception e
      (tel/error! {:id ::save-zotero-enabled} e)
      {:success false :error "Failed to save Zotero enabled"})))
