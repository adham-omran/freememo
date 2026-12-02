(ns freememo.transcribe
  "Audio transcription via OpenRouter (OpenAI GPT Transcribe). Reads an audio topic's
   stored bytes, transcribes them, and writes the result into the topic's Quill
   content body.

   Billed against credits like every other AI lane: gated by
   `credits/check-cost-billed-balance!` and charged from OpenRouter's returned
   `usage.cost` via `record-cost-charge!`. It was free until now — the original
   docstring called it a storage-only feature — but it is an LLM call with a
   real per-minute cost, and leaving it unbilled meant the money was invisible
   in the ledger as well as uncharged."
  (:require
   [clojure.string :as str]
   [freememo.credits :as credits]
   [freememo.db :as db]
   [freememo.logging :as log]
   [freememo.openrouter :as openrouter]
   [freememo.settings :as settings]
   [freememo.activity :as activity]
   [freememo.activity-registry :as registry]
   [freememo.user-state :as us]
   [freememo.commands :as commands]
   [missionary.core :as m]
   [taoensso.telemere :as tel])
  (:import
   [missionary Cancelled]
   [java.util Base64]
   [java.util.concurrent Executors]))

(def ^:private model
  "OpenAI names gpt-transcribe as a successor of whisper-1, which it shuts down
   on 2027-02-26 (developers.openai.com/api/docs/deprecations). It replaced
   whisper-1 here on 2026-12-02. That day a live 7 s English clip, with and
   without `language`, returned the correct text from both, at $0.000525
   against $0.0007: OpenRouter bills $0.000075 a second against $0.0001.
   This lane reads only `text`, so gpt-transcribe's json-only reply fits. The
   video lane needs `verbose_json` segments and still uses whisper-1
   (`freememo.video/model`). Arabic accuracy is not measured."
  "openai/gpt-transcribe")

(def ^:private timeout-ms 120000)

(defn- mime->format
  "OpenRouter input_audio.format token for an audio MIME (no leading dot).
   Defaults to \"mp3\"."
  [mime]
  (case mime
    "audio/mp4" "m4a"
    "audio/wav" "wav"
    "audio/webm" "webm"
    "audio/ogg" "ogg"
    "audio/flac" "flac"
    "mp3"))

(defn- escape-html [s]
  (-> s
    (str/replace "&" "&amp;")
    (str/replace "<" "&lt;")
    (str/replace ">" "&gt;")))

(defn- text->html
  "Wrap transcript plain text as HTML paragraphs, splitting on blank lines and
   HTML-escaping each segment. Returns \"\" for blank input."
  [text]
  (->> (str/split (or text "") #"\n{2,}")
    (map str/trim)
    (remove str/blank?)
    (map #(str "<p>" (escape-html %) "</p>"))
    (str/join)))

(defn transcribe-topic!
  "Transcribe an audio topic's stored bytes into its content body.
   Pre  : topic-id refers to an audio topic owned by user-id with a topic_files row.
   Post : {:success true} with topics.content set to the transcript HTML, or
          {:success false :error S}. Replaces any existing content.
   Throws ::api-error (openrouter) on a non-200 response — the caller's error
   handler reports it."
  [user-id topic-id]
  (let [api-key (settings/get-openrouter-api-key user-id)
        file-row (db/get-topic-file topic-id)
        gate (credits/check-cost-billed-balance! user-id)]
    (cond
      (str/blank? api-key)
      {:success false :error "OpenRouter API key not configured"}

      (nil? file-row)
      {:success false :error "Audio file not found"}

      ;; Checked before the call, not after: an out-of-credits user must not
      ;; incur provider cost we then cannot charge for. No-op in self-host.
      (not (:ok gate))
      {:success false :error (:error gate)}

      :else
      (let [^bytes audio-bytes (:topic_files/file_data file-row)
            fmt (mime->format (:topic_files/mime_type file-row))
            ;; Auto-detect (nil) is the default and is usually right, but
            ;; on short or quiet audio Whisper mis-identified the language and
            ;; then hallucinated fluent text in the one it guessed — measured: a
            ;; 10 s English clip returned as repeated Arabic. Not measured on
            ;; gpt-transcribe. The setting is the escape hatch; same behaviour
            ;; as the video pipeline.
            language (settings/get-transcribe-language user-id)
            t-start (System/nanoTime)
            body (openrouter/transcription! api-key
                   (cond-> {:input_audio {:data (.encodeToString (Base64/getEncoder) audio-bytes)
                                          :format fmt}
                            :model model}
                     language (assoc :language language)))
            duration-ms (long (/ (- (System/nanoTime) t-start) 1000000))
            text (:text body)
            cost-usd (get-in body [:usage :cost])]
        (tel/log! {:level :info :id ::transcription
                   :data {:user-id user-id :topic-id topic-id
                          :model model :duration-ms duration-ms
                          :language (or language :auto)
                          :cost-usd cost-usd
                          :chars (count text)}}
          "Audio transcription")
        ;; Charge the completed call even when it returned no usable text — the
        ;; provider billed us either way. Total: a billing failure logs
        ;; ::credit-charge-failed and returns nil, never discarding the result.
        (credits/record-cost-charge! user-id :transcribe model cost-usd
          [(openrouter/usage-tokens (:usage body))])
        (if (str/blank? text)
          {:success false :error "Transcription returned no text"}
          (do (db/update-topic-content! topic-id (text->html text))
              {:success true}))))))

(defonce ^:private executor (Executors/newFixedThreadPool 2))

(defn start-transcribe!
  "Launch transcription as a Missionary task on a bounded executor.
   Adds topic-id to the per-user :transcribing-topics set for the duration;
   bumps :refresh on success (the editor reloads reactively). A failure or a
   timeout is kept with `registry/record-error!` BEFORE membership drops, so the
   Activity row closes as a failure with its text and the banner strip shows it.
   Returns nil immediately."
  [user-id topic-id]
  (registry/clear-run! user-id :transcribe topic-id)
  (swap! (us/get-atom user-id :transcribing-topics) conj topic-id)
  (us/work-started! user-id)
  (log/log-info (str "Transcription started topic-id=" topic-id))
  ((m/timeout
     (m/via executor (transcribe-topic! user-id topic-id))
     timeout-ms
     {:success false :error "Transcription timed out after 120 seconds"})
   (fn [result]
     (if (:success result)
       (do (log/log-info (str "Transcription complete topic-id=" topic-id))
           (commands/bump! user-id :transcribe))
       (do (log/log-warn (str "Transcription failed topic-id=" topic-id " error=" (:error result)))
           (registry/record-error! user-id :transcribe topic-id result)))
     (swap! (us/get-atom user-id :transcribing-topics) disj topic-id))
   (fn [e]
     (when-not (instance? Cancelled e)
       (tel/error! {:id ::transcribe :data {:user-id user-id :topic-id topic-id}} e)
       (registry/record-error! user-id :transcribe topic-id
         (or (.getMessage e) "Transcription failed")))
     (swap! (us/get-atom user-id :transcribing-topics) disj topic-id)))
  nil)

(activity/register-retry-handler! :transcribe
  (fn [user-id {:keys [topic-id]}]
    (if (some? (db/get-topic-for-user user-id topic-id))
      (do (start-transcribe! user-id topic-id) {:ok? true})
      {:ok? false :error "That topic is not available."})))
