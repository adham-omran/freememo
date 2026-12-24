(ns freememo.ocr
  "OCR text extraction. Vision chat lane (OpenAI/Gemini via OpenRouter) renders
   the page to an image; the Mistral OCR lane sends a single-page PDF through
   OpenRouter's file-parser plugin and reads the parsed markdown back."
  (:require
   [freememo.settings :as settings]
   [freememo.credits :as credits]
   [freememo.config :as config]
   [freememo.ocr-models :as models]
   [freememo.html-cleaner :as cleaner]
   [freememo.markdown :as markdown]
   [freememo.math :as math]
   [freememo.ocr-math :as ocr-math]
   [freememo.openrouter :as openrouter]
   [clojure.string :as str]
   [taoensso.telemere :as tel])
  (:import
   [org.apache.pdfbox Loader]
   [org.apache.pdfbox.pdmodel PDDocument]
   [org.apache.pdfbox.rendering PDFRenderer]
   [org.apache.pdfbox.text PDFTextStripper]
   [java.awt.image BufferedImage]
   [javax.imageio ImageIO]
   [java.io ByteArrayOutputStream]
   [java.util Base64]))

(defn get-page-count
  "Return the number of pages in a PDF byte array using PDFBox."
  [pdf-bytes]
  (let [doc (Loader/loadPDF pdf-bytes)]
    (try (.getNumberOfPages doc)
      (finally (.close doc)))))

(defn mistral-ocr-text
  "Markdown page text from an OpenRouter file-parser (engine mistral-ocr) response.
   The dedicated OCR output is in the first :file annotation's :content blocks,
   wrapped by <file …> / </file> sentinel text blocks which are dropped.
   Pre:  `response` is a parsed OpenRouter chat-completion body.
   Post: trimmed markdown string, or nil when no :file annotation is present
         (caller MUST treat nil as an extraction failure, not empty text)."
  [response]
  (some->> (-> response :choices first :message :annotations)
    (filter #(= "file" (:type %)))
    first :file :content
    (map :text)
    (remove #(re-matches #"</?file[^>]*>" (str/trim (or % ""))))
    (str/join "")
    str/trim))

(defn image->base64
  "Convert BufferedImage to base64 data URL for OpenAI API."
  [^BufferedImage image]
  (let [baos (ByteArrayOutputStream.)]
    (ImageIO/write image "png" baos)
    (.flush baos)
    (let [bytes (.toByteArray baos)
          b64 (.encodeToString (Base64/getEncoder) bytes)]
      (str "data:image/png;base64," b64))))

(defn extract-text-pdfbox
  "Extract text from a single PDF page using PDFBox's native text layer.
   page-number is 1-based. No network, no API key. Returns empty/short text
   for scanned pages with no text layer."
  [pdf-bytes page-number]
  (try
    (let [doc (Loader/loadPDF pdf-bytes)]
      (try
        (let [stripper (doto (PDFTextStripper.)
                         (.setSortByPosition true)
                         (.setStartPage page-number)
                         (.setEndPage page-number))
              text (.getText stripper doc)]
          {:success true :text (or text "")})
        (finally (.close doc))))
    (catch Exception e
      (tel/error! {:id ::extract-text-pdfbox} e)
      {:success false :error (str "PDFBox extraction failed: " (.getMessage e))})))

(defn allowed-ocr-model-ids
  "OCR-model :ids a user may pick (single source of truth for resolver + UI).
   Credits-mode: config/ocr-model-allowlist when non-empty, else ALL registry ids
   (an unset allow-list means \"no restriction\", not \"openai only\"). Self-host:
   all registry ids.
   Post: a non-empty vector of registry ids (registry is never empty)."
  []
  (let [all (mapv :id models/registry)]
    (if (config/credits-enabled?)
      (let [allow (config/ocr-model-allowlist)]
        (if (seq allow) (vec allow) all))
      all)))

(defn effective-ocr-model
  "Registry entry to use for OCR by `user-id`.
   Precedence among allowed models: the Page scanning level's model, or the
   user's own default (settings/get-ocr-model-default) → registry default →
   first allowed. `_topic-id` is unused since documents stopped overriding the
   model (2026-09-23); callers still pass it.
   Post: a non-nil registry entry (design invariant: allowed list is non-empty)."
  [user-id _topic-id]
  (let [picked (models/effective-id (settings/get-ocr-model-default user-id))
        allowed (allowed-ocr-model-ids)
        id (cond
             (some #{picked} allowed) picked
             (some #{models/default-id} allowed) models/default-id
             :else (first allowed))]
    (models/resolve-model id)))

(def ^:private plugin-downstream-model
  "Cheapest verified downstream model for the file-parser plugin. Its completion
   is discarded — the OCR result is read from the file annotation — so it exists
   only to satisfy the plugin's required chat model.

   Gemini 3.5 Flash-Lite replaced Gemini 3 Flash Preview on 2026-12-02. Google
   lists 3.6 Flash as the preview's replacement, but the reply is thrown away,
   so the cheaper model wins: $0.30 / $2.50 per million tokens against $0.50 /
   $3.00. A live one-page call that day returned the same OCR annotation from
   both. The total cost per page was $0.00207 against $0.00222, because
   OpenRouter's $2 per 1,000 pages for Mistral OCR is most of the cost."
  "google/gemini-3.5-flash-lite")

(defn- openrouter-post!
  "POST a chat-completion to OpenRouter. Returns {:status :body}; never throws on
   HTTP status (4xx/5xx come back as data so the caller maps the error)."
  [api-key body]
  (openrouter/post! api-key "/chat/completions" body))

(defn- strip-code-fences
  "Drop a leading ```html / ``` fence and trailing ``` the model may wrap around
   HTML output, then trim."
  [s]
  (-> s
    (str/replace #"^```html\s*\n?" "")
    (str/replace #"^```\s*\n?" "")
    (str/replace #"\n?```\s*$" "")
    str/trim))

(defn prepare-ocr-page
  "Render page `page-idx` (0-based) of `pdf-bytes` ONCE into the OCR encodings the
   given `shapes` consume, decoding the PDF a single time. Lets the compare modal
   load+render a page once and share it across every model, instead of re-reading
   and re-decoding the whole document per model.
   Pre:  0 <= page-idx < page count; dpi > 0; shapes ⊆ #{:chat :plugin}, non-empty.
   Post: {:image-url <png-data-url|nil> :pdf-file-b64 <base64|nil>}; each key is
         non-nil iff its shape ∈ shapes. Decodes `pdf-bytes` exactly once."
  [pdf-bytes page-idx dpi shapes]
  (let [doc (Loader/loadPDF pdf-bytes)]
    (try
      {:image-url
       (when (contains? shapes :chat)
         (image->base64 (.renderImageWithDPI (PDFRenderer. doc) page-idx (float dpi))))
       :pdf-file-b64
       (when (contains? shapes :plugin)
         (let [out (PDDocument.)]
           (try
             (.importPage out (.getPage doc page-idx))
             (let [baos (ByteArrayOutputStream.)]
               (.save out baos)
               (.encodeToString (Base64/getEncoder) (.toByteArray baos)))
             (finally (.close out)))))}
      (finally (.close doc)))))

(defn response->page-html
  "The stored page HTML in an OCR response `body` from a model of `shape`.

   Math normalisation belongs here, not in the prompt: the :plugin lane never
   receives the prompt (it sends \"ok\" plus the PDF), and a :chat model can
   ignore it — `gemini-3.5-flash-lite` answered with `<sub>` and `&partial;`.
   Every result passes this one point, so the stored form is `\\(TeX\\)`
   whichever model ran. `html-math->tex` must precede `clean-html`, which
   escapes an unknown entity to literal text.

   Pre:  `shape` is :chat or :plugin; `body` is a parsed 200 response.
   Post: sanitized HTML, or nil when the model returned no text."
  [shape body]
  (let [raw (case shape
              :chat   (some-> (-> body :choices first :message :content)
                        strip-code-fences
                        markdown/dollar-math->tex)
              :plugin (some-> (mistral-ocr-text body) markdown/markdown-with-math->html))]
    (when-not (str/blank? raw)
      ;; Model output is untrusted — sanitize before persistence.
      (-> raw ocr-math/html-math->tex math/display->inline cleaner/clean-html))))

(defn- run-ocr
  "OCR one pre-rendered page via OpenRouter per registry `entry`. No credits/DB
   side effects and no PDF decode — `prepare-ocr-page` did that.
   Pre:  api-key non-nil; `prepared` carries the encoding for (:shape entry)
         (:image-url for :chat, :pdf-file-b64 for :plugin), non-nil.
   Post: {:text <sanitized-html> :cost-usd <double-or-nil> :usage <map>}; throws
         ex-info on a non-200 status or an empty/absent OCR result."
  [entry api-key prepared prompt]
  (let [resp (case (:shape entry)
               :chat
               (openrouter-post! api-key
                 (assoc (openrouter/model-fields entry)
                   :messages [{:role "user"
                               :content [{:type "text" :text prompt}
                                         {:type "image_url"
                                          :image_url {:url (:image-url prepared)}}]}]))
               :plugin
               (openrouter-post! api-key
                 {:model plugin-downstream-model
                  :messages [{:role "user"
                              :content [{:type "text" :text "ok"}
                                        {:type "file"
                                         :file {:filename "page.pdf"
                                                :file_data (str "data:application/pdf;base64,"
                                                             (:pdf-file-b64 prepared))}}]}]
                  :plugins [{:id "file-parser" :pdf {:engine "mistral-ocr"}}]}))
        body (:body resp)]
    (when-not (= 200 (:status resp))
      (throw (openrouter/api-error resp)))
    {:text (or (response->page-html (:shape entry) body)
               (throw (ex-info "Empty OCR response" {:shape (:shape entry)})))
     :cost-usd (get-in body [:usage :cost]) :usage (:usage body)}))

(defn extract-text-with-model
  "OCR a PDF page with an explicit registry `model-id` (no model resolution).
   Bills from OpenRouter's reported cost; does NOT save. The shared OCR path for
   both the normal scan (model resolved by the caller) and the compare modal
   (each candidate model run explicitly).
   Pre:  model-id is a registry id; `prepared` (from prepare-ocr-page) carries
         (:shape entry)'s encoding, non-nil.
   Post: {:success true :text html} or {:success false :error msg [:error-type]}."
  [user-id model-id prepared]
  (try
    (let [entry (or (models/resolve-model model-id)
                    (throw (ex-info (str "Unknown OCR model: " model-id) {})))
          api-key (settings/get-openrouter-api-key user-id)
          _ (when (empty? api-key)
              (throw (ex-info "OpenRouter API key not configured" {})))
          _ (let [gate (credits/check-cost-billed-balance! user-id)]
              (when-not (:ok gate)
                (throw (ex-info (:error gate) {:type ::insufficient-credits}))))
          prompt (settings/get-ocr-prompt user-id)
          t-start (System/nanoTime)
          {:keys [text cost-usd usage]} (run-ocr entry api-key prepared prompt)
          duration-ms (long (/ (- (System/nanoTime) t-start) 1000000))]
      (tel/log! {:level :info :id ::ocr-completion
                 :data {:user-id user-id :model (:id entry) :shape (:shape entry)
                        :openrouter-model (:openrouter-model entry)
                        :cost-usd cost-usd :duration-ms duration-ms
                        :prompt-tokens (:prompt_tokens usage)
                        :completion-tokens (:completion_tokens usage)}}
        "OCR completion")
      ;; Bill the completed action from OpenRouter's reported cost (no-op in
      ;; self-host). Total: a billing failure logs ::credit-charge-failed and
      ;; returns nil, never discarding a successful OCR result.
      (credits/record-cost-charge! user-id :ocr.extract (:id entry) cost-usd
        [(openrouter/usage-tokens usage)])
      {:success true :text text})
    (catch Exception e
      ;; Out-of-credits refusal is a normal business outcome, not a pipeline
      ;; failure — keep it off the :error channel (alert email noise).
      (if (= ::insufficient-credits (:type (ex-data e)))
        (tel/log! {:level :info :id ::spend-refused :data {:user-id user-id}}
          "OCR refused: out of credits")
        (tel/error! {:id ::extract-text} e))
      {:success false
       ;; Status first, message second: openrouter/api-error now reports the
       ;; provider's own text, and "No auth credentials found" carries no 401 to
       ;; match. The regexes stay as the fallback for exceptions raised outside
       ;; the transport, which carry no :status.
       :error (let [msg (str (.getMessage e))
                    status (:status (ex-data e))]
                (cond
                  (re-find #"(?i)API key not configured" msg)
                  "OCR is not configured. Set the OpenRouter key in Settings."
                  (or (= 401 status) (re-find #"(?i)401|unauthorized" msg))
                  "Invalid OpenRouter API key."
                  (or (= 429 status) (re-find #"(?i)429|rate.?limit" msg))
                  "Rate limit reached. Wait a moment and try again."
                  :else msg))
       :error-type (when (= ::insufficient-credits (:type (ex-data e)))
                     :insufficient-credits)})))

(defn extract-text
  "OCR a PDF page through the user's resolved model (per-doc → global → default).
   Returns {:success true :text html} or {:success false :error msg}.
   `page-idx` is 0-based. `enc-key` is reserved for future per-user BYOK and is
   currently unused — all OCR uses the platform OpenRouter key. DPI defaults to 150.
   `ask?` runs after the render of the page, which can take seconds, and before the model gets
   it. When it gives false, no model gets the page: {:success false :cancelled? true}."
  ([user-id topic-id pdf-bytes page-idx enc-key]
   (extract-text user-id topic-id pdf-bytes page-idx enc-key 150))
  ([user-id topic-id pdf-bytes page-idx enc-key dpi]
   (extract-text user-id topic-id pdf-bytes page-idx enc-key dpi (constantly true)))
  ([user-id topic-id pdf-bytes page-idx _enc-key dpi ask?]
   (let [entry (effective-ocr-model user-id topic-id)
         prepared (prepare-ocr-page pdf-bytes page-idx dpi #{(:shape entry)})]
     (if (ask?)
       (extract-text-with-model user-id (:id entry) prepared)
       {:success false :cancelled? true :error "Scan cancelled"}))))
