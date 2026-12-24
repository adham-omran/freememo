(ns freememo.api
  "REST API handlers for file upload, page text save, and authentication."
  (:require
   [freememo.bundled-tools :as bundled-tools]
   [freememo.pdf :as pdf]
   [freememo.audio :as audio]
   [freememo.epub :as epub]
   [freememo.page-ocr :as page]
   [freememo.db :as db]
   [freememo.auth :as auth]
   [freememo.google-oauth :as google-oauth]
   [freememo.google-drive :as drive]
   [freememo.google-accounts :as gaccounts]
   [freememo.google-docs :as gdocs]
   [freememo.neoreader-sync :as neoreader]
   [freememo.neoreader-kinds :as nrkinds]
   [freememo.deployment-hook :as hook]
   [freememo.extractor :as extractor]
   [freememo.quota :as quota]
   [freememo.commands :as commands]
   [freememo.user-state :as us]
   [freememo.biblio-import :as biblio-import]
   [freememo.browser-anki :as browser-anki]
   [freememo.browser-assistant :as browser-assistant]
   [freememo.browser-generate :as browser-generate]
   [freememo.browser-grade :as browser-grade]
   [freememo.browser-import :as browser-import]
   [freememo.browser-jobs :as browser-jobs]
   [freememo.browser-scan :as browser-scan]
   [freememo.browser-sign-in :as browser-sign-in]
   [freememo.content-type :as ct]
   [freememo.input-check :as input]
   [freememo.util :as util]
   [freememo.import-staging :as staging]
   [freememo.import-activity :as import-activity]
   [freememo.live-doc :as live-doc]
   [freememo.markdown :as md]
   [freememo.poem-import :as poem-import]
   [freememo.url-validate :as url]
   [freememo.csl :as csl]
   [freememo.settings :as settings]
   [freememo.credits :as credits]
   [freememo.wayl :as wayl]
   [freememo.geo :as geo]
   [freememo.config :as config]
   [freememo.client-failure-http :as client-failure-http]
   [freememo.account-export :as account-export]
   [freememo.card-export-http :as card-export-http]
   [freememo.ai-proxy :as ai-proxy]
   [freememo.desktop-auth :as desktop-auth]
   [freememo.release-sessions :as releases]
   [freememo.update-feed :as update-feed]
   [freememo.sync-deletes :as sync-deletes]
   [freememo.sync-server :as sync-server]
   [freememo.announcements :as announcements]
   [freememo.comprehension-http :as comprehension-http]
   [freememo.availability-http :as availability-http]
   [freememo.docs-http :as docs-http]
   [freememo.archive-http :as archive-http]
   [freememo.epub-http :as epub-http]
   [freememo.upload-http :as upload-http]
   [freememo.video-http :as video-http]
   ;; Loaded for its hourly-sweep job: the daily delete of unreferenced media.
   [freememo.media-sweep]
   [freememo.reading-position-http :as reading-position-http]
   [freememo.web-import :as web-import]
   [taoensso.telemere :as tel]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [cheshire.core :as json])
  (:import [org.jsoup Jsoup]
           [java.lang ProcessBuilder$Redirect]))

(defn- error-status
  "Map a result :code to an HTTP status. Defaults to 500."
  [code]
  (case code
    "file-too-large"    413
    "over-quota"        507
    "invalid-file-type" 400
    500))

(defn- json-response
  ([status body] {:status status
                  :headers {"Content-Type" "application/json"}
                  :body (json/generate-string body)}))

(defn- require-auth
  "The account id of a request, or nil (`desktop-auth/requester`)."
  [request]
  (:user-id (desktop-auth/requester request)))

(defn logout-handler [_request]
  {:status 302
   :headers {"Location" "/"}
   :session nil})

(defn- upload-byte-cap
  "Per-upload size cap for `user-id`: their effective `upload_max_bytes`;
   nil when unlimited (0). Backstop in case the Ring middleware is bypassed."
  [user-id]
  (let [cap (quota/get-user-upload-max db/ds user-id)]
    (when-not (quota/unlimited? cap) cap)))

(defn log-upload-failure!
  "Emit :warn so upload failures are diagnosable from app.log. Always
   includes :remote-ip + :user-agent; merges branch-specific data."
  [id request data]
  (tel/log! {:level :warn :id id}
    (merge {:remote-ip (geo/client-ip request)
            :user-agent (get-in request [:headers "user-agent"])}
           data)))

(defn- bytes->magic-hex
  "First 4 bytes as space-separated uppercase hex, e.g. \"50 4B 03 04\"."
  [^bytes b]
  (when (and b (>= (alength b) 4))
    (clojure.string/join " "
      (map #(format "%02X" (aget b %)) (range 4)))))

;; ── Helpers shared by new upload handlers ───────────────────────────

(defn- read-multipart-bytes [tempfile]
  (with-open [in (io/input-stream tempfile)]
    (let [baos (java.io.ByteArrayOutputStream.)]
      (io/copy in baos)
      (.toByteArray baos))))

;; ImageMagick CLI is `magick` on v7 (Homebrew) and `convert` on v6 (Debian/
;; Ubuntu `apt install imagemagick`). Same argument order on both, so we just
;; try the binaries in order and use whichever is present.
;; Windows has no v6 fallback: there `convert` finds System32\convert.exe, a
;; tool that converts a disk to NTFS. The desktop app bundles magick.exe.
(def ^:private imagemagick-bins
  (if (.startsWith (System/getProperty "os.name") "Windows")
    ["magick"]
    ["magick" "convert"]))

(def ^:private imagemagick-timeout-ms
  "Bound on ImageMagick subprocess wall time. A hung/malicious input must not
   pin a Jetty worker thread forever (self-DoS)."
  30000)

(defn- run-imagemagick->jpeg
  "Run `bin path -quality 85 jpeg:-`, returning JPEG bytes or nil.
   nil distinguishes 'binary absent' (IOException) from 'ran but failed'
   (non-zero exit / empty output / timed out)."
  [^String bin ^String path]
  (let [pb (doto (bundled-tools/process-builder [bin path "-quality" "85" "jpeg:-"])
             (.redirectError ProcessBuilder$Redirect/DISCARD))
        proc (.start pb)
        ;; Drain stdout in a future (readAllBytes blocks until EOF) so a JPEG
        ;; larger than the OS pipe buffer can't deadlock the subprocess, and so
        ;; the drain itself can't outlive the timeout below.
        out-fut (future (.readAllBytes (.getInputStream proc)))
        finished? (.waitFor proc imagemagick-timeout-ms java.util.concurrent.TimeUnit/MILLISECONDS)]
    (if-not finished?
      (do (.destroyForcibly proc)
          (future-cancel out-fut)
          nil)
      (let [out (deref out-fut imagemagick-timeout-ms nil)
            code (.exitValue proc)]
        (when (and out (zero? code) (pos? (alength ^bytes out))) out)))))

(defn- magick-image->jpeg
  "Convert the image file at `path` (HEIC/HEIF or any ImageMagick-readable
   format) to JPEG bytes by shelling out to ImageMagick.
   Pre:  an ImageMagick CLI (`magick` or `convert`) is on PATH — provisioned in
         the runtime image.
   Post: returns JPEG bytes on success, or nil if no binary is present, it exits
         non-zero, or produces no output. Orientation is NOT auto-applied — the
         client bakes any rotation in explicitly (image-orientation:none keeps
         the thumbnail matching the server's ImageIO rendering)."
  [^String path]
  (some (fn [bin]
          (try (run-imagemagick->jpeg bin path)
               (catch java.io.IOException _ nil)            ; binary not found — try next
               (catch Exception e
                 (tel/error! {:id ::magick-image->jpeg :bin bin} e)
                 nil)))
    imagemagick-bins))

(defn- quota-info->response [data]
  (case (:reason data)
    :file-too-large (json-response 413 {:success false
                                        :error (str "File exceeds per-file limit (" (:limit data) " bytes)")
                                        :code "file-too-large"
                                        :limit (:limit data) :incoming (:incoming data)})
    :over-quota (json-response 507 {:success false
                                    :error "Storage quota exceeded — delete documents to free space"
                                    :code "over-quota"
                                    :used (:used data) :limit (:limit data) :incoming (:incoming data)})))

(defn- html-default-title [html-str filename]
  (let [doc (Jsoup/parse (or html-str ""))]
    (or (some-> (.selectFirst doc "title") .text str/trim not-empty)
        (some-> (.selectFirst doc "h1") .text str/trim not-empty)
        (some-> (.selectFirst doc "h2") .text str/trim not-empty)
        (when filename (str/replace filename #"(?i)\.(html?|htm)$" ""))
        "Untitled")))

(defn- markdown-default-title [md-content filename]
  (or (md/extract-frontmatter-title md-content)
      (when filename (str/replace filename #"(?i)\.(md|markdown)$" ""))
      "Untitled"))

;; URL import previously lived at /api/upload-url. It now runs through the
;; Electric service in `freememo.import-modal` calling
;; `freememo.web-import/import-url!*` directly — no HTTP endpoint needed.

;; ── /api/upload-file ───────────────────────────────────────────────

(defn- parse-csljson
  "Decode a caller-supplied CSL-JSON string. Returns a map, or nil.

   Pre : `s` is a JSON string, blank, or nil.
   Post: nil for anything that does not parse. A malformed blob costs the
         caller its bibliography, never its import — the same contract
         `zotero-stage-handler` set, which is where this shape started."
  [s]
  (when (and s (not (str/blank? s)))
    (try (json/parse-string s true)
         (catch Exception _ nil))))

(defn- upload-file-response
  "POST /api/upload-file — multipart file.
   Pre:  authenticated; size within cap.
   Post: one of:
         {:success true :upload_id ... :flow \"pdf|epub\" :filename :size} — staged
         {:success true :flow \"html|markdown\" :content :default_title :filename}
         {:success false :error <msg> :code <...>}"
  [request]
  (if-let [user-id (require-auth request)]
    (try
      (if-let [file (get-in request [:params "file"])]
        (let [filename (:filename file)
              mime-type (or (:content-type file) "")
              tempfile (:tempfile file)
              ^bytes bytes (read-multipart-bytes tempfile)
              size (alength bytes)
              cap (upload-byte-cap user-id)]
          (cond
            (and cap (> size cap))
            (do (log-upload-failure! ::upload-file-too-large request
                  {:user-id user-id :filename filename :file-size size :limit cap})
                (json-response 413 {:success false :error (str "File exceeds " cap " bytes")
                                    :code "file-too-large" :limit cap :incoming size}))

            :else
            (let [[kind reject-msg] (ct/classify-multipart filename mime-type bytes)]
              (case kind
                :pdf
                ;; `csljson` carries the page address for a capture, the same
                ;; way `/api/zotero/stage` carries a Zotero item's metadata.
                ;; `create-pdf-topic!` writes no URL of its own, so without
                ;; this a screenshot has nothing to be deduplicated against.
                (let [csl (parse-csljson (get-in request [:params "csljson"]))
                      web-biblio (when csl (csl/csljson->web-biblio csl))
                      page-url (some-> csl :URL not-empty)
                      existing (web-import/existing-pdf-capture user-id page-url)]
                  (if existing
                    (json-response 200 {:success true
                                        :doc_id (:topics/id existing)
                                        :title (:topics/title existing)
                                        :flow "already-exists"})
                    (let [upload-id (staging/stage! user-id bytes filename :pdf
                                      (when web-biblio
                                        {:web-biblio web-biblio :source :capture}))]
                      (json-response 200 {:success true :upload_id upload-id :flow "pdf"
                                          :filename filename :size size}))))

                :epub
                (if (epub/epub-magic-bytes? bytes)
                  (let [upload-id (staging/stage! user-id bytes filename :epub)]
                    (json-response 200 {:success true :upload_id upload-id :flow "epub"
                                        :filename filename :size size}))
                  (do (log-upload-failure! ::upload-file-bad-epub request
                        {:user-id user-id :filename filename :file-size size
                         :magic-hex (bytes->magic-hex bytes)})
                      (json-response 400 {:success false :error "Not a valid EPUB file"
                                          :code "invalid-file-type"})))

                :supermemo
                (let [upload-id (staging/stage! user-id bytes filename :supermemo)]
                  (json-response 200 {:success true :upload_id upload-id :flow "supermemo"
                                      :filename filename :size size}))

                :sphinx
                (let [upload-id (staging/stage! user-id bytes filename :sphinx)]
                  (json-response 200 {:success true :upload_id upload-id :flow "sphinx"
                                      :filename filename :size size}))

                ;; A poem package is validated HERE, not at confirm. The Import
                ;; modal shows a staged summary — title, poet, verse and note
                ;; counts, sources — before the user commits, and that summary
                ;; can only be built from a package whose rules already hold. A
                ;; rejection names the rule it broke (V1 to V8), so the message
                ;; points at a statement in plans/poem-package-format.md §6.
                ;; `confirm-poem-upload!*` validates again: staging hands back
                ;; bytes, and a rule that ran only here is a rule a second caller
                ;; can miss.
                :poem
                (let [r (poem-import/read-package bytes)]
                  (if-not (:ok r)
                    (json-response 400 {:success false :error (:error r)
                                        :code "invalid-file-type"})
                    (let [upload-id (staging/stage! user-id bytes filename :poem)]
                      (json-response 200 {:success true :upload_id upload-id :flow "poem"
                                          :filename filename :size size
                                          :poem (poem-import/summary (:package r))}))))

                :repo
                (let [upload-id (staging/stage! user-id bytes filename :repo)]
                  (json-response 200 {:success true :upload_id upload-id :flow "repo"
                                      :filename filename :size size}))

                :html
                (let [content (String. bytes "UTF-8")
                      default-title (html-default-title content filename)]
                  (json-response 200 {:success true :flow "html"
                                      :content content
                                      :default_title default-title
                                      :filename filename}))

                :markdown
                (let [content (String. bytes "UTF-8")
                      default-title (markdown-default-title content filename)]
                  (json-response 200 {:success true :flow "markdown"
                                      :content content
                                      :default_title default-title
                                      :filename filename}))

                :audio
                ;; Score recordings ("purpose"="score" multipart field) are never
                ;; transcribed — the Whisper cap doesn't apply to them.
                (let [score? (= "score" (get-in request [:params "purpose"]))
                      audio-cap (if score? audio/score-max-bytes audio/max-bytes)]
                  (if (> size audio-cap)
                    (do (log-upload-failure! ::upload-file-audio-too-large request
                          {:user-id user-id :filename filename :file-size size :limit audio-cap})
                        (json-response 413 {:success false
                                            :error (str "Audio exceeds " audio-cap " bytes ("
                                                     (if score? "200 MB Score limit" "25 MB Whisper limit") ")")
                                            :code "file-too-large" :limit audio-cap :incoming size}))
                    (let [upload-id (staging/stage! user-id bytes filename :audio)]
                      (json-response 200 {:success true :upload_id upload-id :flow "audio"
                                          :filename filename :size size}))))

                :reject
                (json-response 400 {:success false :error reject-msg
                                    :code "invalid-file-type"})))))
        (json-response 400 {:success false :error "No file provided"}))
      (catch Exception e
        (tel/error! {:id ::upload-file-handler} e)
        (json-response 500 {:success false :error "Upload failed. Please try again with a different file."})))
    (json-response 401 {:success false :error "Not authenticated"})))

(defn upload-file-handler
  "Pre: the request is multipart. Post: HTML upload advances its existing activity.
   Invariant: other upload types keep their response and lifecycle."
  [request]
  (let [response (upload-file-response request)
        user-id (require-auth request)
        run-id (get-in request [:params "import-run-id"])]
    (when (and user-id run-id)
      (let [body (json/parse-string (:body response) true)]
        (if (and (:success body) (= "html" (:flow body)))
          (import-activity/html-upload-ready! user-id run-id)
          (import-activity/abandon-html! user-id run-id "failure"
            (or (:error body) "The uploaded file is not HTML")))))
    response))

(defn import-activity-handler
  "Pre: authenticated with a UUID run-id. Post: updates only this user's HTML import.
   Invariant: client callbacks cannot terminate server processing."
  [request]
  (if-let [user-id (require-auth request)]
    (let [run-id (get-in request [:params "run-id"])
          action (get-in request [:params "action"])]
      (if-not (and (string? run-id) (uuid? (parse-uuid run-id)))
        (json-response 400 {:success false :error "Invalid import run ID"})
        (case action
          "start" (json-response 200 {:success (boolean (import-activity/start-html! user-id run-id))})
          "cancel" (do (import-activity/abandon-html! user-id run-id "cancelled" nil)
                       (json-response 200 {:success true}))
          "fail" (do (import-activity/abandon-html! user-id run-id "failure"
                       (or (get-in request [:params "error"]) "Import failed"))
                     (json-response 200 {:success true}))
          (json-response 400 {:success false :error "Invalid import activity action"}))))
    (json-response 401 {:success false :error "Not authenticated"})))

;; ── /api/upload-paste ──────────────────────────────────────────────

(defn upload-paste-handler
  "POST /api/upload-paste — {format, title, content, url?} for a paste,
   {capture, content, url, csljson?, version?} for a browser capture.

   Pre:  authenticated; content non-blank. A paste needs a non-blank title and
         a format of \"html\" or \"markdown\". A capture needs neither — the
         server derives the title, because the extension's popup has no field
         for one.
   Post: {:success true :doc_id N} for a paste.
         {:success true :doc_id N :flow \"captured\"|\"already-exists\"} for a
         capture, so the extension can badge a duplicate differently from a
         new topic.
         {:success false :error <msg>} otherwise.
   Inv:  a request with no `capture` flag takes exactly the path it took before
         the capture extension existed — same sanitizing, same de-duplication,
         same response shape."
  [request]
  (if-let [user-id (require-auth request)]
    (try
      (let [format (get-in request [:params "format"])
            title (get-in request [:params "title"])
            content (get-in request [:params "content"])
            url-val (get-in request [:params "url"])
            capture? (= "true" (get-in request [:params "capture"]))
            version? (= "true" (get-in request [:params "version"]))
            csl (parse-csljson (get-in request [:params "csljson"]))]
        (cond
          (str/blank? content)
          (json-response 400 {:success false :error "Content is required"})

          capture?
          (let [r (web-import/capture-page!* user-id
                    {:html content :url url-val :csl csl :version? version?})]
            (cond
              (:ok r)
              (json-response 200 {:success true
                                  :doc_id (:topic-id r)
                                  :title (:title r)
                                  :flow (name (:flow r))})

              ;; `capture-page!*` marks a violated precondition. A missing URL
              ;; or empty content is the extension's mistake, and answering 500
              ;; would tell it to retry something that cannot succeed.
              (= :caller (:blame r))
              (json-response 400 {:success false :error (:error r)})

              :else
              (json-response 500 {:success false :error (:error r)})))

          (str/blank? title)
          (json-response 400 {:success false :error "Title is required"})

          (= format "html")
          (let [r (web-import/import-html!* user-id
                    (get-in request [:params "import-run-id"]) title content url-val)]
            (if (:ok r)
              (json-response 200 {:success true :doc_id (:topic-id r)})
              (json-response 409 {:success false :error (:error r)})))

          (= format "markdown")
          (let [html (md/parse-markdown content)
                topic-id (db/create-markdown-topic! user-id title html)]
            (when topic-id
              (try (biblio-import/prepare-biblio! user-id topic-id nil)
                   (catch Exception e
                     (tel/log! {:level :warn :id ::upload-paste-biblio} (.getMessage e)))))
            (commands/bump! user-id :import-document)
            (json-response 200 {:success true :doc_id topic-id}))

          :else
          (json-response 400 {:success false :error "Unsupported format"})))
      (catch Exception e
        (tel/error! {:id ::upload-paste-handler} e)
        (json-response 500 {:success false :error "Import failed. Please try again."})))
    (json-response 401 {:success false :error "Not authenticated"})))

;; ── /api/upload-staged ─────────────────────────────────────────────

(defn upload-staged-handler
  "POST /api/upload-staged — {upload_id, image_mode?}.
   Pre:  authenticated; upload-id refers to an unclaimed entry staged by this user.
   Post: {:success true :doc_id N} or error JSON.
   Invariant: claim is one-shot — replays return 404."
  [request]
  (if-let [user-id (require-auth request)]
    (try
      (let [upload-id (get-in request [:params "upload_id"])
            image-mode (keyword (or (get-in request [:params "image_mode"]) "reduce"))]
        (cond
          (str/blank? upload-id)
          (json-response 400 {:success false :error "Missing upload_id"})

          :else
          (if-let [entry (staging/claim! user-id upload-id)]
            (let [{:keys [^bytes bytes filename flow extra]} entry
                  web-biblio (:web-biblio extra)]
              (case flow
                :pdf
                (let [result (pdf/save-pdf user-id filename bytes)]
                  (if (:success result)
                    (let [topic-id (:id result)]
                      (commands/bump! user-id :import-document)
                      (try (biblio-import/prepare-biblio! user-id topic-id web-biblio)
                           (catch Exception e
                             (tel/log! {:level :warn :id ::upload-staged-pdf-biblio}
                               (.getMessage e))))
                      (json-response 200 {:success true :doc_id topic-id}))
                    (do (log-upload-failure! ::upload-staged-pdf-error request
                          {:user-id user-id :filename filename
                           :reason (:error result) :code (:code result)})
                        (json-response (error-status (:code result))
                          (cond-> {:success false :error (:error result)}
                            (:code result) (assoc :code (:code result))
                            (:used result) (assoc :used (:used result))
                            (:limit result) (assoc :limit (:limit result)))))))

                ;; No :epub branch. This route's only caller is the Zotero
                ;; picker, and `zotero-stage-handler` stages `:pdf` and nothing
                ;; else, so an EPUB never reaches here. The EPUB commit path is
                ;; `web-import/confirm-staged-upload!*`, which the import modal
                ;; calls. A duplicate here predated that service and drifted from
                ;; it — see plans/large-epub-import.md §4.3.
                (json-response 400 {:success false :error (str "Unknown flow: " flow)})))
            (json-response 404 {:success false :error "Upload not found or expired"}))))
      (catch clojure.lang.ExceptionInfo e
        (let [data (ex-data e)]
          (cond
            (quota/quota-error? data) (quota-info->response data)
            (quota/user-not-found? data) (upload-http/stale-session-response)
            :else (do (tel/error! {:id ::upload-staged-handler} e)
                      (json-response 500 {:success false :error "Import failed. Please try again."})))))
      (catch Exception e
        (tel/error! {:id ::upload-staged-handler} e)
        (json-response 500 {:success false :error "Import failed. Please try again."})))
    (json-response 401 {:success false :error "Not authenticated"})))

;; ── /api/zotero/stage — accept PDF bytes from the FreeMemo Zotero plugin ──
;;
;; All Zotero I/O now lives in the browser, mediated by the FreeMemo
;; for-Zotero plugin. The browser fetches bytes + CSL-JSON from the plugin's
;; loopback endpoints and POSTs them here for staging. Server stays the
;; trust boundary: it re-enforces the size cap and runs the CSL → web-biblio
;; conversion before handing off to staging/stage!.

(defn zotero-stage-handler
  "POST /api/zotero/stage — multipart {file, filename?, csljson?}.
   Pre:  authenticated; Zotero enabled in settings; file is PDF bytes from
         the FreeMemo Zotero plugin; csljson is optional raw CSL-JSON for
         the parent item (JSON-encoded string).
   Post: {:success true :upload_id ... :flow \"pdf\" :filename :size}.
   Blame: 413 when bytes exceed per-file cap (caller); 400 missing file;
          401 unauthenticated; 403 Zotero disabled."
  [request]
  (if-let [user-id (require-auth request)]
    (if-not (= "true" (db/get-setting user-id settings/ZOTERO_ENABLED))
      (json-response 403 {:success false :error "Zotero is not enabled"})
      (try
        (if-let [file (get-in request [:params "file"])]
          (let [filename    (or (not-empty (get-in request [:params "filename"]))
                                (:filename file)
                                "attachment.pdf")
                csljson-str (get-in request [:params "csljson"])
                csljson     (when (and csljson-str (not (str/blank? csljson-str)))
                              (try (json/parse-string csljson-str true)
                                   (catch Exception _ nil)))
                web-biblio  (csl/csljson->web-biblio csljson)
                ^bytes bytes (read-multipart-bytes (:tempfile file))
                size        (alength bytes)
                cap         (upload-byte-cap user-id)]
            (cond
              (and cap (> size cap))
              (do (log-upload-failure! ::zotero-stage-too-large request
                    {:user-id user-id :filename filename :file-size size :limit cap})
                  (json-response 413 {:success false
                                      :error (str "File exceeds " cap " bytes")
                                      :code "file-too-large"
                                      :limit cap :incoming size}))

              :else
              (let [upload-id (staging/stage! user-id bytes filename :pdf
                                {:web-biblio web-biblio
                                 :source     :zotero})]
                (json-response 200 {:success true
                                    :upload_id upload-id
                                    :flow      "pdf"
                                    :filename  filename
                                    :size      size}))))
          (json-response 400 {:success false :error "Missing file"}))
        (catch clojure.lang.ExceptionInfo e
          (let [data (ex-data e)]
            (cond
              (quota/quota-error? data) (quota-info->response data)
              (quota/user-not-found? data) (upload-http/stale-session-response)
              :else (do (tel/error! {:id ::zotero-stage} e)
                        (json-response 500 {:success false :error "Stage failed"})))))
        (catch Exception e
          (tel/error! {:id ::zotero-stage} e)
          (json-response 500 {:success false :error "Stage failed"}))))
    (json-response 401 {:success false :error "Not authenticated"})))

(defn create-topic-handler [request]
  (if-let [user-id (require-auth request)]
    (try
      (let [requested-title (get-in request [:params "title"])
            title (if (str/blank? requested-title) (util/default-topic-title) requested-title)
            {:keys [topic-id]} (db/create-standalone-topic! user-id title)]
        (if topic-id
          (do
            ;; Was a stale-view gap pre-registry: no bump, so Library missed
            ;; new standalone topics until an unrelated mutation fired.
            (commands/bump! user-id :import-document)
            (json-response 200 {:success true :doc_id topic-id}))
          (json-response 500 {:success false :error "Failed to create topic"})))
      (catch Exception e
        (tel/error! {:id ::create-topic-handler} e)
        (json-response 500 {:success false :error "Failed to create topic. Please try again."})))
    (json-response 401 {:success false :error "Not authenticated"})))

(defn create-live-doc-handler
  "POST /api/create-live-doc — create an empty Live Document.
   Pre:  authenticated.
   Post: {:success true :doc_id N} for a kind='pdf', is_live=true topic with no
         blob yet, or error JSON."
  [request]
  (if-let [user-id (require-auth request)]
    (try
      (let [topic (db/create-live-doc! user-id)
            topic-id (:topics/id topic)]
        (commands/bump! user-id :import-document)
        (json-response 200 {:success true :doc_id topic-id}))
      (catch Exception e
        (tel/error! {:id ::create-live-doc-handler} e)
        (json-response 500 {:success false :error "Failed to create Live Document. Please try again."})))
    (json-response 401 {:success false :error "Not authenticated"})))

(defn append-images-handler
  "POST /api/append-images — multipart {doc_id, images (1..N image parts),
   rotations (JSON int array), crops (JSON array of {x,y,w,h}|null)}.
   `rotations`/`crops` are index-aligned to `images`; both are optional and
   default per-entry to no rotation / no crop.
   Pre:  authenticated; doc_id is a kind='pdf', is_live=true topic owned by caller;
         every part is image/*; combined size within the per-file cap.
   Post: each image appended as an A4 page → {:success true :pages_added K :doc_id N}."
  [request]
  (if-let [user-id (require-auth request)]
    (try
      (let [doc-id (some-> (get-in request [:params "doc_id"]) parse-long)
            raw (get-in request [:params "images"])
            parts (cond (nil? raw) [] (sequential? raw) raw :else [raw])
            rotations (some->> (get-in request [:params "rotations"])
                        (#(try (json/parse-string %) (catch Exception _ nil)))
                        (mapv #(let [d (mod (long (if (number? %) % 0)) 360)]
                                 (if (zero? (mod d 90)) d 0))))
            clamp01 (fn [v] (-> (if (number? v) (double v) 0.0) (max 0.0) (min 1.0)))
            crops (some->> (get-in request [:params "crops"])
                    (#(try (json/parse-string %) (catch Exception _ nil)))
                    (mapv (fn [c]
                            (when (map? c)
                              (let [x (clamp01 (get c "x")) y (clamp01 (get c "y"))
                                    w (clamp01 (get c "w")) h (clamp01 (get c "h"))]
                                (when (and (pos? w) (pos? h)) {:x x :y y :w w :h h}))))))
            topic (when doc-id (db/get-topic-for-user user-id doc-id))]
        (cond
          (nil? doc-id)
          (json-response 400 {:success false :error "Missing doc_id"})

          (nil? topic)
          (json-response 404 {:success false :error "Document not found"})

          (not (and (= (:topics/kind topic) "pdf") (:topics/is_live topic)))
          (json-response 400 {:success false :error "Not a Live Document"})

          (empty? parts)
          (json-response 400 {:success false :error "No images provided"})

          (some #(not (re-find #"^image/" (or (:content-type %) ""))) parts)
          (json-response 400 {:success false :error "Only image uploads are supported"})

          :else
          (let [images (mapv #(read-multipart-bytes (:tempfile %)) parts)
                total (reduce + (map alength images))
                cap (upload-byte-cap user-id)]
            (if (and cap (> total cap))
              (do (log-upload-failure! ::append-images-too-large request
                    {:user-id user-id :doc-id doc-id :batch-size total :limit cap})
                  (json-response 413 {:success false :error (str "Batch exceeds " cap " bytes")
                                      :code "file-too-large" :limit cap :incoming total}))
              (let [r (live-doc/append-images! user-id doc-id images rotations crops)]
                (if (:success r)
                  (do (commands/bump! user-id :append-images)
                      (json-response 200 {:success true :pages_added (:pages-added r) :doc_id doc-id}))
                  (json-response (error-status (:code r))
                    (cond-> {:success false :error (:error r)}
                      (:code r) (assoc :code (:code r))
                      (:used r) (assoc :used (:used r))
                      (:limit r) (assoc :limit (:limit r))))))))))
      (catch Exception e
        (tel/error! {:id ::append-images-handler} e)
        (json-response 500 {:success false :error "Append failed. Please try again."})))
    (json-response 401 {:success false :error "Not authenticated"})))

(defn heic-preview-handler
  "POST /api/heic-preview — multipart {image}. Convert one uploaded image
   (HEIC/HEIF or any ImageMagick-readable format) to JPEG and return the raw
   bytes. Stateless: nothing is persisted.
   Pre:  authenticated; `image` part present.
   Post: 200 image/jpeg body on success; 400 when missing/undecodable; 401/500
         JSON otherwise."
  [request]
  (if-let [user-id (require-auth request)]
    (try
      (let [tempfile (get-in request [:params "image" :tempfile])]
        (if (nil? tempfile)
          (json-response 400 {:success false :error "No image provided"})
          (if-let [jpeg (magick-image->jpeg (.getAbsolutePath ^java.io.File tempfile))]
            {:status 200
             :headers {"Content-Type" "image/jpeg"}
             :body (java.io.ByteArrayInputStream. jpeg)}
            (json-response 400 {:success false :error "Unreadable image"
                                :code "invalid-file-type"}))))
      (catch Exception e
        (tel/error! {:id ::heic-preview-handler} e)
        (json-response 500 {:success false :error "Conversion failed. Please try again."})))
    (json-response 401 {:success false :error "Not authenticated"})))

(defn upload-media-handler
  "Accept a multipart media upload (images; MP3 clips for Score cards),
   dedup by (user, sha256), return media id."
  [request]
  (if-let [user-id (require-auth request)]
    (try
      (if-let [file (get-in request [:params "file"])]
        (let [filename (:filename file)
              mime-type (or (:content-type file) "application/octet-stream")
              tempfile (:tempfile file)
              bytes (read-multipart-bytes tempfile)
              size (alength bytes)
              cap (upload-byte-cap user-id)
              media-kind (cond
                           (re-find #"^image/" mime-type) "image"
                           (= "audio/mpeg" mime-type) "audio"
                           :else nil)]
          (cond
            (nil? media-kind)
            (json-response 400 {:success false :error "Only image and MP3 uploads are supported"})

            (and cap (> size cap))
            (do (log-upload-failure! ::upload-media-too-large request
                  {:user-id user-id :filename filename :file-size size :limit cap})
                (json-response 413 {:success false :error (str "File exceeds " cap " bytes")
                                    :code "file-too-large" :limit cap :incoming size}))

            :else
            (let [id (db/upsert-media! {:user-id user-id
                                        :kind media-kind
                                        :bytes bytes
                                        :mime-type mime-type})]
              (json-response 200 {:success true :id id}))))
        (json-response 400 {:success false :error "No file provided"}))
      ;; A full storage quota is the reader's to fix, not a server fault: it
      ;; answers 507 "over-quota", which the assistant composer names
      ;; (plans/assistant-enable-attaching-images.md D16).
      (catch clojure.lang.ExceptionInfo e
        (let [data (ex-data e)]
          (cond
            (quota/quota-error? data) (quota-info->response data)
            (quota/user-not-found? data) (upload-http/stale-session-response)
            :else (do (tel/error! {:id ::upload-media-handler} e)
                      (json-response 500 {:success false
                                          :error "Upload failed. Please try again."})))))
      (catch Exception e
        (tel/error! {:id ::upload-media-handler} e)
        (json-response 500 {:success false :error "Upload failed. Please try again."})))
    (do (log-upload-failure! ::upload-media-not-authenticated request {})
        (json-response 401 {:success false :error "Not authenticated"}))))

(defn get-media-handler
  "Serve media bytes by id, auth-checked per user. The bytes go out in chunks
   (`db/open-media-stream`), never whole."
  [request]
  (if-let [user-id (require-auth request)]
    (try
      (let [uri (:uri request)
            media-id (-> uri (clojure.string/split #"/") last parse-long)
            row (db/get-media-info media-id)
            stream (when (= (:media/user_id row) user-id) (db/open-media-stream media-id))]
        (cond
          (nil? row)
          {:status 404 :body "Not found"}

          (not= (:media/user_id row) user-id)
          {:status 403 :body "Forbidden"}

          (nil? stream)
          {:status 404 :body "Not found"}

          :else
          {:status 200
           :headers {"Content-Type" (:media/mime_type row)
                     "Content-Length" (str (:length stream))
                     "Cache-Control" "private, max-age=86400"}
           :body (:stream stream)}))
      (catch Exception e
        (tel/error! {:id ::get-media-handler} e)
        {:status 500 :body "Internal server error"}))
    {:status 401 :body "Not authenticated"}))

(defn get-pdf-handler
  "Serve PDF file by topic ID from database, in chunks
   (`db/open-topic-file-stream`)."
  [request]
  (if-let [user-id (require-auth request)]
    (try
      (let [uri (:uri request)
            topic-id (-> uri (clojure.string/split #"/") last parse-long)
            topic (db/get-topic topic-id)]
        (if (and topic (= (:topics/user_id topic) user-id))
          (if-let [file (db/open-topic-file-stream topic-id "main")]
            {:status 200
             ;; Live Documents mutate the blob behind this stable URL on every
             ;; append; the IndexedDB cache (pdf-cache) is the perf layer, so a
             ;; second HTTP cache here would only be a stale source.
             :headers {"Content-Type" "application/pdf"
                       "Cache-Control" "no-store"
                       ;; A title may hold a quotation mark, a slash or a
                       ;; non-Latin script — `sanitize-title` keeps all three.
                       ;; `content-disposition` is what makes this one header
                       ;; line whatever the title is.
                       "Content-Disposition" (input/content-disposition
                                               "inline" (:topics/title topic) ".pdf")
                       "Content-Length" (str (:length file))}
             :body (:stream file)}
            {:status 404
             :body "PDF not found"})
          {:status 404
           :body "PDF not found"}))
      (catch Exception e
        (tel/error! {:id ::get-pdf-handler} e)
        {:status 500
         :body "Internal server error"}))
    {:status 302
     :headers {"Location" "/"}
     :body ""}))

(def ^:private audio-role-kinds
  "Topic kinds whose audio lives under role='audio' rather than role='main'.
   `score` owns a PDF at 'main' and its recording at 'audio'; `video` owns
   nothing at 'main' (the video is a large object) and the ffmpeg-extracted MP3
   at 'audio'. Every other kind keeps a single 'main' blob."
  #{"score" "video"})

(defn get-audio-handler
  "Serve an audio topic's file by topic ID. Unlike PDF, the Content-Type is read
   from topic_files.mime_type since audio formats vary. Score and video topics
   keep their audio under role='audio'."
  [request]
  (if-let [user-id (require-auth request)]
    (try
      (let [uri (:uri request)
            topic-id (-> uri (clojure.string/split #"/") last parse-long)
            topic (db/get-topic topic-id)]
        (if (and topic (= (:topics/user_id topic) user-id))
          (if-let [file (db/open-topic-file-stream topic-id
                          (if (audio-role-kinds (:topics/kind topic)) "audio" "main"))]
            {:status 200
             :headers {"Content-Type" (or (:mime-type file) "audio/mpeg")
                       "Content-Length" (str (:length file))
                       ;; No extension: audio formats vary and `topic_files`
                       ;; records a mime type, not a suffix. The Content-Type
                       ;; above is what the player reads either way.
                       "Content-Disposition" (input/content-disposition
                                               "inline" (:topics/title topic) nil)}
             :body (:stream file)}
            {:status 404 :body "Audio not found"})
          {:status 404 :body "Audio not found"}))
      (catch Exception e
        (tel/error! {:id ::get-audio-handler} e)
        {:status 500 :body "Internal server error"}))
    {:status 302
     :headers {"Location" "/"}
     :body ""}))

(defn google-auth-handler [request]
  (if-not (google-oauth/configured?)
    {:status 503
     :headers {"Content-Type" "text/plain"}
     :body "Google sign-in is not configured (missing credentials)"}
    (let [state (str (random-uuid))]
      {:status 302
       :headers {"Location" (google-oauth/auth-url state)}
       :session (desktop-auth/carry-return (:session request) {:oauth-state state})})))

(defn- google-sign-in-callback
  "The sign-in branch of `google-callback-handler`.
   Pre:  the callback's `state` is NOT a Drive authorization state.
   Post: 302 to `desktop-auth/return-path` with a signed-in session, or 302 to
         `/` with an :auth-error. A failure keeps the pending return path, so the
         next attempt still lands there."
  [request]
  (let [code (get-in request [:params "code"])
        state (get-in request [:params "state"])
        expected-state (get-in request [:session :oauth-state])]
    (cond
      (not= state expected-state)
      {:status 302
       :headers {"Location" "/"}
       :session (desktop-auth/carry-return (:session request)
                  {:auth-error "OAuth state mismatch — please try again"})}

      (clojure.string/blank? code)
      {:status 302
       :headers {"Location" "/"}
       :session (desktop-auth/carry-return (:session request)
                  {:auth-error "Google sign-in was cancelled"})}

      :else
      (try
        (let [claims (google-oauth/exchange-code code)
              google-sub (str (:sub claims))
              email (str (:email claims))
              display-name (str (:name claims))
              {:keys [user-id new?]} (google-oauth/find-or-create-user google-sub email display-name)]
          ;; One-time signup credit grant (idempotent; no-op in self-host).
          (try (db/grant-signup-credits! user-id)
               (catch Exception e (tel/error! {:id ::signup-grant} e)))
          ;; `new?` is the only signal that this is a signup rather than a login,
          ;; and it survives only as far as the session — the shell response this
          ;; redirect provokes is where the deployment hook can act on it.
          ;; `landing` is bound once and used twice on purpose: the hook may only
          ;; act on a request for the path we send the browser to, so the two must
          ;; be the same value, not two literals that agree today.
          ;; A pending desktop sign-in lands back on its authorize page, and one
          ;; that started at /app/ lands there. The conversion flag then names
          ;; that path, which the shell never serves, so such a signup reports
          ;; no conversion.
          (let [landing (desktop-auth/return-path (:session request))]
            {:status 302
             :headers {"Location" landing}
             :session (hook/on-signup {:user-id user-id} new? landing)}))
        (catch Exception e
          (tel/error! {:id ::google-callback-handler} e)
          {:status 302
           :headers {"Location" "/"}
           :session (desktop-auth/carry-return (:session request)
                      {:auth-error "Google sign-in failed — please try again"})})))))

(defn- google-drive-callback
  "The Drive branch of `google-callback-handler`.
   Pre:  `authorization-state?` is true for this request's `state`, and the
         session holds the identical string this flow stored.
   Post: 302 to the `return_to` the state carries, and a stored refresh token on
         success. Any failure adds :drive-error and changes nothing else — the
         user stays signed in either way.
   Inv:  only an app-relative path is honored as a redirect target. An absolute
         URL in the state would otherwise make this an open redirect."
  [request]
  (let [state (get-in request [:params "state"])
        code (get-in request [:params "code"])
        expected (get-in request [:session :drive-oauth-state])
        user-id (require-auth request)
        {:keys [return-to]} (drive/parse-state state)
        landing (if (and return-to
                      (str/starts-with? return-to "/")
                      (not (str/starts-with? return-to "//")))
                  return-to
                  "/library/documents")
        session (dissoc (:session request) :drive-oauth-state)
        back (fn [s] {:status 302 :headers {"Location" landing} :session s})]
    (cond
      (nil? user-id) (back (assoc session :drive-error "Sign in before connecting Drive"))
      (not= state expected) (back (assoc session :drive-error "Drive authorization state mismatch"))
      (str/blank? code) (back (assoc session :drive-error "Drive authorization was cancelled"))
      :else
      (try
        (if (drive/store-refresh-token! user-id code)
          (back session)
          (back (assoc session :drive-error
                  "Google granted no offline access — try again and accept the prompt")))
        (catch Exception e
          (tel/error! {:id ::google-drive-callback} e)
          (back (assoc session :drive-error "Connecting Google Drive failed")))))))

(defn- app-relative-path
  "Post: `path` when it is an app-relative path, else `fallback`. An absolute
   URL in an OAuth state would otherwise make a callback an open redirect."
  [path fallback]
  (if (and path (str/starts-with? path "/") (not (str/starts-with? path "//")))
    path
    fallback))

(defn- google-account-callback
  "The connected-account branch of `google-callback-handler`
   (plans/google-docs-pull.md, row 2.1).
   Pre:  `gaccounts/authorization-state?` is true for this request's `state`.
   Post: 302 to the `return_to` the state carries. On success the account is
         stored. On failure the redirect goes to the Google accounts section of
         Settings, where `google-accounts-section` renders the stored message
         beside the Connect link, and nothing is stored. A cancelled connection
         says nothing. The user stays signed in either way."
  [request]
  (let [state (get-in request [:params "state"])
        code (get-in request [:params "code"])
        expected (get-in request [:session :google-account-oauth-state])
        user-id (require-auth request)
        landing (app-relative-path (:return-to (gaccounts/parse-state state)) "/settings")
        back {:status 302 :headers {"Location" landing}
              :session (dissoc (:session request) :google-account-oauth-state)}
        fail! (fn [msg]
                (when user-id
                  (gaccounts/record-connect-error! user-id msg)
                  (commands/bump! user-id :set-setting))
                (assoc-in back [:headers "Location"] "/settings#settings-google"))]
    (cond
      (nil? user-id) back
      (not= state expected) (fail! "Connecting the Google account failed: the request did not match. Try again.")
      (str/blank? code) back
      :else
      (try
        (let [r (gaccounts/connect! user-id code)]
          (if (:ok r)
            (do (gaccounts/clear-connect-error! user-id)
                (commands/bump! user-id :set-setting)
                back)
            (fail! (:error r))))
        (catch Exception e
          (tel/error! {:id ::google-account-callback} e)
          (fail! "Connecting the Google account failed. Try again."))))))

(defn google-callback-handler
  "GET /auth/google/callback — the ONE registered Google redirect URI.
   Pre:  Google sent a `state` this app built: a sign-in nonce, a Drive
         authorization state, or a connected-account state.
   Post: dispatches to the branch that state belongs to. Every flow shares this
         URI so a deployment registers exactly one redirect URI in Cloud
         Console, now and for every environment it ever adds."
  [request]
  (let [state (get-in request [:params "state"])]
    (cond
      (drive/authorization-state? state) (google-drive-callback request)
      (gaccounts/authorization-state? state) (google-account-callback request)
      :else (google-sign-in-callback request))))

(defn google-account-authorize-handler
  "GET /auth/google/account — start connecting a Google account
   (plans/google-docs-pull.md, row 2.1).
   Pre:  authenticated; Google OAuth is configured.
   Post: 302 to Google's account chooser, with the flow's state in the session.
         The state carries `return_to`, so the callback returns the user to the
         page they clicked from."
  [request]
  (if-not (require-auth request)
    {:status 302 :headers {"Location" "/"} :body ""}
    (if-not (google-oauth/configured?)
      (json-response 503 {:success false :error "Google is not configured"})
      (let [return-to (app-relative-path (get-in request [:params "return_to"]) "/settings")
            state (gaccounts/authorization-state (str (random-uuid)) return-to)]
        (when-let [user-id (require-auth request)]
          (gaccounts/clear-connect-error! user-id))
        {:status 302
         :headers {"Location" (gaccounts/authorize-url state)}
         :session (assoc (:session request) :google-account-oauth-state state)}))))

(defn gdoc-picker-token-handler
  "GET /api/gdoc/picker-token?account=<sub> — what the Picker needs to browse
   one connected account's Drive.
   Pre:  authenticated; `account` is a connected account's sub.
   Post: {:success true :token s :app_id s}, or {:success false :error s} with
         :reconnect true when the account must be connected again. The Picker
         shows the Drive of the account whose token it holds, which is what
         lets a browser signed in to a personal account browse a work Drive."
  [request]
  (if-let [user-id (require-auth request)]
    (let [sub (get-in request [:params "account"])]
      (cond
        (str/blank? sub) (json-response 400 {:success false :error "Missing account"})
        (nil? (drive/app-id))
        (json-response 200 {:success false
                            :error "Google client id carries no project number. The Picker cannot run."})
        :else
        (let [r (gaccounts/access-token user-id sub)]
          (json-response 200 (if (:ok r)
                               {:success true :token (:token r) :app_id (drive/app-id)}
                               (cond-> {:success false :error (:error r)}
                                 (:reconnect? r) (assoc :reconnect true)))))))
    (json-response 401 {:success false :error "Not authenticated"})))

(defn gdoc-import-handler
  "POST /api/gdoc/import — import a Doc the user just picked.
   Pre:  authenticated; params `account` (a connected sub) and `file_id`, which
         the user picked in the Picker with that account's token.
   Post: {:success true :topic_id n}, or {:success false :error s}. A Doc
         already imported answers its existing root as :topic_id. The status is
         200 for a reported failure, as the NeoReader sync's is."
  [request]
  (if-let [user-id (require-auth request)]
    (let [sub (get-in request [:params "account"])
          file-id (get-in request [:params "file_id"])]
      (if (or (str/blank? sub) (str/blank? file-id))
        (json-response 400 {:success false :error "Missing account or file_id"})
        (try
          (let [r (gdocs/import! user-id sub file-id)]
            (json-response 200 (cond-> {:success (boolean (:ok r))}
                                 (:topic-id r) (assoc :topic_id (:topic-id r))
                                 (:error r) (assoc :error (:error r)))))
          (catch Exception e
            (tel/error! {:id ::gdoc-import-handler} e)
            (json-response 500 {:success false :error "The import failed. Try again."})))))
    (json-response 401 {:success false :error "Not authenticated"})))

;; ── NeoReader sync (plans/boox-neoreader-google-drive-sync.md) ─────────────
;;
;; These live on HTTP rather than in an Electric server block on purpose.
;; `freememo.neoreader-sync` and `freememo.google-drive` are `.clj` namespaces,
;; and `(e/server (neoreader/sync-document! …))` compiles the symbol on the CLJS
;; peer too, where a CLJ-only var does not exist. `epub.clj`, reached from this
;; file, is the precedent.

(defn drive-authorize-handler
  "GET /auth/google/drive — start the Drive consent flow.
   Pre:  authenticated; Google OAuth is configured.
   Post: 302 to Google, with the flow's state in the session. The state carries
         `return_to`, so the shared callback can send the user back to the
         document they clicked from.
   Note: only this route is Drive-specific. The RETURN trip lands on
         `/auth/google/callback`, the one URI Cloud Console knows."
  [request]
  (if-not (require-auth request)
    (json-response 401 {:success false :error "Not authenticated"})
    (if-not (google-oauth/configured?)
      (json-response 503 {:success false :error "Google is not configured"})
      ;; The state is built once and used twice — as the URL's `state` and as the
      ;; session copy the callback compares. Two literals that agree today would
      ;; be two that can drift.
      (let [return-to (or (get-in request [:params "return_to"]) "/library/documents")
            state (drive/authorization-state (str (random-uuid)) return-to)]
        {:status 302
         :headers {"Location" (drive/authorize-url state)}
         :session (assoc (:session request) :drive-oauth-state state)}))))

(defn drive-picker-token-handler
  "GET /api/neoreader/picker-token — vend what the Google Picker needs.
   Pre:  authenticated.
   Post: {:success true :token s :app_id s} when Drive is connected, else
         {:success false :reauthorize true} — the browser then sends the user
         through /auth/google/drive. The same credential serves the Picker and
         the server-side download, so there is one grant and one consent.
   Post: a client id with no derivable project number reports :success false with
         an error instead of vending a token. The Picker REQUIRES the app id under
         `drive.file`, and a pick without it grants nothing — the user would sync
         and get a 404 naming the file, with no hint at the real cause."
  [request]
  (if-let [user-id (require-auth request)]
    (if-let [app-id (drive/app-id)]
      (if-let [token (drive/access-token user-id)]
        (json-response 200 {:success true :token token :app_id app-id})
        (json-response 200 {:success false :reauthorize true}))
      (json-response 200 {:success false
                          :error "Google client id carries no project number — the Picker cannot run"}))
    (json-response 401 {:success false :error "Not authenticated"})))

(defn- param-long
  "Pre : `request` is a Ring request; `k` is a param name.
   Post: the param as a long, or nil when absent or not an integer. A caller
         that gets nil owes the client a 400 — never a parse exception."
  [request k]
  (let [v (get-in request [:params k])]
    (when-not (str/blank? v)
      (try (Long/parseLong (str/trim v)) (catch Exception _ nil)))))

(defn- syncable-topic-for
  "Pre : `user-id` is authenticated.
   Post: the topic row when it exists, belongs to this user, and is a kind
         `neoreader-kinds/syncable-kind?` accepts; otherwise nil. One check for
         both handlers, so neither can sync a document the user does not own.
   Inv : the kind set lives in `freememo.neoreader-kinds`, which the Library row
         action reads too. A literal here would let the button and this route
         disagree — the button would appear and the route would 404."
  [user-id topic-id]
  (let [t (db/get-topic-for-user user-id topic-id)]
    (when (nrkinds/syncable-kind? (:topics/kind t)) t)))

(defn neoreader-bind-handler
  "POST /api/neoreader/bind — remember which Drive file a document syncs from.
   Pre:  authenticated; params topic_id and file_id; the user picked `file_id` in
         the Picker, which is what grants the app per-file access to it.
   Post: {:success true :name s}. `name` is best-effort and nil on failure — it
         is shown to the user and nothing branches on it."
  [request]
  (if-let [user-id (require-auth request)]
    (let [topic-id (param-long request "topic_id")
          file-id (get-in request [:params "file_id"])]
      (cond
        (nil? topic-id) (json-response 400 {:success false :error "Missing topic_id"})
        (str/blank? file-id) (json-response 400 {:success false :error "Missing file_id"})
        (nil? (syncable-topic-for user-id topic-id))
        (json-response 404 {:success false :error "No syncable document with that id"})
        :else
        (do (neoreader/bind-file! user-id topic-id file-id)
            (json-response 200 {:success true
                                :name (some-> (drive/access-token user-id)
                                        (drive/file-name file-id))}))))
    (json-response 401 {:success false :error "Not authenticated"})))

(defn- record-neoreader-outcome!
  "Write the outcome of one sync where the Activity reporter reads it.
   Pre : called INSIDE `us/with-in-flight`, so membership is still published.
   Post: the document's summary or error is stored under its topic id, and the
         other is cleared. A sync that needs a file pick records neither: the
         browser answers it at once, and there is nothing to report. A
         reauthorize records a summary, since the browser sends the user to
         Google next and the failure is already being handled."
  [user-id topic-id r]
  (let [errors (us/get-atom user-id :neoreader-sync-errors)
        results (us/get-atom user-id :neoreader-sync-results)]
    (cond
      (:ok r)
      (do (swap! errors dissoc topic-id)
          (swap! results assoc topic-id (neoreader/summary r)))

      (:needs-pick? r) nil

      (:reauthorize? r)
      (swap! results assoc topic-id "Google Drive access expired. Reconnecting.")

      :else
      (do (swap! results dissoc topic-id)
          (swap! errors assoc topic-id (:error r))))
    nil))

(defn- run-neoreader-sync!
  "Run one sync as an Activity (`:neoreader-sync`, plans/remove-toasts.md 2.4.4).
   Post: the `sync-document!` result map, or `{:ok false :exception e}` when it
         threw. The error is stored BEFORE membership drops, which is what lets
         the reporter close the row as failed. A document with no bound file
         does no work, so it publishes no membership and opens no row.
         `us/with-in-flight` calls `us/work-started!` after publishing, so a
         short sync is still seen. No branch throws: the binding lookup and the
         unbound sync are guarded too, so the handler always answers JSON."
  [user-id topic-id]
  (let [failed (fn [e]
                 (tel/error! {:id ::neoreader-sync-handler} e)
                 {:ok false :exception e
                  :error "NeoReader sync failed. Please try again."})]
    (try
      (if-not (neoreader/bound-file-id user-id topic-id)
        (neoreader/sync-document! user-id topic-id)
        (us/with-in-flight user-id :neoreader-syncs topic-id
          (swap! (us/get-atom user-id :neoreader-sync-errors) dissoc topic-id)
          (swap! (us/get-atom user-id :neoreader-sync-results) dissoc topic-id)
          (let [r (try
                    (neoreader/sync-document! user-id topic-id)
                    (catch Exception e (failed e)))]
            (record-neoreader-outcome! user-id topic-id r)
            r)))
      (catch Exception e (failed e)))))

(defn neoreader-sync-handler
  "POST /api/neoreader/sync — run one sync.
   Pre:  authenticated; param topic_id names an EPUB or PDF document this user owns.
   Post: {:success true …}, or {:success false :error msg} with :reauthorize or
         :needs_pick set when the browser can act on it. The status is 200 for a
         reported failure — the browser reads :success, and a 5xx here would look
         like a server fault rather than a sync that could not run.
   Post: the outcome is the `:neoreader-sync` Activity row: its summary beside
         the counts that produced it, or its error. Nothing else reports it.
         :needs_pick is the one outcome with no row: the browser answers it by
         opening the Picker."
  [request]
  (if-let [user-id (require-auth request)]
    (let [topic-id (param-long request "topic_id")]
      (if (or (nil? topic-id) (nil? (syncable-topic-for user-id topic-id)))
        (json-response 400 {:success false :error "Missing or unknown topic_id"})
        (let [r (run-neoreader-sync! user-id topic-id)]
          (cond
            (:exception r)
            (json-response 500 {:success false :error "Sync failed. Please try again."})

            (:ok r)
            (json-response 200 {:success true
                                :counts (:counts r)
                                :sections (:sections-written r)
                                :notes (:notes r)})

            (:needs-pick? r)
            (json-response 200 {:success false :needs_pick true :error (:error r)})

            :else
            (json-response 200 (cond-> {:success false :error (:error r)}
                                 (:reauthorize? r) (assoc :reauthorize true)))))))
    (json-response 401 {:success false :error "Not authenticated"})))

(defn- authenticate->session-response
  "Shared username/password auth → 302 redirect carrying the session.
   Post: success → :session {:user-id N}; blank/failure → :session {:auth-error …}.
         A pending return path survives the session replacement, and a success
         lands on it (desktop-auth/return-path)."
  [old-session username password]
  (if (or (str/blank? username) (str/blank? password))
    {:status 302
     :headers {"Location" "/"}
     :session (desktop-auth/carry-return old-session {:auth-error "Missing user or password"})}
    (let [result (auth/authenticate username password)]
      (if (:success result)
        {:status 302
         :headers {"Location" (desktop-auth/return-path old-session)}
         :session {:user-id (:user-id result)}}
        {:status 302
         :headers {"Location" "/"}
         :session (desktop-auth/carry-return old-session {:auth-error (:error result)})}))))

(defn login-handler
  "GET /login?user=X&password=Y — dev-only username/password login.
   On success: 302 → / with :session {:user-id N}.
   On failure: 302 → / with :session {:auth-error ...}.
   Query-string credentials leak into server logs and browser history —
   wired ONLY in the dev entrypoint (src-dev/dev.cljc); absent from the prod
   build. Acceptable only for local Playwright-driven testing."
  [request]
  (let [params (:params request)]
    (authenticate->session-response (:session request) (get params "user") (get params "password"))))

(defn login-post-handler
  "POST /login — production username/password login. Reads the urlencoded form
   body (user, password), parsed into :params by wrap-params (no credentials in
   the URL). On success: 302 → / with :session {:user-id N}; on failure:
   302 → / with :session {:auth-error ...}."
  [request]
  (let [params (:params request)]
    (authenticate->session-response (:session request) (get params "user") (get params "password"))))

(defn save-page-text-handler [request]
  (if-let [user-id (require-auth request)]
    (try
      (let [params (:params request)
            parent-id (some-> (get params "document_id") parse-long)
            page-number (some-> (get params "page_number") parse-long)
            html (get params "html")]
        (if (and parent-id page-number html)
          (if (db/get-topic-for-user user-id parent-id)
            (let [result (page/save-page-html-impl parent-id page-number html)]
              {:status (if (:success result) 200 500)
               :headers {"Content-Type" "text/plain"}
               :body (if (:success result) "ok" (str "error: " (:error result)))})
            {:status 404
             :headers {"Content-Type" "text/plain"}
             :body "Not found"})
          {:status 400
           :headers {"Content-Type" "text/plain"}
           :body "Missing required parameters: document_id, page_number, html"}))
      (catch Exception e
        (tel/error! {:id ::save-page-text-handler} e)
        {:status 500
         :headers {"Content-Type" "text/plain"}
         :body "error: Failed to save page text. Please try again."}))
    {:status 302
     :headers {"Location" "/"}
     :body ""}))

;; ── Credits: checkout + Wayl webhook (§5.5 / §5.6) ──────────────────

(defn credits-checkout-handler
  "POST /api/credits/checkout — {amount}. Creates a Wayl top-up link.
   Pre:  authenticated; credits enabled; amount is a top-up pack for the
         client's country (`credits/top-up-packs`): IQD for Iraq, whole USD
         elsewhere. `amount_iqd` is still read when `amount` is absent.
   Post: {:success true :url u} or {:success false :error msg}. Wayl URL has
         `currency=usd` appended when the client IP resolves to a non-IQ country
         (or to unknown — fallback is USD).
   Blame: 401 unauth (caller); 400 bad amount / credits off / provider error."
  [request]
  (if-let [user-id (require-auth request)]
    (try
      (let [amount (some-> (or (get-in request [:params "amount"])
                               (get-in request [:params "amount_iqd"]))
                     parse-long)
            ip (geo/client-ip request)
            country (geo/country-of ip)]
        (tel/log! {:level :debug :id ::credits-checkout-geo
                   :data {:remote-ip ip :country country :usd? (not= "IQ" country)}}
          "Geo-resolved checkout currency")
        (let [r (credits/start-checkout! user-id amount
                  (credits/request-base-url request) country)]
          (if (:ok r)
            (json-response 200 {:success true :url (:url r)})
            (json-response 400 {:success false :error (:error r)}))))
      (catch Exception e
        (tel/error! {:id ::credits-checkout} e)
        (json-response 500 {:success false :error "Checkout failed. Please try again."})))
    (json-response 401 {:success false :error "Not authenticated"})))

(defn- request-body-bytes
  "Raw request body bytes. Wayl posts application/json, which Ring's param
   middleware does not consume, so the stream is intact here — required to
   verify the HMAC over the exact bytes received."
  ^bytes [request]
  (when-let [^java.io.InputStream b (:body request)]
    (let [baos (java.io.ByteArrayOutputStream.)]
      (io/copy b baos)
      (.toByteArray baos))))

(defn wayl-webhook-handler
  "POST /api/wayl/webhook — Wayl payment callback. Verifies HMAC over the raw
   body, then credits idempotently on a paid status.
   Post: 401 forged signature; 200 once accepted (so Wayl stops retrying);
         500 on internal error (so Wayl retries a transient failure)."
  [request]
  (let [raw (request-body-bytes request)
        sig (get-in request [:headers "x-wayl-signature-256"])]
    (if-not (wayl/verify-signature? raw sig)
      (do (tel/log! {:level :warn :id ::wayl-webhook-rejected
                     :data {:sig-present? (some? sig)
                            :remote-addr (:remote-addr request)}}
            "Wayl webhook rejected: invalid signature")
          (json-response 401 {:success false :error "Invalid signature"}))
      (try
        (let [payload (json/parse-string (String. raw "UTF-8") true)
              reference-id (:referenceId payload)
              status (or (:paymentStatus payload) (:status payload))
              r (when-not (str/blank? reference-id)
                  (credits/apply-wayl-status! reference-id status (:total payload)))]
          ;; One line per verified webhook (plans/wayl-link-lifecycle.md 5.1).
          ;; It names no `customer` field: the payload carries the buyer's
          ;; name, phone and address.
          (tel/log! {:level :info :id ::wayl-webhook-received
                     :data {:reference-id reference-id :event (:event payload)
                            :payment-status (:paymentStatus payload) :status (:status payload)
                            :outcome (:outcome r)}}
            "Wayl webhook received")
          (case (:outcome r)
            :licensed
            (tel/log! {:level :info :id ::wayl-licensed
                       :data {:reference-id reference-id :user-id (:user-id r)}}
              "Wayl payment granted a desktop license")
            :credited
            (tel/log! {:level :info :id ::wayl-credited
                       :data {:reference-id reference-id :amount (:amount r)
                              :user-id (:user-id r)}}
              "Wayl payment credited")
            nil)
          (json-response 200 {:success true}))
        (catch Exception e
          (tel/error! {:id ::wayl-webhook} e)
          (json-response 500 {:success false :error "Webhook processing failed"}))))))

(def routes
  "Single source of truth for API dispatch and HTTP body-size classification.
   `:body` ∈ {:upload, :small, nil}; `wrap-route-body-size` resolves it to a
   byte ceiling, `api-routes` resolves `:handler`. Adding an upload route here
   body-caps it automatically — the middleware carries no separate route list."
  [{:method :get :path "/availability" :handler #'availability-http/response}
   {:method :head :path "/availability" :handler #'availability-http/response}
   {:method :get :pattern #"/docs(?:/.*)?" :handler #'docs-http/response}
   {:method :head :pattern #"/docs(?:/.*)?" :handler #'docs-http/response}
   {:method :post :path "/api/comprehension/scan" :handler #'comprehension-http/upload-handler :body :upload}
   {:method :get :pattern #"/api/comprehension/original/[0-9]+" :handler #'comprehension-http/original-handler}
   {:method :get :pattern #"/api/comprehension/print/[0-9]+" :handler #'comprehension-http/print-handler}
   {:method :get :path "/api/release" :handler #'releases/release-handler}
   {:method :get :path "/api/release/drain" :handler #'releases/drain-handler}
   {:method :post :path "/api/logout"           :handler #'logout-handler           :body :small}
   {:method :post :path "/api/client-reactor-failure"
    :handler #'client-failure-http/handler :body :small}
   {:method :post :path "/api/upload-file"      :handler #'upload-file-handler      :body :upload}
   {:method :post :path "/api/import-activity"  :handler #'import-activity-handler  :body :small}
   {:method :post :path "/api/upload-paste"     :handler #'upload-paste-handler     :body :small}
   {:method :post :path "/api/upload-staged"    :handler #'upload-staged-handler    :body :small}
   {:method :post :path "/api/zotero/stage"     :handler #'zotero-stage-handler     :body :upload}
   {:method :post :path "/api/create-topic"     :handler #'create-topic-handler     :body :small}
   {:method :post :path "/api/create-live-doc"  :handler #'create-live-doc-handler  :body :small}
   {:method :post :path "/api/append-images"    :handler #'append-images-handler    :body :upload}
   {:method :post :path "/api/heic-preview"     :handler #'heic-preview-handler     :body :upload}
   {:method :post :path "/api/upload-media"     :handler #'upload-media-handler     :body :upload}
   ;; Video chunked upload (plans/incremental-video.md §4.3). `init`/`finalize`/
   ;; `abort` carry only metadata, so they are :small; `chunk` IS the payload and
   ;; is :upload — 3.1.5, the per-route cap rejects an oversized chunk before any
   ;; handler runs, which is what lets a 700 MB file through a 100 MB door.
   {:method :post :path "/api/video/init"       :handler #'video-http/init-handler       :body :small}
   {:method :post :path "/api/video/chunk"      :handler #'upload-http/chunk-handler     :body :upload}
   {:method :post :path "/api/video/finalize"   :handler #'video-http/finalize-handler   :body :small}
   {:method :post :path "/api/video/abort"      :handler #'upload-http/abort-handler     :body :small}
   {:method :post :path "/api/video/position"   :handler #'video-http/position-handler   :body :small}
   ;; Reading position (plans/reading-position-memory.md §4.1). A beacon, for
   ;; the reason the video position above is one.
   {:method :post :path "/api/reading-position" :handler #'reading-position-http/position-handler :body :small}
   ;; Archive chunked upload (plans/supermemo-import-large-archives.md §6.1).
   ;; Same three-call shape as video and the same reason for it: a 7.5 GB
   ;; SuperMemo collection cannot go through a 100 MB request cap. `chunk` IS
   ;; the payload and is :upload; init/finalize/abort carry only metadata.
   ;; Chunk and abort are the shared flow-blind handlers — the archive flow adds
   ;; no second implementation of appending a chunk.
   {:method :post :path "/api/archive/init"     :handler #'archive-http/init-handler     :body :small}
   {:method :post :path "/api/archive/chunk"    :handler #'upload-http/chunk-handler     :body :upload}
   {:method :post :path "/api/archive/finalize" :handler #'archive-http/finalize-handler :body :small}
   {:method :post :path "/api/archive/abort"    :handler #'upload-http/abort-handler     :body :small}
   {:method :post :path "/api/epub/init"        :handler #'epub-http/init-handler        :body :small}
   {:method :post :path "/api/epub/chunk"       :handler #'upload-http/chunk-handler     :body :upload}
   {:method :post :path "/api/epub/finalize"    :handler #'epub-http/finalize-handler    :body :small}
   {:method :post :path "/api/epub/abort"       :handler #'upload-http/abort-handler     :body :small}
   {:method :post :path "/api/save-page-text"   :handler #'save-page-text-handler   :body :small}
   {:method :post :path "/api/credits/checkout" :handler #'credits-checkout-handler :body :small}
   {:method :post :path "/api/wayl/webhook"     :handler #'wayl-webhook-handler     :body :small}
   {:method :post :path "/login"                :handler #'login-post-handler       :body :small}
   ;; No :body key — that cap governs REQUEST bodies, and this route's body is
   ;; the response (plans/user-data-export-import.md §5.3.4).
   {:method :get  :path    "/api/account/export" :handler #'account-export/download-handler}
   ;; Card export (plans/card-export-csv-tsv.md). GET for a topic or every
   ;; card; POST for the Library filter, whose opts are too large for a URL.
   {:method :get  :path    "/api/cards/export"  :handler #'card-export-http/export-handler}
   {:method :post :path    "/api/cards/export"  :handler #'card-export-http/export-handler :body :small}
   {:method :get  :pattern #"/api/pdf/\d+"      :handler #'get-pdf-handler}
   {:method :get  :pattern #"/api/audio/\d+"    :handler #'get-audio-handler}
   {:method :get  :path    "/api/video/status"  :handler #'upload-http/status-handler}
   {:method :get  :path    "/api/archive/status" :handler #'upload-http/status-handler}
   {:method :get  :path    "/api/epub/status"    :handler #'upload-http/status-handler}
   ;; Must follow /api/video/status — match-route takes the FIRST match, and
   ;; #"/api/video/\d+" would not match "status" anyway, but keeping the literal
   ;; path above the pattern makes the precedence explicit rather than incidental.
   {:method :get  :pattern #"/api/video/\d+"    :handler #'video-http/get-video-handler}
   {:method :get  :pattern #"/api/media/\d+"    :handler #'get-media-handler}
   {:method :get  :path "/auth/google"          :handler #'google-auth-handler}
   {:method :get  :path "/auth/google/callback" :handler #'google-callback-handler}
   ;; NeoReader sync. All carry metadata only — the export body is downloaded
   ;; server-side and never passes through a request. There is no Drive callback
   ;; route: `/auth/google/callback` above serves both flows, so Cloud Console
   ;; needs one redirect URI per deployment rather than two.
   {:method :get  :path "/auth/google/drive"          :handler #'drive-authorize-handler}
   {:method :get  :path "/api/neoreader/picker-token" :handler #'drive-picker-token-handler}
   {:method :post :path "/api/neoreader/bind"         :handler #'neoreader-bind-handler   :body :small}
   {:method :post :path "/api/neoreader/sync"         :handler #'neoreader-sync-handler   :body :small}
   ;; Google Doc import from a connected account (plans/google-docs-pull.md).
   ;; Its consent flow also returns to `/auth/google/callback`.
   {:method :get  :path "/auth/google/account"        :handler #'google-account-authorize-handler}
   {:method :get  :path "/api/gdoc/picker-token"      :handler #'gdoc-picker-token-handler}
   {:method :post :path "/api/gdoc/import"            :handler #'gdoc-import-handler      :body :small}
   ;; Desktop app (plans/electron-local-db-sync.md). Sign-in is browser-facing
   ;; and sits outside /api; everything else takes the desktop token.
   {:method :get  :path "/desktop/authorize"    :handler #'desktop-auth/authorize-handler}
   {:method :post :path "/desktop/authorize"    :handler #'desktop-auth/authorize-post-handler :body :small}
   {:method :post :path "/desktop/token"        :handler #'desktop-auth/token-handler   :body :small}
   ;; Browser Sign-in (freememo.browser-sign-in).
   {:method :get  :path "/app/sign-in"          :handler #'browser-sign-in/sign-in-page-handler}
   {:method :post :path "/api/web/token"        :handler #'browser-sign-in/token-handler :body :small}
   {:method :post :path "/api/web/sign-out"     :handler #'browser-sign-in/sign-out-handler :body :small}
   {:method :get  :path "/api/web/sign-ins"     :handler #'browser-sign-in/list-handler}
   {:method :post :path "/api/web/sign-ins/revoke" :handler #'browser-sign-in/revoke-handler :body :small}
   ;; The jobs that a browser starts with an id of its own (freememo.browser-jobs).
   {:method :get  :path "/api/web/jobs"         :handler #'browser-jobs/list-handler}
   {:method :post :path "/api/web/jobs/cancel"  :handler #'browser-jobs/cancel-handler :body :small}
   {:method :post :path "/api/web/jobs/generate-cards" :handler #'browser-generate/start-handler :body :small}
   {:method :post :path "/api/web/jobs/scan-page" :handler #'browser-scan/start-handler :body :small}
   ;; The AI grade of a card (freememo.browser-grade).
   {:method :get  :path "/api/web/card-grading" :handler #'browser-grade/funded-handler}
   {:method :post :path "/api/web/card-grading" :handler #'browser-grade/grade-handler :body :small}
   {:method :get  :path "/api/web/assistant/chat" :handler #'browser-assistant/chat-handler}
   {:method :get  :path "/api/web/assistant/runs" :handler #'browser-assistant/runs-handler}
   {:method :post :path "/api/web/assistant/ask"  :handler #'browser-assistant/ask-handler :body :small}
   {:method :post :path "/api/web/assistant/retry" :handler #'browser-assistant/retry-handler :body :small}
   {:method :get  :path "/api/web/assistant/chats" :handler #'browser-assistant/chats-handler}
   {:method :post :path "/api/web/assistant/chats" :handler #'browser-assistant/change-handler :body :small}
   {:method :post :path "/api/web/jobs/import-pdf" :handler #'browser-import/pdf-handler :body :small}
   {:method :post :path "/api/web/jobs/import-page" :handler #'browser-import/page-handler :body :small}
   ;; The Anki reconcile that a browser drives (freememo.browser-anki).
   {:method :get  :path "/api/web/anki/unsynced" :handler #'browser-anki/unsynced-handler}
   {:method :get  :path "/api/web/anki/settings" :handler #'browser-anki/settings-handler}
   {:method :post :path "/api/web/anki/settings" :handler #'browser-anki/save-settings-handler :body :small}
   {:method :post :path "/api/web/anki/claim"   :handler #'browser-anki/claim-handler   :body :small}
   {:method :post :path "/api/web/anki/renew"   :handler #'browser-anki/renew-handler   :body :small}
   {:method :post :path "/api/web/anki/release" :handler #'browser-anki/release-handler :body :small}
   {:method :post :path "/api/web/anki/targets" :handler #'browser-anki/targets-handler :body :small}
   {:method :post :path "/api/web/anki/plan"    :handler #'browser-anki/plan-handler    :body :small}
   {:method :post :path "/api/web/anki/write"   :handler #'browser-anki/write-handler   :body :small}
   {:method :post :path "/api/web/anki/record"  :handler #'browser-anki/record-handler  :body :small}
   {:method :post :path "/api/web/anki/pull"    :handler #'browser-anki/pull-handler    :body :small}
   {:method :post :path "/api/web/anki/deleted" :handler #'browser-anki/deleted-handler :body :small}
   {:method :post :path "/api/web/anki/finish"  :handler #'browser-anki/finish-handler  :body :small}
   {:method :get  :path "/api/web/anki/conflicts" :handler #'browser-anki/conflicts-handler}
   {:method :post :path "/api/web/anki/conflicts" :handler #'browser-anki/resolve-handler :body :small}
   {:method :get  :path "/api/web/anki/missing" :handler #'browser-anki/missing-handler}
   {:method :post :path "/api/web/anki/missing" :handler #'browser-anki/answer-missing-handler :body :small}
   {:method :get  :path "/api/desktop/feed"     :handler #'update-feed/feed-handler}
   {:method :post :path "/api/desktop/id-block" :handler #'desktop-auth/id-block-handler :body :small}
   {:method :post :path "/api/announcements"    :handler #'announcements/handler :body :small}
   {:method :post :path "/api/sync/meta"        :handler #'sync-server/meta-handler     :body :small}
   {:method :post :path "/api/sync/graves"      :handler #'sync-server/graves-handler   :body :small}
   {:method :post :path "/api/sync/deletes"     :handler #'sync-deletes/deletes-handler :body :small}
   {:method :post :path "/api/sync/upload"      :handler #'sync-server/upload-handler   :body :small}
   {:method :post :path "/api/sync/download"    :handler #'sync-server/download-handler :body :small}
   {:method :post :path "/api/sync/finish"      :handler #'sync-server/finish-handler   :body :small}
   {:method :post :path "/api/sync/conflicts"   :handler #'sync-server/conflicts-handler :body :small}
   {:method :post :path "/api/sync/counts"      :handler #'sync-server/counts-handler   :body :small}
   {:method :post :path "/api/sync/full/upload" :handler #'sync-server/full-upload-handler :body :small}
   {:method :post :path "/api/sync/full/download" :handler #'sync-server/full-download-handler :body :small}
   ;; A blob PUT is not a POST, so `wrap-route-body-size` does not cap it; the
   ;; handler refuses one larger than the account's free storage instead.
   {:method :put  :pattern #"/api/sync/blob/[0-9a-f]{64}" :handler #'sync-server/blob-put-handler}
   {:method :get  :path "/api/sync/blob"        :handler #'sync-server/blob-get-handler}
   {:method :post :pattern #"/api/desktop/ai/(chat/completions|audio/transcriptions)"
    :handler #'ai-proxy/post-handler :body :small}
   {:method :get  :pattern #"/api/desktop/ai/(models|generation)" :handler #'ai-proxy/get-handler}])

(defn- match-route
  "First route whose method and path/pattern match, else nil.
   Pre: uri is a string, method a keyword. Post: a route map or nil."
  [uri method]
  (some (fn [r]
          (when (= method (:method r))
            (if-let [p (:path r)]
              (when (= uri p) r)
              (when (re-matches (:pattern r) uri) r))))
    routes))

(defn api-routes
  "Dispatch to the matching route handler; nil when no route matches (→ 404)."
  [request]
  (when-let [r (match-route (:uri request) (:request-method request))]
    ((:handler r) request)))

(defn body-class
  "HTTP body-size class for (uri, method): :upload, :small, or nil.
   Consulted by `wrap-route-body-size`; the sole source of the upload set."
  [uri method]
  (:body (match-route uri method)))
