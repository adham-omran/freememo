(ns freememo.import-modal
  "Unified Import modal. Replaces URLImportModal, UploadModal, PasteModal,
   NewTopicModal. Bytes and content flow through HTTP endpoints; Electric
   drives the reactive state machine only.

   Entry points: each card in ImportPage opens this modal with a
   `:source-preset` of :url | :file | :paste | :new-topic. The modal walks
   through stages :collecting → :fetching → :confirming → :importing → :done
   (or → :error)."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [hyperfiddle.electric-forms5 :as forms]
   [clojure.string :as str]
   [freememo.activity-client :as ac]
   [freememo.loading :as loading]
   [freememo.modal-shell :as modal]
   [freememo.navigation :as nav]
   [freememo.client-errors :as ce]
   [freememo.import-batch-dialog :as batch-dialog]
   [freememo.import-types :as itypes]
   [freememo.util :as util]
   [freememo.youtube-url :as yt]
   #?(:cljs [freememo.archive-upload :as archive-upload])
   #?(:cljs [freememo.chunked-upload :as cu])
   #?(:clj [freememo.web-import :as web-import])
   #?(:clj [freememo.poem-import :as poem-import])))

;; ── Server helpers ─────────────────────────────────────────────────
;; The four upload ceilings come from `import-types/ceilings*`, which reads all
;; of them in one round trip. This modal used to read the document cap alone
;; (`quota/get-user-upload-max`), which is why a 40 MB mp3 uploaded in full
;; before the server refused it at Whisper's 25 MB — see `handle-file`.

;; ── CLJS helpers ───────────────────────────────────────────────────

#?(:cljs
   (defn- format-mb [bytes]
     (let [mb (/ (double (or bytes 0)) 1048576.0)]
       (if (< mb 10)
         (str (.toFixed mb 1) " MB")
         (str (Math/round mb) " MB")))))

#?(:cljs
   (defn- format-bytes [n]
     (cond
       (nil? n) ""
       (< n 1024) (str n " B")
       (< n 1048576) (str (.toFixed (/ n 1024.0) 1) " KB")
       :else (format-mb n))))

#?(:cljs
   (defn- file-ext [^js file]
     (when file
       (let [n (.-name file)
             dot (.lastIndexOf n ".")]
         (when (pos? dot)
           (.toLowerCase (subs n (inc dot))))))))

#?(:cljs
   (defn- html-file? [^js file]
     (let [group (itypes/group-for (.-name file))
           mime (some-> (.-type file) (str/split #";") first str/trim str/lower-case)]
       (or (= "HTML" (:label group))
           (and (nil? group)
                (#{"text/html" "application/xhtml+xml"} mime))))))

#?(:cljs
   (defn- flow-label [flow]
     (case flow
       "pdf" "PDF"
       "epub" "EPUB"
       "html" "HTML"
       "markdown" "Markdown"
       "web" "Web Article"
       "audio" "Audio"
       "score" "Score"
       "repo" "Code Repository"
       "supermemo" "SuperMemo Collection"
       "account" "FreeMemo Account Export"
       "sphinx" "Documentation Site"
       "poem" "Poem"
       "Item")))

;; ── Paste-source detection ─────────────────────────────────────────
;;
;; The HTML pane accepts two kinds of paste:
;;   rendered copy — the text/html flavor carries real markup; the browser's
;;     default insertion renders it.
;;   raw source — the HTML is literal text (copied from an editor or a code
;;     block); without parsing it lands as escaped text and imports literally.
;; Source is detected when the plain-text flavor reads as markup AND the
;; text/html flavor is absent or is only code-block chrome around it.

(defn- html-source?
  "True iff `s` reads as raw HTML source: after leading whitespace it opens
   with a tag (`<` + letter or `!`) and a closing tag appears later.
   Mid-text fragments without a leading tag intentionally fail."
  [s]
  (boolean
    (and s
         (re-find #"^\s*<[a-zA-Z!]" s)
         (str/includes? s "</"))))

#?(:cljs
   (defn- parse-inert
     "Parse `html` into an inert Document — DOMParser documents have no
      browsing context, so nothing executes and no resources load."
     [html]
     (.parseFromString (js/DOMParser.) html "text/html")))

#?(:cljs
   (defn- code-block-wrapper?
     "True iff the text/html clipboard flavor contains no content elements —
      only pre/code/span/div/br (code-block chrome wrapping escaped source).
      A flavor with any real element (p, h1, ul, …) is a rendered copy."
     [html]
     (every? #(contains? #{"PRE" "CODE" "SPAN" "DIV" "BR"} (.-tagName ^js %))
             (array-seq (.querySelectorAll (.-body (parse-inert html)) "*")))))

#?(:cljs
   (defn- strip-active-content
     "Preview-grade sanitization of raw HTML source before it is assigned to
      the pane's innerHTML: drops script/iframe/style elements, on* attributes,
      and javascript: href/src values. Persistence-grade sanitization stays
      server-side (freememo.html-cleaner/clean-html).
      Post: the returned HTML assigns to innerHTML without executing anything."
     [source]
     (let [body (.-body (parse-inert source))]
       (doseq [^js el (array-seq (.querySelectorAll body "script, iframe, style"))]
         (.remove el))
       (doseq [^js el (array-seq (.querySelectorAll body "*"))
               ;; snapshot names first — removing while iterating the live
               ;; NamedNodeMap skips entries
               attr-name (mapv #(.-name ^js %) (array-seq (.-attributes el)))]
         (when (or (str/starts-with? attr-name "on")
                   (and (contains? #{"href" "src"} attr-name)
                        (some-> (.getAttribute el attr-name)
                          str/trim str/lower-case
                          (str/starts-with? "javascript:"))))
           (.removeAttribute el attr-name)))
       (.-innerHTML body))))

#?(:cljs
   (defn- first-heading-text
     "Text of the first h1 in `html`, else first h2, else first h3 — or nil."
     [html]
     (let [body (.-body (parse-inert html))]
       (some #(some-> (.querySelector body %) .-textContent) ["h1" "h2" "h3"]))))

;; ── HTTP helpers ───────────────────────────────────────────────────

#?(:cljs
   (defn- form-data
     "Build a FormData from a Clojure map of string keys → values."
     [m]
     (let [fd (js/FormData.)]
       (doseq [[k v] m]
         (when (some? v)
           (.append fd (name k) (str v))))
       fd)))

#?(:cljs
   (defn- post-form! [url params on-success on-error]
     (-> (js/fetch url (clj->js {:method "POST" :body (form-data params)}))
         (.then (fn [resp] (.json resp)))
         (.then (fn [^js data] (on-success data)))
         (.catch (fn [err]
                   (js/console.error "POST failed:" err)
                   (ce/report! :import/post-form err)
                   (on-error "Request failed — please try again."))))))

#?(:cljs
   (defn- post-multipart! [url file extra-params on-success on-error]
     (let [fd (js/FormData.)]
       (.append fd "file" file)
       (doseq [[k v] extra-params]
         (when (some? v) (.append fd (name k) (str v))))
       (-> (js/fetch url (clj->js {:method "POST" :body fd}))
           (.then (fn [resp] (.json resp)))
           (.then (fn [^js data] (on-success data)))
           (.catch (fn [err]
                     (js/console.error "Upload failed:" err)
                     (ce/report! :import/upload err)
                     (on-error "Upload failed — please try again.")))))))

#?(:cljs
   (defn- report-html-import! [run-id action error]
     (post-form! "/api/import-activity"
       {"run-id" run-id "action" action "error" error}
       (fn [_] nil)
       (fn [message]
         (js/console.error "HTML import activity update failed:" message)))))

#?(:cljs
   (defn- start-html-import!
     "Pre: run-id identifies this submission.
      Post: send-content! runs after tracking starts, while the run remains current.
      Invariant: a closed modal cannot send content."
     [run-id run-current? send-content! on-error]
     (post-form! "/api/import-activity"
       {"run-id" run-id "action" "start"}
       (fn [^js response]
         (if (run-current? run-id)
           (if (.-success response)
             (send-content!)
             (on-error (or (.-error response) "Import could not start.")))
           ;; Closing can reach the server before start does.
           (report-html-import! run-id "cancel" nil)))
       (fn [message]
         (if (run-current? run-id)
           (on-error message)
           (report-html-import! run-id "cancel" nil))))))

;; ── Chunked archive upload ─────────────────────────────────────────
;; A `.zip` / `.7z` cannot go through /api/upload-file, which reads its whole
;; body into a byte[] — see plans/supermemo-import-large-archives.md §2. These
;; three fns are the client half of the chunked route that replaces it.

#?(:cljs
   (defn- archive-file?
     "Whether `f` takes the chunked route. Extension only; the server derives
      the real flow from the archive's entry names at finalize."
     [^js f]
     (archive-upload/archive-file? f)))

#?(:cljs
   (defn- upload-percent
     "Progress as a whole-number percentage string, or \"0%\" when total is 0."
     [sent total]
     (str (if (pos? total) (js/Math.floor (* 100 (/ sent total))) 0) "%")))

#?(:cljs
   (defn- upload-archive!
     "Chunk-upload `f`, then hand the resolved flow to `:on-staged`.

      Pre : `f` is a `.zip` or `.7z` File.
      Post: `:on-staged` receives {:session-id :flow :filename :size} — the same
            shape `!staged` already holds for a staged multipart upload, minus
            `:upload-id` and plus `:session-id`, which is what tells
            `ConfirmingStage` to confirm against a session rather than the heap
            staging area. `:on-error` receives a message; the session is already
            released by then, so there is nothing for the caller to clean up."
     [^js f {:keys [on-progress on-staged on-error]}]
     (-> (archive-upload/upload-archive! {:file f :on-progress on-progress})
       (.then (fn [{:keys [session-id flow filename]}]
                (on-staged {:session-id session-id
                            :filename filename
                            :size (.-size f)
                            :flow flow})))
       (.catch (fn [e]
                 (on-error (or (some-> e .-message) "Upload failed — please try again.")))))))

;; ---------------------------------------------------------------------------
;; Staging-upload visibility (plans/activity-monitor.md).
;;
;; Module level, so the state outlives this modal's frame — the transfer is a
;; plain promise chain and would otherwise keep writing where nobody watches.
;; One atom because only one staging upload runs at a time: the modal is in its
;; `:fetching` stage for the whole transfer and offers no way to start a second.
;;
;; This gives the monitor VISIBILITY only. The modal's close semantics are
;; deliberately unchanged: the transfer is one step of a wizard, and the confirm
;; step that follows needs the staging context the modal holds, so closing
;; mid-upload still abandons the import.
;; ---------------------------------------------------------------------------

(defonce !staging-upload
  (atom nil)) ; {:run-id :type :filename :sent :total :error :running?}

#?(:cljs
   (defn- with-upload-activity
     "Decorate an upload's callbacks so the Activity monitor sees the transfer.

      Wrapping the callbacks rather than editing the two call sites keeps the
      reporting in one place — and both wrappers already take exactly these
      three, so there is nothing else to thread through.

      Pre : `type` is a `:pushed`-tier registry type; `opts` carries
            :on-progress/:on-staged/:on-error.
      Post: the returned opts behave identically, and additionally publish the
            transfer's progress and terminal state."
     [type ^js f {:keys [on-progress on-staged on-error] :as opts}]
     (let [run-id (str (random-uuid))]
       (reset! !staging-upload {:run-id run-id :type type :filename (.-name f)
                                :sent 0 :total (.-size f) :running? true})
       (assoc opts
         :on-progress (fn [sent total]
                        (swap! !staging-upload merge {:sent sent :total total})
                        (when on-progress (on-progress sent total)))
         :on-staged (fn [staged]
                      (swap! !staging-upload merge {:running? false :error nil})
                      (when on-staged (on-staged staged)))
         :on-error (fn [msg]
                     (swap! !staging-upload merge {:running? false :error msg})
                     (when on-error (on-error msg)))))))

#?(:cljs
   (defn- upload-epub!
     "Chunk-upload `f` against /api/epub, then hand the session to `:on-staged`.

      Pre : `f` is an `.epub` File.
      Post: `:on-staged` receives {:session-id :flow \"epub\" :filename :size} —
            the same shape `upload-archive!` produces, so `ConfirmingStage`
            needs no new branch to recognise a session.
      Post: `:on-error` receives a message; `cu/upload!` has already POSTed
            `abort`, so no reservation and no large object survive a failure.

      The flow is known before the upload starts, unlike an archive's, whose
      finalize resolves it from the entry names. Finalize still runs: it is what
      validates the EPUB magic against the landed bytes."
     [^js f {:keys [on-progress on-staged on-error]}]
     (-> (cu/upload! {:file f
                      :base "/api/epub"
                      :error-id :epub/upload
                      :init-params {:filename (.-name f)}
                      :finalize-params {}
                      :on-progress on-progress})
       (.then (fn [^js d]
                (on-staged {:session-id (.-session_id d)
                            :filename (.-filename d)
                            :size (.-size f)
                            :flow "epub"})))
       (.catch (fn [e]
                 (on-error (or (some-> e .-message) "Upload failed — please try again.")))))))

;; ── Atoms reset ────────────────────────────────────────────────────

#?(:cljs
   (defn- reset-error! [!error !quota-error?]
     (reset! !error nil)
     (reset! !quota-error? false)))

;; ── State-update helpers for the URL/Confirm Forms5 services ───────
;; Bundle synchronous atom mutations into single fns so the calling
;; Electric `case` chains stay one-line per phase. Returning nil is fine —
;; `case` only needs the test to resolve before the default-branch fires.

#?(:cljs
   (defn- url-set-staged!
     "Transition to the :confirming stage with staged binary data."
     [!staged !flow !stage staged-result]
     (reset! !staged {:upload-id (:upload-id staged-result)
                      :filename (:filename staged-result)
                      :size (or (:size staged-result) 0)
                      :flow (name (:dispatch staged-result))})
     (reset! !flow (name (:dispatch staged-result)))
     (reset! !stage :confirming))
   ;; Named in the ImportModal body, which the CLJ compiler reads too.
   :clj
   (defn- url-set-staged! [_!staged _!flow _!stage _staged-result] nil))

#?(:cljs
   (defn- url-set-error!
     "Transition to the :error stage with a message."
     [!error !quota-error? !stage msg]
     (reset! !error (or msg "Import failed."))
     (reset! !quota-error? false)
     (reset! !stage :error)))

(defn refused-url-result
  "The `import-url!*` result for an address this client can refuse without the
   server, or nil. The server refuses the same addresses (`wikipedia/fetch-url`);
   answering here skips the round trip and the url-import Activity row. A link
   to one video is not refused: the server imports it as a `youtube` topic."
  [url]
  (when (yt/non-video-youtube-url? url)
    {:ok false :error yt/rejection-message}))

#?(:cljs
   (defn- apply-url-result!
     "Apply one `web-import/import-url!*` result: navigate, stage, or fail.

      Two callers reach the same server fn and owe the user the same four
      outcomes — the URL form, and a web address the intake area pasted. The
      branching lives here so neither caller carries a copy of it.

      Pre : `r` is an `import-url!*` result. `navigate!` takes a topic id.
      Post: exactly one transition ran, and the return value is the branch taken.
            Synchronous throughout, so an Electric `case` on this call sequences a
            token spend after it.
      Invariant: an unknown `:flow` fails loudly rather than silently doing
            nothing — a new flow in `web-import` must be handled here."
     [r {:keys [!stage !staged !flow !error !quota-error?]} navigate!]
     (if (:ok r)
       (case (:flow r)
         (:imported :already-exists) (do (navigate! (:topic-id r)) :navigated)
         :staged (do (url-set-staged! !staged !flow !stage r) :staged)
         (do (url-set-error! !error !quota-error? !stage
               (str "Unexpected flow: " (:flow r)))
             :error))
       (do (url-set-error! !error !quota-error? !stage (:error r)) :error))))

;; ── Result handlers ────────────────────────────────────────────────
;; A response from any upload-* endpoint has one of three shapes:
;;   {:success true :doc_id N :flow "web|html|markdown"}     — committed
;;   {:success true :upload_id "..." :flow "pdf|epub" ...}    — staged
;;   {:success true :flow "html|markdown" :content :default_title}  — inline file
;;   {:success false :error <msg> :code <...>}                — error

#?(:cljs
   (defn- handle-upload-response
     [^js data
      {:keys [!stage !flow !staged !filename !error !quota-error?
              !title !html-text !md-text
              navigate-to-viewer!]}]
     (cond
       (.-success data)
       (cond
         ;; Inline text content (HTML/MD file upload) — go to text-confirming
         (and (.-content data) (.-flow data))
         (let [flow-str (.-flow data)
               content (.-content data)
               default-title (.-default_title data)]
           (reset! !flow flow-str)
           (reset! !filename (.-filename data))
           (reset! !title default-title)
           (if (= flow-str "html")
             (reset! !html-text content)
             (reset! !md-text content))
           (reset! !stage :text-confirming))

         ;; Staged binary — go to confirming
         (.-upload_id data)
         ;; `:poem` is the staged SUMMARY the poem branch of /api/upload-file
         ;; returns — title, poet, counts and source chips, built from a package
         ;; whose rules already hold. Absent for every other flow, and nil then.
         (do (reset! !staged {:upload-id (.-upload_id data)
                              :filename (.-filename data)
                              :size (.-size data)
                              :flow (.-flow data)
                              :poem (some-> (.-poem data)
                                      (js->clj :keywordize-keys true))})
             (reset! !flow (.-flow data))
             (reset! !stage :confirming))

         ;; Committed topic — navigate
         (.-doc_id data)
         (do (navigate-to-viewer! (.-doc_id data))
             (reset! !stage :done))

         :else
         (do (reset! !error "Unexpected response from server.")
             (reset! !stage :error)))

       :else
       (do (reset! !error (or (.-error data) "Import failed."))
           (reset! !quota-error? (or (= (.-code data) "over-quota")
                                     (= (.-code data) "file-too-large")))
           (reset! !stage :error)))))

;; ── Sub-components ─────────────────────────────────────────────────

;; Pre:  user-id is a logged-in user; navigate-to-viewer! is a 1-arg fn.
;; Post: on submit, dispatches `[Import-wiki-url url]` to web-import/import-url!*
;;       via e/server, then either navigates (HTML topic) or transitions to
;;       :confirming (binary). Token spends after server returns.
;; Invariant: :required blocks submit on empty.
(e/defn UrlInput [user-id navigate-to-viewer! !stage !staged !flow !error !quota-error? !busy-msg]
  (e/client
    (let [commits (forms/Form! {:url ""}
                    (e/fn Fields [{:keys [url]}]
                      (e/amb
                        (dom/p
                          (dom/props {:style {:margin "0 0 12px 0" :font-size "13px"
                                              :color "var(--color-text-secondary)"}})
                          (dom/text "Paste a Wikipedia or any web page URL. PDFs and EPUBs are recognized and offered for import."))
                        (forms/Input! :url (or url "")
                          :type "text"
                          :placeholder "https://en.wikipedia.org/wiki/..."
                          :required true
                          :class "input input-full"
                          :style {:padding "10px 12px" :margin-bottom "var(--sp-3)"})
                        (dom/div
                          (dom/props {:style {:display "flex" :gap "var(--sp-2)"
                                              :justify-content "flex-end"}})
                          (forms/SubmitButton! :label "Fetch"
                            :class "btn btn-primary"
                            :style {:font-weight "600" :order "1"}))))
                    :type :command
                    :show-buttons false
                    :Parse (e/fn [{:keys [url]} _tempid]
                             [`Import-wiki-url (str/trim (or url ""))]))]
      (e/for [[token [_head url]] (e/diff-by first (e/as-vec commits))]
        (when token
          ;; Busy overlay: set while this commit processes, clear when (token)
          ;; spends. `case` forces the reset! to evaluate; e/on-unmount fires on
          ;; spend. Both are siblings of the offload — never wrap it (that would
          ;; unmount the in-flight e/Offload).
          (e/on-unmount #(reset! !busy-msg nil))
          (case (reset! !busy-msg "Fetching…")
            (case (reset-error! !error !quota-error?)
              (let [r (if-some [refused (refused-url-result url)]
                        refused
                        (e/server (e/Offload #(web-import/import-url!* user-id url))))]
                (case r
                  ;; `case` on the shared handler: it resolves before the branch
                  ;; picks, so the token spends after the transition ran.
                  (case (apply-url-result! r
                          {:!stage !stage :!staged !staged :!flow !flow
                           :!error !error :!quota-error? !quota-error?}
                          navigate-to-viewer!)
                    (token)))))))))))

;; Pre:  `url` is a non-blank web address the intake area pasted (spec §6.10.1).
;; Post: the import ran once and its outcome was applied through the same handler
;;       the URL form uses. No token: nothing here is user-triggered inside this
;;       frame — the paste already happened, and there is no form to re-enable.
;; Invariant: `e/snapshot` freezes the url at mount, so a re-evaluation cannot
;;       start a second import of the same address.
(e/defn AutoUrlImport [user-id url navigate-to-viewer!
                       !stage !staged !flow !error !quota-error?]
  (e/client
    (let [frozen (e/snapshot url)
          r (if-some [refused (refused-url-result frozen)]
              refused
              (e/server (e/Offload #(web-import/import-url!* user-id frozen))))]
      (case r
        (case (apply-url-result! r
                {:!stage !stage :!staged !staged :!flow !flow
                 :!error !error :!quota-error? !quota-error?}
                navigate-to-viewer!)
          nil)))))

;; `on-files` is nil for a picker that takes one file (Audio, Code, Poem, the
;; two Score slots), which reads only the first file as before. A fn makes the
;; OS dialog take several files and hands it the whole FileList of a pick or a
;; drop; it owns the one-file case too (the Import dialog's file picker, D12).
(e/defn FilePicker [!file !file-input on-file on-files accept blurb]
  (e/client
    (let [file (e/watch !file)]
      (dom/p
        (dom/props {:style {:margin "0 0 12px 0" :font-size "13px" :color "var(--color-text-secondary)"}})
        (dom/text blurb))
      (dom/div
        (dom/props {:style {:border "2px dashed var(--color-border)" :border-radius "var(--radius-md)"
                            :padding "32px" :text-align "center" :cursor "pointer"
                            :margin-bottom "var(--sp-3)" :transition "border-color 0.15s, background 0.15s"}})
        (dom/On "click" (fn [_] (when-some [inp @!file-input] (.click inp))) nil)
        (dom/On "dragover" (fn [e] (.preventDefault e)
                             (set! (.-borderColor (.-style (.-currentTarget e))) "var(--color-primary)")
                             (set! (.-background (.-style (.-currentTarget e))) "var(--color-bg-subtle)")) nil)
        (dom/On "dragleave" (fn [e] (set! (.-borderColor (.-style (.-currentTarget e))) "var(--color-border)")
                              (set! (.-background (.-style (.-currentTarget e))) "")) nil)
        (dom/On "drop" (fn [e] (.preventDefault e)
                         (set! (.-borderColor (.-style (.-currentTarget e))) "var(--color-border)")
                         (set! (.-background (.-style (.-currentTarget e))) "")
                         (if on-files
                           (on-files (-> e .-dataTransfer .-files))
                           (when-some [f (-> e .-dataTransfer .-files (aget 0))]
                             (on-file f)))) nil)
        (dom/div
          (dom/props {:style {:font-size "13px" :color "var(--color-text-secondary)"}})
          (if file
            (dom/text (str "Selected: " (.-name file)))
            (dom/text "Drop a file here or click to browse"))))
      (dom/input
        (dom/props {:type "file"
                    :accept accept
                    :multiple (some? on-files)
                    :style {:display "none"}})
        (reset! !file-input dom/node)
        (dom/On "change" (fn [e] (if on-files
                                   (on-files (-> e .-target .-files))
                                   (when-some [f (-> e .-target .-files (aget 0))]
                                     (on-file f)))) nil)))))

(e/defn PasteEditor [!format !title !paste-url !html-text !md-text on-import]
  (e/client
    (let [format (e/watch !format)
          title (e/watch !title)]
      (dom/label
        (dom/props {:class "label" :style {:color "var(--color-text-secondary)"}})
        (dom/text "Format"))
      (dom/select
        (dom/props {:value format
                    :class "input" :style {:margin-bottom "var(--sp-3)" :width "200px"}})
        (dom/On "change" (fn [e] (reset! !format (-> e .-target .-value))) nil)
        (dom/option (dom/props {:value "markdown"}) (dom/text "Markdown"))
        (dom/option (dom/props {:value "html"}) (dom/text "HTML")))

      (dom/label
        (dom/props {:class "label" :style {:color "var(--color-text-secondary)"}})
        (dom/text "Title"))
      (dom/input
        (dom/props {:type "text" :placeholder "Document title"
                    :value title
                    :class "input input-full" :style {:margin-bottom "var(--sp-3)"}})
        (dom/On "input" (fn [e] (reset! !title (-> e .-target .-value))) nil))

      (when (= format "html")
        (dom/label
          (dom/props {:class "label" :style {:color "var(--color-text-secondary)"}})
          (dom/text "Source URL (optional)"))
        (dom/input
          (dom/props {:type "text" :placeholder "https://..."
                      :value (e/watch !paste-url)
                      :class "input input-full" :style {:margin-bottom "var(--sp-3)"}})
          (dom/On "input" (fn [e] (reset! !paste-url (-> e .-target .-value))) nil)))

      (dom/label
        (dom/props {:class "label" :style {:color "var(--color-text-secondary)"}})
        (case format
          "html" (dom/text "Content — paste a rendered page or raw HTML source")
          "markdown" (dom/text "Markdown content")))
      (case format
        "html"
        (dom/div
          (dom/props {:contenteditable "true"
                      :style {:flex "1" :min-height "200px" :max-height "400px" :overflow-y "auto"
                              :padding "var(--sp-3)" :border "1px solid var(--color-border)" :border-radius "var(--radius-sm)"
                              :font-size "14px" :line-height "1.6" :margin-bottom "var(--sp-4)"
                              :background "var(--color-bg-subtle)"}})
          ;; Invariant: once a paste settles, !html-text equals the pane's
          ;; innerHTML. Rich/prose pastes keep the browser default insertion
          ;; and the input listener captures it; raw-source pastes suppress
          ;; the default (it would insert the tags as literal text), render
          ;; the parsed source, and set !html-text by hand — programmatic
          ;; innerHTML assignment fires no input event.
          (dom/On "paste"
            (fn [e]
              (let [cd (.-clipboardData e)
                    html-data (.getData cd "text/html")
                    text-data (.getData cd "text/plain")
                    ;; raw source travels in text/plain; with only a
                    ;; text/html flavor, its text content is the source
                    source-text (if (seq text-data)
                                  text-data
                                  (when (seq html-data)
                                    (.-textContent (.-body (parse-inert html-data)))))
                    source-paste? (and (html-source? source-text)
                                       (or (empty? html-data)
                                           (code-block-wrapper? html-data)))
                    ;; effective markup of this paste on either path
                    markup (cond
                             source-paste? (strip-active-content source-text)
                             (seq html-data) html-data
                             :else nil)]
                (when source-paste?
                  ;; replaces any prior pane content
                  (.preventDefault e)
                  (set! (.-innerHTML (.-currentTarget e)) markup)
                  (reset! !html-text (.-innerHTML (.-currentTarget e))))
                (when (and (seq markup) (empty? @!title))
                  (when-some [t (first-heading-text markup)]
                    (reset! !title t)))))
            nil)
          (dom/On "input"
            (fn [e] (reset! !html-text (.-innerHTML (.-currentTarget e))))
            nil))

        "markdown"
        (dom/textarea
          (dom/props {:placeholder "Paste your Markdown here..."
                      :value (or (e/watch !md-text) "")
                      :class "input"
                      :style {:flex "1" :min-height "200px" :max-height "400px" :overflow-y "auto"
                              :padding "var(--sp-3)" :border-radius "var(--radius-sm)"
                              :font-size "13px" :font-family "monospace" :line-height "1.5" :margin-bottom "var(--sp-4)"
                              :background "var(--color-bg-subtle)" :resize "vertical"}})
          (dom/On "input" (fn [e] (reset! !md-text (-> e .-target .-value))) nil)))

      (dom/div
        (dom/props {:style {:display "flex" :gap "var(--sp-2)" :justify-content "flex-end"}})
        (dom/button
          (dom/props {:class "btn btn-primary" :style {:font-weight "600" :order "1"}
                      :disabled (empty? title)})
          (dom/text "Import")
          (dom/On "click" (fn [_] (on-import)) nil))))))

;; Pre:  `!flow`, `!filename`, `!title` are atoms; !title may carry a
;;       file-extracted seed value. `on-confirm` is a 1-arg fn taking the
;;       edited title (non-blank by :required). `on-cancel` is a 0-arg fn.
;; Post: on submit → `(on-confirm title)`; on cancel → `(on-cancel)`. Token spent.
;; Invariant: :required blocks submit on empty title. The Form! owns the title
;;            field after mount; !title atom is no longer mutated by edits here.
(e/defn TextFileReviewCancelButton [on-cancel]
  (dom/button
    (dom/props {:class "btn btn-secondary" :type "button"})
    (dom/text "Cancel")
    (dom/On "click" (fn [_] (on-cancel)) nil))
  (e/amb))

(e/defn TextFileReviewStage [!flow !filename !title on-confirm on-cancel]
  (e/client
    (let [flow (e/watch !flow)
          filename (e/watch !filename)
          title (e/watch !title)
          label (flow-label flow)
          commits (forms/Form! {:title (or title "")}
                    (e/fn Fields [{:keys [title]}]
                      (e/amb
                        (dom/p
                          (dom/props {:style {:margin "0 0 12px 0" :font-size "13px"}})
                          (dom/text (str "This is an " label " file.")))
                        (dom/div
                          (dom/props {:style {:padding "12px" :margin-bottom "var(--sp-3)"
                                              :background "var(--color-bg-subtle)"
                                              :border-radius "var(--radius-sm)"
                                              :font-size "13px" :font-weight "500"}})
                          (dom/text (or filename "")))
                        (dom/label
                          (dom/props {:class "label" :style {:color "var(--color-text-secondary)"}})
                          (dom/text "Title"))
                        (forms/Input! :title (or title "")
                          :type "text"
                          :placeholder "Document title"
                          :required true
                          :class "input input-full"
                          :style {:margin-bottom "var(--sp-3)"})
                        (dom/div
                          (dom/props {:style {:display "flex" :gap "var(--sp-2)"
                                              :justify-content "flex-end"}})
                          (e/amb
                            (forms/SubmitButton! :label "Import"
                              :class "btn btn-primary"
                              :style {:font-weight "600" :order "1"})
                            (TextFileReviewCancelButton on-cancel)))))
                    :type :command
                    :show-buttons false
                    :Parse (e/fn [{:keys [title]} _tempid]
                             [`Text-confirm title]))]
      (e/for [[token cmd] (e/diff-by first (e/as-vec commits))]
        (do (on-confirm (nth cmd 1)) (token))))))

;; Pre:  `on-create` is a 1-arg fn taking a title string (possibly empty).
;; Post: on submit, `(on-create title)` fires once and the form's token is spent.
;; An empty title uses the current date and time when the user submits.
(e/defn NewTopicInput [on-create]
  (e/client
    (let [initial-title (e/snapshot (util/default-topic-title))
          commits (forms/Form! {:title initial-title}
                    (e/fn Fields [{:keys [title]}]
                      (e/amb
                        (dom/p
                          (dom/props {:style {:margin "0 0 12px 0" :font-size "13px"
                                              :color "var(--color-text-secondary)"}})
                          (dom/text "Create a blank topic. You can add content later."))
                        (forms/Input! :title (or title "")
                          :type "text"
                          :placeholder "Topic title..."
                          :class "input input-full"
                          :style {:padding "10px 12px" :margin-bottom "var(--sp-3)"})
                        (dom/div
                          (dom/props {:style {:display "flex" :gap "var(--sp-2)"
                                              :justify-content "flex-end"}})
                          (forms/SubmitButton! :label "Create"
                            :class "btn btn-primary"
                            :style {:font-weight "600" :order "1"}))))
                    :type :command
                    :show-buttons false
                    :Parse (e/fn [{:keys [title]} _tempid]
                             [`Create-topic title]))]
      (e/for [[token cmd] (e/diff-by first (e/as-vec commits))]
        (do (on-create (nth cmd 1)) (token))))))

;; Pre:  !staged holds {:upload-id :filename :flow}; user-id owns the upload.
;; Post: on submit, a repo flow dispatches `[Confirm-repo-upload upload-id
;;       extract-facts?] to web-import/confirm-repo-upload!*; every other flow
;;       dispatches `[Confirm-staged-upload upload-id image-mode] to
;;       web-import/confirm-staged-upload!*. Both via e/server, navigate on ok.
;; Cancel button: locally resets staged state without claiming the upload.
(e/defn ConfirmingStage [user-id navigate-to-viewer! navigate-to-library! !stage !staged !flow
                         !image-mode !advanced-open !extract-facts? !error !quota-error? !busy-msg]
  (e/client
    (let [staged (e/watch !staged)
          flow (e/watch !flow)
          filename (:filename staged)
          size (:size staged)
          ;; The staged summary of a poem package, or nil. Built server-side at
          ;; upload (api/upload-file-handler), because only a package that has
          ;; already passed V1 to V8 can be summarized.
          poem (:poem staged)
          label (flow-label flow)
          advanced-open (e/watch !advanced-open)
          image-mode (e/watch !image-mode)
          extract-facts? (e/watch !extract-facts?)
          upload-id (:upload-id staged)
          ;; An archive arrived through the chunked route, so its bytes live in
          ;; an upload session's large object rather than the heap staging area.
          ;; Exactly one of the two is present.
          session-id (:session-id staged)
          commits (forms/Form! {}
                    (e/fn Fields [_]
                      (e/amb
                        (dom/p
                          (dom/props {:style {:margin "0 0 12px 0" :font-size "13px"}})
                          (dom/text (str "This is a " label ". Import as " label "?")))
                        (dom/div
                          (dom/props {:style {:padding "12px" :margin-bottom "var(--sp-3)"
                                              :background "var(--color-bg-subtle)"
                                              :border-radius "var(--radius-sm)"
                                              :font-size "13px"}})
                          (dom/div (dom/props {:style {:font-weight "500"}}) (dom/text (or filename "")))
                          (dom/div (dom/props {:style {:color "var(--color-text-secondary)" :margin-top "4px"}})
                            (dom/text (format-bytes size))))
                        ;; What was actually read out of the package, so the
                        ;; user confirms the poem rather than the filename. Every
                        ;; line comes from the manifest and the four documents;
                        ;; nothing here is derived on the client.
                        (when (and (= flow "poem") (some? poem))
                          (dom/div
                            (dom/props {:style {:padding "12px" :margin-bottom "var(--sp-3)"
                                                :border "1px solid var(--color-border)"
                                                :border-radius "var(--radius-sm)"
                                                :font-size "13px" :display "flex"
                                                :flex-direction "column" :gap "4px"}})
                            (dom/div
                              (dom/props {:style {:font-weight "600" :font-size "15px"}
                                          :dir "rtl"})
                              (dom/text (str (:title poem))))
                            (when (seq (str (:poet poem)))
                              (dom/div (dom/props {:dir "rtl"}) (dom/text (str (:poet poem)))))
                            (when (seq (str (:meter poem)))
                              (dom/div
                                (dom/props {:style {:color "var(--color-text-secondary)"}
                                            :dir "rtl"})
                                (dom/text (str (:meter poem)))))
                            (dom/div
                              (dom/props {:style {:color "var(--color-text-secondary)"}})
                              (dom/text (str (:verse-count poem) " verses, "
                                          (:note-count poem) " notes")))
                            (when (seq (:sources poem))
                              (dom/div
                                (dom/props {:style {:color "var(--color-text-secondary)"}
                                            :dir "rtl"})
                                (dom/text (str/join "، " (:sources poem)))))))
                        (when (= flow "poem")
                          (dom/p
                            (dom/props {:style {:margin "0 0 var(--sp-3) 0" :font-size "12px"
                                                :color "var(--color-text-secondary)"}})
                            (dom/text (str "The poem becomes one read-only topic. "
                                        "Every note keeps the book and page it was "
                                        "quoted from."))))
                        (when (= flow "epub")
                          (dom/div
                            (dom/props {:style {:margin-bottom "var(--sp-3)"}})
                            (dom/button
                              (dom/props {:type "button"
                                          :style {:background "transparent" :border "none" :color "var(--color-text-secondary)"
                                                  :font-size "13px" :cursor "pointer" :padding "0"
                                                  :display "flex" :align-items "center" :gap "4px"}})
                              (dom/text (if advanced-open "▾ Advanced" "▸ Advanced"))
                              (dom/On "click" (fn [_] (swap! !advanced-open not)) nil))
                            (when advanced-open
                              (dom/div
                                (dom/props {:style {:margin-top "8px" :padding "10px"
                                                    :border "1px solid var(--color-border)" :border-radius "var(--radius-sm)"
                                                    :background "var(--color-bg-subtle)"
                                                    :display "flex" :flex-direction "column" :gap "6px"}})
                                (dom/span
                                  (dom/props {:style {:font-size "12px" :font-weight "500" :color "var(--color-text-label)"}})
                                  (dom/text "Images"))
                                (dom/label
                                  (dom/props {:style {:display "flex" :align-items "center" :gap "8px" :font-size "13px" :cursor "pointer"}})
                                  (dom/input (dom/props {:type "radio" :name "image_mode" :value "reduce"})
                                    (set! (.-checked dom/node) (= image-mode "reduce"))
                                    (dom/On "change" (fn [_] (reset! !image-mode "reduce")) nil))
                                  (dom/text "Reduce size — shrink for faster loading"))
                                (dom/label
                                  (dom/props {:style {:display "flex" :align-items "center" :gap "8px" :font-size "13px" :cursor "pointer"}})
                                  (dom/input (dom/props {:type "radio" :name "image_mode" :value "strip"})
                                    (set! (.-checked dom/node) (= image-mode "strip"))
                                    (dom/On "change" (fn [_] (reset! !image-mode "strip")) nil))
                                  (dom/text "Strip images — text only"))))))
                        ;; A documentation build lands a whole tree rather than
                        ;; one document, and the archive's byte count says
                        ;; nothing about how much of it is kept — the theme's
                        ;; scripts and search index are dropped, the images are
                        ;; stored. Say what will happen; the report says what
                        ;; did.
                        (when (= flow "sphinx")
                          (dom/p
                            (dom/props {:style {:margin "0 0 var(--sp-3) 0" :font-size "12px"
                                                :color "var(--color-text-secondary)"}})
                            (dom/text (str "Every page becomes a topic, nested the way the site's "
                                        "folders are. Images are stored and links between pages "
                                        "are rewritten to open the imported topic."))))
                        (when (= flow "repo")
                          (dom/div
                            (dom/props {:style {:margin-bottom "var(--sp-3)"}})
                            (dom/label
                              (dom/props {:style {:display "flex" :align-items "center" :gap "8px"
                                                  :font-size "13px" :cursor "pointer"}})
                              (dom/input (dom/props {:type "checkbox"})
                                (set! (.-checked dom/node) extract-facts?)
                                (dom/On "change" (fn [_] (swap! !extract-facts? not)) nil))
                              (dom/text "Extract facts into the knowledge graph"))
                            (dom/p
                              (dom/props {:style {:margin "4px 0 0 24px" :font-size "12px"
                                                  :color "var(--color-text-secondary)"}})
                              (dom/text "Static analysis, runs in the background. You can also do this later from the Knowledge tab."))))
                        (dom/div
                          (dom/props {:style {:display "flex" :gap "var(--sp-2)" :justify-content "flex-end"}})
                          (forms/SubmitButton! :label (str "Import as " label)
                            :class "btn btn-primary"
                            :style {:font-weight "600" :order "1"}))))
                    :type :command
                    :show-buttons false
                    :Parse (e/fn [_ _tempid]
                             (cond
                               (and session-id (= flow "repo"))
                               [`Confirm-repo-session session-id extract-facts?]
                               (and session-id (= flow "supermemo"))
                               [`Confirm-supermemo-session session-id nil]
                               (and session-id (= flow "sphinx"))
                               [`Confirm-sphinx-session session-id nil]
                               ;; A poem package reaches a SESSION only when its
                               ;; .zip was dropped on the intake area or the Code
                               ;; card, which take the chunked route by
                               ;; extension. The Poem card uploads multipart, so
                               ;; its own path is the `upload-id` branch below.
                               (and session-id (= flow "poem"))
                               [`Confirm-poem-session session-id nil]
                               ;; nil is the destination parent: the tree root.
                               ;; A picker is not built yet — see
                               ;; plans/user-data-export-import.md §9.
                               (and session-id (= flow "account"))
                               [`Confirm-account-session session-id nil]
                               ;; A chunk-uploaded book. Carries image-mode like
                               ;; the staged EPUB path, because the parse that
                               ;; consumes it is the same one.
                               (and session-id (= flow "epub"))
                               [`Confirm-epub-session session-id (keyword image-mode)]
                               (= flow "account") [`Confirm-account-upload upload-id nil]
                               (= flow "repo") [`Confirm-repo-upload upload-id extract-facts?]
                               (= flow "supermemo") [`Confirm-supermemo-upload upload-id nil]
                               (= flow "sphinx") [`Confirm-sphinx-upload upload-id nil]
                               (= flow "poem") [`Confirm-poem-upload upload-id nil]
                               :else [`Confirm-staged-upload upload-id (keyword image-mode)])))]
      ;; Cancel button — local-only reset, not part of the form's commit stream.
      (dom/div
        (dom/props {:style {:display "flex" :gap "var(--sp-2)" :justify-content "flex-end"
                            :margin-top "var(--sp-2)"}})
        (dom/button
          (dom/props {:class "btn btn-secondary"})
          (dom/text "Cancel")
          (dom/On "click" (fn [_]
                            (reset! !staged nil)
                            (reset! !flow nil)
                            (reset! !extract-facts? false)
                            (reset! !stage :collecting))
            nil)))
      ;; `Confirm-repo-upload carries the extract-facts? flag and gates async
      ;; fact distillation; `Confirm-supermemo-upload carries no argument;
      ;; every other flow carries the image-mode keyword. The two `-session`
      ;; commands are the chunked-upload siblings: same arguments, but `u-id` is
      ;; an upload-session id rather than a staging id.
      (e/for [[token [head u-id arg]] (e/diff-by first (e/as-vec commits))]
        (when token
          ;; Busy overlay while the staged upload commits (sibling of the
          ;; offload; cleared on token spend via e/on-unmount).
          (e/on-unmount #(reset! !busy-msg nil))
          (case (reset! !busy-msg "Importing…")
            (case (reset-error! !error !quota-error?)
              (let [r (e/server (e/Offload #(cond
                                              (= head `Confirm-repo-session)
                                              (web-import/confirm-repo-session!* user-id u-id arg)
                                              (= head `Confirm-supermemo-session)
                                              (web-import/confirm-supermemo-session!* user-id u-id)
                                              (= head `Confirm-sphinx-session)
                                              (web-import/confirm-sphinx-session!* user-id u-id)
                                              (= head `Confirm-sphinx-upload)
                                              (web-import/confirm-sphinx-upload!* user-id u-id)
                                              (= head `Confirm-poem-session)
                                              (poem-import/confirm-poem-session!* user-id u-id)
                                              (= head `Confirm-poem-upload)
                                              (poem-import/confirm-poem-upload!* user-id u-id)
                                              (= head `Confirm-account-session)
                                              (web-import/confirm-account-session!* user-id u-id arg false)
                                              (= head `Confirm-epub-session)
                                              (web-import/confirm-epub-session!* user-id u-id arg)
                                              (= head `Confirm-account-upload)
                                              (web-import/confirm-account-upload!* user-id u-id arg false)
                                              (= head `Confirm-repo-upload)
                                              (web-import/confirm-repo-upload!* user-id u-id arg)
                                              (= head `Confirm-supermemo-upload)
                                              (web-import/confirm-supermemo-upload!* user-id u-id)
                                              :else
                                              (web-import/confirm-staged-upload!* user-id u-id arg))))]
                (case r
                  (if (:ok r)
                    ;; An account import returns no topic id — it lands a whole
                    ;; tree, not one document — so it navigates to the Library
                    ;; rather than to a viewer.
                    (case (if (:import-id r)
                            (navigate-to-library!)
                            (navigate-to-viewer! (:topic-id r)))
                      (token))
                    (case (url-set-error! !error !quota-error? !stage (:error r)) (token))))))))))))

;; Pre:  !score-pdf / !score-audio hold nil or {:upload-id :filename :size} —
;;       each slot uploads on pick (audio with purpose=score, lifting the
;;       Whisper cap) and stores its staged entry.
;; Post: once BOTH slots are staged, a Forms5 command form mounts; submit
;;       dispatches [Confirm-score pdf-id audio-id] to
;;       web-import/confirm-score-upload!* via e/server and navigates on success.
;; Invariant: a slot rejects a file whose classified flow ≠ its expected flow —
;;            the staged entry never holds the wrong media type.
(e/defn ScoreStage [user-id navigate-to-viewer! !stage !score-pdf !score-audio
                    !error !quota-error? !busy-msg]
  (e/client
    (let [score-pdf (e/watch !score-pdf)
          score-audio (e/watch !score-audio)
          !pdf-file (atom nil)
          !pdf-input (atom nil)
          !audio-file (atom nil)
          !audio-input (atom nil)
          slot-error! (fn [msg]
                        (reset! !error (or msg "Upload failed."))
                        (reset! !quota-error? false)
                        (reset! !stage :error))
          slot-response (fn [!slot expected ^js data]
                          (if (.-success data)
                            (if (and (.-upload_id data) (= expected (.-flow data)))
                              (reset! !slot {:upload-id (.-upload_id data)
                                             :filename (.-filename data)
                                             :size (.-size data)})
                              (slot-error! (str "That file was recognized as "
                                             (flow-label (.-flow data))
                                             " — expected " (flow-label expected) ".")))
                            (do (reset! !error (or (.-error data) "Upload failed."))
                                (reset! !quota-error? (or (= (.-code data) "over-quota")
                                                        (= (.-code data) "file-too-large")))
                                (reset! !stage :error))))
          on-pdf (fn [^js f]
                   (post-multipart! "/api/upload-file" f {}
                     (fn [data] (slot-response !score-pdf "pdf" data))
                     slot-error!))
          on-audio (fn [^js f]
                     (post-multipart! "/api/upload-file" f {"purpose" "score"}
                       (fn [data] (slot-response !score-audio "audio" data))
                       slot-error!))
          staged-style {:font-size "12px" :color "var(--color-success, #16a34a)"
                        :margin "-8px 0 var(--sp-3) 0"}]
      (FilePicker !pdf-file !pdf-input on-pdf nil ".pdf" "Sheet music (PDF)")
      (when score-pdf
        (dom/div (dom/props {:style staged-style})
          (dom/text (str "✓ " (:filename score-pdf) " (" (format-bytes (:size score-pdf)) ")"))))
      (FilePicker !audio-file !audio-input on-audio nil
        ".mp3,.m4a,.mp4,.wav,.webm,.ogg,.oga,.flac,.mpeg,.mpga"
        "Recording (mp3, m4a, wav, webm, ogg, flac)")
      (when score-audio
        (dom/div (dom/props {:style staged-style})
          (dom/text (str "✓ " (:filename score-audio) " (" (format-bytes (:size score-audio)) ")"))))
      (if-not (and score-pdf score-audio)
        (dom/p
          (dom/props {:style {:margin "0" :font-size "12px"
                              :color "var(--color-text-secondary)" :text-align "right"}})
          (dom/text "Pick both files to import."))
        (let [commits (forms/Form! {}
                        (e/fn Fields [_]
                          (dom/div
                            (dom/props {:style {:display "flex" :gap "var(--sp-2)"
                                                :justify-content "flex-end"}})
                            (forms/SubmitButton! :label "Import Score"
                              :class "btn btn-primary"
                              :style {:font-weight "600" :order "1"})))
                        :type :command
                        :show-buttons false
                        :Parse (e/fn [_ _tempid]
                                 [`Confirm-score
                                  (:upload-id score-pdf)
                                  (:upload-id score-audio)]))]
          (e/for [[token [_head pdf-id audio-id]] (e/diff-by first (e/as-vec commits))]
            (when token
              ;; Busy overlay while both staged uploads commit into one topic
              ;; (sibling of the offload; cleared on token spend via e/on-unmount).
              (e/on-unmount #(reset! !busy-msg nil))
              (case (reset! !busy-msg "Importing…")
                (case (reset-error! !error !quota-error?)
                  (let [r (e/server (e/Offload #(web-import/confirm-score-upload!*
                                                  user-id pdf-id audio-id)))]
                    (case r
                      (if (:ok r)
                        (case (navigate-to-viewer! (:topic-id r)) (token))
                        (case (url-set-error! !error !quota-error? !stage (:error r)) (token))))))))))))))

(e/defn StatusStage [message]
  (e/client
    (loading/Spinner message)))

(e/defn ErrorStage [!error !quota-error? on-try-again on-manage-library]
  (e/client
    (let [error-msg (e/watch !error)
          quota-error? (e/watch !quota-error?)]
      (dom/div
        (dom/props {:style {:padding "10px 12px" :margin-bottom "var(--sp-3)"
                            :background "var(--color-danger-bg, #fee)"
                            :border-radius "var(--radius-sm)"
                            :color "var(--color-danger-text)" :font-size "13px"}})
        (dom/text (or error-msg "Something went wrong.")))
      (dom/div
        (dom/props {:style {:display "flex" :gap "var(--sp-2)" :justify-content "flex-end"}})
        (when quota-error?
          (dom/button
            (dom/props {:style {:padding "4px 12px" :font-size "12px"
                                :background "transparent" :border "1px solid var(--color-danger)"
                                :color "var(--color-danger-text)" :border-radius "3px" :cursor "pointer"}})
            (dom/text "Manage Library")
            (dom/On "click" (fn [_] (on-manage-library)) nil)))
        (dom/button
          (dom/props {:class "btn btn-primary" :style {:font-weight "600" :order "1"}})
          (dom/text "Try again")
          (dom/On "click" (fn [_] (on-try-again)) nil))))))

;; ── Top-level ImportModal ──────────────────────────────────────────

;; ── Intake handoff ─────────────────────────────────────────────────

#?(:cljs
   (defn- take-intake!
     "Hand whatever the intake area collected to `consume!`, once.

      Pre : `!intake` is nil, or an atom holding nil or exactly ONE of
            {:file F} / {:paste {:format S :content S :title S?}} / {:url S} /
            {:staged {:upload-id S :filename S :dispatch :pdf|:epub :size N}},
            a fetched file waiting on the Import page.
      Post: the atom holds nil, and `consume!` ran at most once. Clearing before
            the call is what makes a remount a no-op rather than a second import.
      One plain fn rather than a `do` in the reactive body — `do` is concurrent in
      Electric, so the reset! and the call would race."
     [!intake consume!]
     (when-some [intake (some-> !intake deref)]
       (reset! !intake nil)
       (consume! intake)))
   :clj
   (defn- take-intake! [_!intake _consume!] nil))

#?(:cljs
   (defn- seed-paste!
     "Fill the paste editor from clipboard content the intake area classified.

      Pre : `paste` is {:format \"html\"|\"markdown\" :content S :title S?}.
      Post: the editor's format, title and the matching content atom hold it, and
            the stage is unchanged — the user still names and submits the topic,
            because a pasted body has no filename to take a title from."
     [{:keys [format content title]} !format !title !html-text !md-text]
     (reset! !format format)
     (reset! !title (or title ""))
     (if (= format "html")
       (reset! !html-text content)
       (reset! !md-text content))))

;; `!intake` is nil at every card call site and an atom at the intake-area call
;; site. It is a positional parameter, never a key in a map argument — Electric
;; serializes map arguments as data and an atom cannot be serialized.
(e/defn StagingUploadActivity
  "Mirror a chunked staging upload into the Activity monitor. Mounted at the APP
   ROOT so it keeps reporting after the modal closes.

   No canceller: `upload-archive!`/`upload-epub!` take a `:cancelled?` poll that
   this modal never wires, so there is nothing here that could stop the transfer,
   and offering Cancel would be a button that does nothing. Abandoning it is
   still safe — the uploader compensates on failure, and the hourly sweep reaps
   a session whose tab vanished."
  [user-id]
  (e/client
    (let [{:keys [run-id type filename sent total error running?]}
          (e/watch !staging-upload)]
      (when (some? run-id)
        (ac/ActivityMirror user-id type run-id
          (boolean running?)
          (or filename "uploading")
          sent total
          nil
          true
          nil
          (if error "failure" "success")
          error
          nil)))))

(e/defn ImportModal [!show user-id source-preset navigate! !intake]
  (e/client
    (let [!source (atom (or source-preset :url))
          !stage (atom :collecting)
          !flow (atom nil)
          !staged (atom nil)
          !filename (atom nil)
          !error (atom nil)
          !quota-error? (atom false)
          !file (atom nil)
          !file-input (atom nil)
          !title (atom "")
          !html-text (atom "")
          !md-text (atom "")
          !format (atom "markdown")
          !paste-url (atom "")
          !html-import-run-id (atom nil)
          !closed? (atom false)
          !image-mode (atom "reduce")
          !advanced-open (atom false)
          ;; repo confirm: whether to distill knowledge-graph facts on import
          ;; (opt-in; skippable later via the Knowledge tab's Distill action)
          !extract-facts? (atom false)
          ;; Score preset: the two staged slots ({:upload-id :filename :size} or nil)
          !score-pdf (atom nil)
          !score-audio (atom nil)
          ;; nil = idle; a string = an e/Offload import is in flight, shown as a
          ;; spinner overlay. Set/cleared by UrlInput and ConfirmingStage (the
          ;; two flows whose offload can't swap to StatusStage without being
          ;; unmounted). HTTP paths use the :fetching/:importing StatusStage.
          !busy-msg (atom nil)
          ;; nil, or a web address the intake area pasted. Set once by
          ;; `consume-intake!`; `AutoUrlImport` freezes it at mount.
          !auto-url (atom nil)
          source (e/watch !source)
          stage (e/watch !stage)
          ceilings (e/server (e/Offload #(itypes/ceilings* nil user-id)))
          cancel-html-import! (fn []
                                (when-some [run-id @!html-import-run-id]
                                  (reset! !html-import-run-id nil)
                                  (report-html-import! run-id "cancel" nil)))
          close-import! (fn []
                          (when (#{:fetching :text-confirming} @!stage)
                            (cancel-html-import!))
                          (reset! !closed? true)
                          (reset! !show false))
          navigate-to-viewer! (fn [doc-id]
                                (reset! !show false)
                                (navigate! :viewer (nav/nav-topic doc-id nil)))
          ;; An account import lands a whole tree, so there is no single topic to
          ;; open. Kept separate from navigate-to-viewer! rather than folded into
          ;; it on a nil doc-id: one name, one destination.
          navigate-to-library! (fn []
                                 (reset! !show false)
                                 (navigate! :library))
          ctx {:!stage !stage :!flow !flow :!staged !staged :!filename !filename
               :!error !error :!quota-error? !quota-error?
               :!title !title :!html-text !html-text :!md-text !md-text
               :navigate-to-viewer! navigate-to-viewer!}
          handle-resp (fn [^js data] (handle-upload-response data ctx))
          handle-fetch-err (fn [err]
                             (reset! !error err)
                             (reset! !stage :error))
          html-run-current? (fn [run-id]
                              (and (not @!closed?)
                                   (= run-id @!html-import-run-id)))
          html-import-error! (fn [run-id message]
                               (when (html-run-current? run-id)
                                 (report-html-import! run-id "fail" message)
                                 (reset! !html-import-run-id nil)
                                 (handle-fetch-err message)))
          html-import-response! (fn [run-id ^js response]
                                  (when (html-run-current? run-id)
                                    (cond
                                      (not (.-success response))
                                      (do (report-html-import! run-id "fail"
                                            (or (.-error response) "Import failed."))
                                          (reset! !html-import-run-id nil))

                                      (.-doc_id response)
                                      (reset! !html-import-run-id nil)

                                      (not= "html" (.-flow response))
                                      (do (report-html-import! run-id "fail"
                                            "The uploaded file is not HTML.")
                                          (reset! !html-import-run-id nil))

                                      (nil? (.-content response))
                                      (do (report-html-import! run-id "fail"
                                            "Unexpected response from server.")
                                          (reset! !html-import-run-id nil)))
                                    (handle-resp response)))
          post-html-import! (fn [params]
                              (let [review-run-id @!html-import-run-id
                                    run-id (or review-run-id (str (random-uuid)))
                                    send-content! (fn []
                                                    (post-form! "/api/upload-paste"
                                                      (assoc params "import-run-id" run-id)
                                                      #(html-import-response! run-id %)
                                                      #(html-import-error! run-id %)))]
                                (reset! !html-import-run-id run-id)
                                (reset! !stage :importing)
                                (if review-run-id
                                  (send-content!)
                                  (start-html-import! run-id html-run-current?
                                    send-content!
                                    #(html-import-error! run-id %)))))
          handle-file (fn [^js f]
                        (when (#{:fetching :text-confirming} @!stage)
                          (cancel-html-import!))
                        (reset-error! !error !quota-error?)
                        (reset! !file f)
                        (cond
                          ;; Archives take the chunked route, whatever their
                          ;; size — no threshold, so one code path serves a
                          ;; 30 MB collection and a 7.5 GB one. The document
                          ;; ceiling is deliberately NOT applied: it is the
                          ;; single-request ceiling, which chunking exists to get
                          ;; past. `/api/archive/init` enforces the 16 GB archive
                          ;; ceiling before a byte moves. Same reasoning as
                          ;; `quota/reserve-bytes!` over `check-and-bump!` on the
                          ;; server.
                          (archive-file? f)
                          (do (reset! !stage :fetching)
                              (upload-archive! f
                                (with-upload-activity "archive-upload" f
                                  {:on-progress
                                   (fn [sent total]
                                     (reset! !busy-msg
                                       (str "Uploading… " (upload-percent sent total)
                                            " of " (format-mb total))))
                                   :on-staged
                                   (fn [staged]
                                     (reset! !busy-msg nil)
                                     (reset! !staged staged)
                                     (reset! !flow (:flow staged))
                                     (reset! !stage :confirming))
                                   :on-error
                                   (fn [msg]
                                     (reset! !busy-msg nil)
                                     (handle-fetch-err msg))})))

                          ;; One ceiling check for every non-archive file, from
                          ;; the ceiling its own type carries: 25 MB for audio
                          ;; (Whisper), the user's upload_max_bytes for a
                          ;; document, 4 GB for an EPUB. Checking only the
                          ;; document cap here is what made an oversized mp3
                          ;; upload in full and fail server-side.
                          (when-some [cap (itypes/ceiling-for ceilings (.-name f))]
                            (> (.-size f) cap))
                          (do (reset! !error (str "File is " (format-mb (.-size f))
                                               " — limit is " (format-mb (itypes/ceiling-for ceilings (.-name f)))
                                               " for this file type."))
                              (reset! !quota-error? true)
                              (reset! !stage :error))

                          ;; EPUB takes the chunked route for the same reason an
                          ;; archive does, and with no threshold: one code path
                          ;; serves a 2 MB book and a 600 MB one. Its ceiling was
                          ;; already checked above, because unlike an archive's
                          ;; it is a real per-upload bound the client can state
                          ;; before a byte moves.
                          (= :epub-session (itypes/transport-for (.-name f)))
                          (do (reset! !stage :fetching)
                              (upload-epub! f
                                (with-upload-activity "epub-upload" f
                                  {:on-progress
                                   (fn [sent total]
                                     (reset! !busy-msg
                                       (str "Uploading… " (upload-percent sent total)
                                            " of " (format-mb total))))
                                   :on-staged
                                   (fn [staged]
                                     (reset! !busy-msg nil)
                                     (reset! !staged staged)
                                     (reset! !flow (:flow staged))
                                     (reset! !stage :confirming))
                                   :on-error
                                   (fn [msg]
                                     (reset! !busy-msg nil)
                                     (handle-fetch-err msg))})))

                          (html-file? f)
                          (let [run-id (str (random-uuid))]
                            (reset! !html-import-run-id run-id)
                            (reset! !stage :fetching)
                            (start-html-import! run-id html-run-current?
                              #(post-multipart! "/api/upload-file" f
                                 {"import-run-id" run-id}
                                 (fn [response] (html-import-response! run-id response))
                                 (fn [message] (html-import-error! run-id message)))
                              #(html-import-error! run-id %)))

                          :else
                          (do (reset! !stage :fetching)
                              (post-multipart! "/api/upload-file" f {}
                                handle-resp
                                handle-fetch-err))))
          ;; Several files open the Import Batch's list (D12). One file takes
          ;; `handle-file` as before. A pick that imports nothing says why.
          pick-files (fn [file-list]
                       (when-some [msg (batch-dialog/pick-files! file-list ceilings handle-file
                                         #(reset! !show :batch))]
                         (reset-error! !error !quota-error?)
                         (reset! !error msg)
                         (reset! !stage :error)))
          ;; The Poem card posts multipart, where `handle-file` would send any
          ;; .zip down the chunked archive route. The route has to be multipart
          ;; because only /api/upload-file returns a BODY, and the staged summary
          ;; the Poem confirm shows — title, poet, verse and note counts — travels
          ;; in it. /api/archive/finalize answers with a flow name and nothing
          ;; else. A package is four JSON files and is small by construction, so
          ;; it has no need of chunking; an oversized one is refused by the
          ;; server's own per-upload cap with a 413 this handler already renders.
          handle-poem-file (fn [^js f]
                             (reset-error! !error !quota-error?)
                             (reset! !file f)
                             (reset! !stage :fetching)
                             (post-multipart! "/api/upload-file" f {}
                               handle-resp
                               handle-fetch-err))
          on-paste-import (fn []
                            (reset-error! !error !quota-error?)
                            (let [format-v @!format
                                  title-v @!title
                                  content-v (if (= format-v "html") @!html-text @!md-text)]
                              (cond
                                (empty? title-v)
                                (do (reset! !error "Title is required.")
                                    (reset! !stage :error))

                                (empty? content-v)
                                (do (reset! !error "Content is required.")
                                    (reset! !stage :error))

                                :else
                                (let [params (cond-> {"format" format-v
                                                     "title" title-v
                                                     "content" content-v}
                                               (and (= format-v "html") (seq @!paste-url))
                                               (assoc "url" @!paste-url))]
                                  (if (= format-v "html")
                                    (post-html-import! params)
                                    (do (reset! !stage :importing)
                                        (post-form! "/api/upload-paste" params
                                          handle-resp
                                          handle-fetch-err)))))))
          ;; A blank title uses the current local date and time.
          on-new-topic (fn [title]
                         (reset-error! !error !quota-error?)
                         (let [title-v (if (str/blank? title) (util/default-topic-title) title)]
                           (reset! !stage :importing)
                           (post-form! "/api/create-topic" {"title" title-v}
                             handle-resp
                             handle-fetch-err)))
          ;; Pre: title is non-blank (TextFileReviewStage's :required enforces).
          on-text-confirm (fn [title]
                            (reset-error! !error !quota-error?)
                            (let [flow-v @!flow
                                  content-v (if (= flow-v "html") @!html-text @!md-text)]
                              (let [params {"format" flow-v
                                            "title" title
                                            "content" content-v}]
                                (if (= flow-v "html")
                                  (post-html-import! params)
                                  (do (reset! !stage :importing)
                                      (post-form! "/api/upload-paste" params
                                        handle-resp
                                        handle-fetch-err))))))
          on-cancel-text (fn []
                           (cancel-html-import!)
                           (reset! !html-text "")
                           (reset! !md-text "")
                           (reset! !title "")
                           (reset! !filename nil)
                           (reset! !flow nil)
                           (reset! !stage :collecting))
          on-try-again (fn []
                         (reset-error! !error !quota-error?)
                         (reset! !stage :collecting))
          on-manage-library (fn []
                              (reset! !show false)
                              (navigate! :library))
          ;; Exactly one of the four intake shapes, applied at mount. A file
          ;; reuses handle-file, so the ceilings and the transport split stay in
          ;; one place. A url arms `!auto-url`, which mounts `AutoUrlImport`.
          consume-intake! (fn [{:keys [file paste url staged]}]
                            (cond
                              file (handle-file file)
                              paste (seed-paste! paste !format !title !html-text !md-text)
                              url (reset! !auto-url url)
                              ;; Already on the server: go straight to the confirm step.
                              staged (url-set-staged! !staged !flow !stage staged)))
          ;; Universal drop handler — switches to file source on any drop.
          ;; Score has two typed dropzones of its own; hijacking those drops
          ;; into the single-file flow would discard the slot pairing.
          on-modal-drop (fn [e]
                          (.preventDefault e)
                          (cond
                            (= @!source :score) nil
                            ;; The file picker takes a batch (D12).
                            (= @!source :file) (pick-files (-> e .-dataTransfer .-files))
                            :else
                            (when-some [f (-> e .-dataTransfer .-files (aget 0))]
                              (reset! !source :file)
                              (handle-file f))))
          title (case source
                  :url "Import from URL"
                  :file "Upload"
                  :code "Import Code"
                  :audio "Upload Audio"
                  :score "Import Score"
                  :poem "Import Poem"
                  :paste "Paste"
                  :new-topic "New Topic"
                  "Import")]
      ;; What the intake area collected, consumed once at mount. The page never
      ;; duplicates this modal's transport routing or its ceiling checks — it
      ;; decides only WHICH modal opens (import-types/transport-for).
      (e/on-unmount
        #(do (reset! !closed? true)
             (when (#{:fetching :text-confirming} @!stage)
               (cancel-html-import!))))
      (e/snapshot (take-intake! !intake consume-intake!))
      (when-some [u (e/watch !auto-url)]
        (AutoUrlImport user-id u navigate-to-viewer!
          !stage !staged !flow !error !quota-error?))
      (dom/div
        (dom/props {:class "modal-backdrop" :tabindex "-1" :autofocus true})
        (modal/ModalEscape close-import! "Import")
        (dom/On "click" (fn [e]
                          (when (= (.-target e) (.-currentTarget e))
                            (close-import!)))
          nil)
        (dom/div
          (dom/props {:class (case source
                               :paste "modal-content modal-lg"
                               "modal-content")
                      ;; position:relative anchors the busy-overlay (inset:0).
                      :style (case source
                               :paste {:max-height "85vh" :display "flex" :flex-direction "column"
                                       :position "relative"}
                               {:width "500px" :max-width "90%" :position "relative"})})
          (dom/On "dragover" (fn [e] (.preventDefault e)) nil)
          (dom/On "drop" on-modal-drop nil)

          (dom/h3
            (dom/props {:style {:margin "0 0 16px 0" :font-size "16px"}})
            (dom/text title))

          (case stage
            :fetching (StatusStage "Fetching…")
            :importing (StatusStage "Importing…")
            :confirming (ConfirmingStage user-id navigate-to-viewer! navigate-to-library!
                                         !stage !staged !flow
                                         !image-mode !advanced-open !extract-facts?
                                         !error !quota-error? !busy-msg)
            :text-confirming (TextFileReviewStage !flow !filename !title
                                                  on-text-confirm on-cancel-text)
            :error (ErrorStage !error !quota-error? on-try-again on-manage-library)
            :done nil
            ;; :collecting (default)
            (case source
              :url (UrlInput user-id navigate-to-viewer!
                             !stage !staged !flow !error !quota-error? !busy-msg)
              ;; Documents only. The archive extensions moved to the Code card
              ;; and to the intake area, so this dialog no longer offers a .zip
              ;; whose three possible flows it could not name in one line.
              ;; Two ceilings, not one: EPUB is chunk-uploaded and bounded by
              ;; `epub/max-epub-bytes`, while the other three are multipart and
              ;; bounded by the single-request cap. One number for four types
              ;; would understate EPUB by an order of magnitude, which is the
              ;; drift `ceilings*` exists to prevent — so the line names both.
              ;; Audio is offered too: this picker takes an Import Batch (D12),
              ;; and a batch carries audio (D3). One audio file takes
              ;; `handle-file`'s multipart branch, under the audio ceiling.
              :file (let [doc-cap (when-some [n (:document ceilings)]
                                    (when (pos? n) (format-mb n)))
                          epub-cap (when-some [n (:epub ceilings)]
                                     (when (pos? n) (format-mb n)))
                          audio-cap (when-some [n (:audio ceilings)]
                                      (when (pos? n) (format-mb n)))]
                      (FilePicker !file !file-input handle-file pick-files
                                  (itypes/accept-attr ["PDF" "EPUB" "HTML" "Markdown" "Audio"])
                                  (cond
                                    (and doc-cap epub-cap audio-cap)
                                    (str "PDF, HTML or Markdown up to " doc-cap
                                         ". EPUB up to " epub-cap
                                         ". Audio up to " audio-cap ".")
                                    doc-cap
                                    (str "PDF, EPUB, HTML, Markdown or audio. Maximum " doc-cap ".")
                                    :else
                                    "PDF, EPUB, HTML, Markdown or audio.")))
              ;; A code base arrives as a .zip. Its FLOW still comes from the
              ;; archive's entry names at finalize (ct/classify-archive), so an
              ;; account export dropped here imports as an account — the label
              ;; restricts what the dialog offers, never what the server resolves.
              :code (FilePicker !file !file-input handle-file nil
                                ".zip"
                                "A code base as a .zip. FreeMemo reads the file tree and imports the source files.")
              ;; .mp4 and .webm are absent deliberately: both route to the video
              ;; import, so offering them here would import the same file two
              ;; different ways depending on which control the user reached.
              :audio (FilePicker !file !file-input handle-file nil
                                 (itypes/accept-attr ["Audio"])
                                 "Audio file (mp3, m4a, wav, ogg, flac). Maximum 25 MB.")
              ;; A poem package, not a document: the file dialog offers .zip
              ;; and the hint names the four files, because a .zip that is not a
              ;; package routes to Code or SuperMemo on the server and imports as
              ;; something the user did not choose.
              :poem (FilePicker !file !file-input handle-poem-file nil
                                ".zip"
                                (str "A poem package as a .zip, holding manifest.json, "
                                  "verses.json, notes.json and sources.json at its root. "
                                  "The poem becomes one read-only topic."))
              :score (ScoreStage user-id navigate-to-viewer! !stage
                                 !score-pdf !score-audio
                                 !error !quota-error? !busy-msg)
              :paste (PasteEditor !format !title !paste-url !html-text !md-text
                                  on-paste-import)
              :new-topic (NewTopicInput on-new-topic)
              nil))

          ;; Busy overlay for the e/Offload flows (URL / staged-confirm): covers
          ;; the still-mounted form with a centered spinner so the offload keeps
          ;; running underneath. Cleared by the owning component on token spend.
          (when-some [msg (e/watch !busy-msg)]
            (dom/div
              (dom/props {:style {:position "absolute" :inset "0"
                                  :background "var(--color-bg-card)"
                                  :border-radius "var(--radius-lg)"
                                  :display "flex" :align-items "center" :justify-content "center"
                                  :z-index "1"}})
              (loading/Spinner msg))))))))
