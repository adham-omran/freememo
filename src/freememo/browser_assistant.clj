(ns freememo.browser-assistant
  "Ask the Reading Assistant from the app at `/app/`. A turn is a job of `freememo.browser-jobs`,
   and the id of the job is the `client_id` of the message. So a request that comes two times
   starts one run.

   | Route                        | Takes                                             | Does                                   |
   |------------------------------|---------------------------------------------------|----------------------------------------|
   | POST /api/web/assistant/ask  | `job`, `topic`, `chat`, `text`, `mode`, `webSearch` | starts the turn                      |
   | GET  /api/web/assistant/runs | `ids`, with commas                                | the state and the text of these turns  |
   | GET  /api/web/assistant/chat | `topic`                                           | the chat that the document had open last |

   `POST /api/web/jobs/cancel` stops a turn, and the text that came until then stays.

   `ask` answers as each job does. `chat` is the id of the chat, or null for a new one. The server
   builds the request (`freememo.assistant`), so the browser sends no text of a document.

   `runs` answers as `GET /api/web/jobs` does, with `turns`: [{job, chat, rows}]. A row is one of
     {id, role: user, text, job, images}
     {id, role: assistant, status, error, notice, html or text, sources: [{key, label, title, page, html or text}]}
     {id, role: event, type, text}
   The HTML is sanitized, and its formulas are TeX. A citation is a link with the title `evidence:KEY`.

   THE RUN DECIDES the end of the job, also when the Electric app stopped it."
  (:require [clojure.string :as str]
            [freememo.activity :as activity]
            [freememo.assistant :as assistant]
            [freememo.assistant-history :as history]
            [freememo.assistant-modes :as modes]
            [freememo.assistant-slash :as slash]
            [freememo.browser-jobs :as jobs]
            [freememo.db :as db]
            [freememo.desktop-auth :as desktop-auth]
            [freememo.local-http :as local-http]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(def ^:private active? #{"queued" "streaming" "stop-requested"})

(defn- failed [error]
  {:state "failed"
   :message (or (activity/error-message error) "The Assistant could not answer.")
   :reason (activity/error-kind error)})

;; ── The run of a turn ──────────────────────────────────────────────

(defn- run-of
  "The newest run of the turn `id`, or nil. The Assistant sends a request that was too long a second
   time, as a retry with a message of its own, so this follows the retries."
  [user-id id]
  (jdbc/execute-one! db/ds
    ["WITH RECURSIVE runs AS (
        SELECT r.run_uuid, r.chat_id, r.status, r.error_text, r.user_message_id, r.assistant_message_id, 0 AS tries
          FROM assistant_messages m JOIN assistant_chats c ON c.id = m.chat_id JOIN assistant_runs r ON r.user_message_id = m.id
         WHERE m.client_id = ? AND c.user_id = ?
        UNION ALL
        SELECT r.run_uuid, r.chat_id, r.status, r.error_text, r.user_message_id, r.assistant_message_id, runs.tries + 1
          FROM assistant_runs r JOIN runs ON r.retry_of_run_uuid = runs.run_uuid AND r.chat_id = runs.chat_id)
      SELECT runs.* FROM runs JOIN assistant_messages m ON m.id = runs.assistant_message_id
       ORDER BY runs.tries DESC, m.ord DESC LIMIT 1" id user-id]
    opts))

(defn- end-of-run
  "The end of the job for `run`, or nil while the run is active."
  [{:keys [status error_text]}]
  (case status
    "completed" {:state "done"}
    "stopped" {:state "cancelled"}
    "failed" (if (= db/interrupted-by-restart error_text) {:state "stopped"} (failed error_text))
    nil))

(defn- turn-end
  "The end of the turn `id`, or nil while it runs or when it has no run yet. A run that fails can have a
   second try, which exists when the chat is not preparing any more. So this reads the run again."
  [user-id id]
  (let [run (run-of user-id id)]
    (when (and (end-of-run run) (not (assistant/preparing? (:chat_id run))))
      (end-of-run (run-of user-id id)))))

(defn- settled
  "The end of a turn that this process runs in `chat`, or nil while it runs."
  [user-id id chat]
  (when chat
    (or (turn-end user-id id)
      (when-not (or (assistant/preparing? chat) (run-of user-id id))
        (failed nil)))))

;; ── The rows ───────────────────────────────────────────────────────

(defn- source-row [{:keys [citation_key display_label document_title page_number quoted_html quoted_text]}]
  {:key citation_key :label (or display_label "document-level evidence") :title (or document_title "Untitled document")
   :page page_number :html quoted_html :text quoted_text})

(defn- wire-row [{:assistant_messages/keys [id role content client_id image_media_ids render-mode safe-html]
                  :assistant_run/keys [status error notice evidence]
                  :assistant_event/keys [type]}]
  (let [row {:id (str id) :role role}]
    (case role
      "user" (assoc row :text content :job client_id :images (vec image_media_ids))
      "assistant" (assoc row :status (or status "completed") :error error :notice notice
                    :html safe-html :text (when (= "plain-text" render-mode) content)
                    :sources (mapv source-row evidence))
      (assoc row :type type :text content))))

(defn- chat-row [user-id chat-id]
  (when-let [{:assistant_chats/keys [id title mode web_search]} (db/get-assistant-chat user-id chat-id)]
    {:id id :title title :mode (:id (modes/resolve-mode mode)) :webSearch (boolean web_search)}))

(defn- turn [user-id id]
  (let [{:keys [chat_id user_message_id assistant_message_id]} (run-of user-id id)]
    {:job id
     :chat (when chat_id (chat-row user-id chat_id))
     :rows (mapv wire-row (assistant/transcript-rows-of user-id (filterv some? [user_message_id assistant_message_id])))}))

;; ── The start of a turn ────────────────────────────────────────────

(defn- problem
  "Why the turn cannot start, or nil. `root` is the document of the topic."
  [user-id root {:strs [chat text]}]
  (let [row (when chat (db/get-assistant-chat user-id chat))]
    (cond
      (nil? (when root (db/get-topic-for-user user-id root)))
      "This topic is not on the server any more."

      (and chat (not= root (:assistant_chats/root_topic_id row)))
      "This chat is not on the server any more."

      (slash/parse text)
      (str (first (str/split (str/trim text) #"\s")) " is not yet available in this app.")

      (and chat (assistant/active-run* nil user-id chat))
      "This chat already has an active operation.")))

(defn- choose!
  "Write the mode and the web search of an existing chat, if the turn has others. Post: why it did not work, or nil."
  [user-id chat {:strs [mode webSearch]}]
  (let [now (chat-row user-id chat)
        written (cond-> []
                  (not= mode (:mode now)) (conj (assistant/set-chat-mode! user-id chat mode))
                  (not= webSearch (:webSearch now)) (conj (assistant/set-chat-web-search! user-id chat webSearch)))]
    (some :error written)))

(defn- begin!
  "Start the turn, and tell `!chat` its chat. Post: nil, or the end of the job when it cannot start."
  [user-id id {:strs [topic chat text mode webSearch] :as body} !chat]
  (let [root (when (db/owns-topic? user-id topic) (db/get-root-topic-id topic))
        error (or (problem user-id root body)
                (when chat (choose! user-id chat body)))
        result (if error
                 {:error error}
                 (assistant/submit-chat-input! user-id root topic chat mode webSearch text [] id))]
    (if (:error result)
      (failed result)
      (do (reset! !chat (:chat-id result))
          nil))))

(defn- stop!
  "Stop the turn, unless it ended. A turn whose chat is not known yet goes on, and the next Stop reaches it."
  [user-id id chat]
  (when chat
    (let [end (settled user-id id chat)]
      (when-not end (assistant/stop-active-run! user-id chat))
      (jobs/end! user-id id (or end {:state "cancelled"})))))

(defn- good-body? [{:strs [topic chat text mode webSearch]}]
  (and (integer? topic) (or (nil? chat) (integer? chat)) (string? text) (modes/known-id? mode) (boolean? webSearch)))

(defn ask-handler
  "POST /api/web/assistant/ask"
  [request]
  (jobs/with-job request
    (fn [user-id id body]
      (if-not (good-body? body)
        (jobs/bad-request)
        (let [!chat (atom nil)]
          (jobs/start!
            {:user-id user-id :id id :kind "assistant"
             :begin! #(begin! user-id id body !chat)
             :settled #(settled user-id id @!chat)
             :cancel! #(stop! user-id id @!chat)})
          nil)))))

;; ── The state of a turn ────────────────────────────────────────────

(defn- end-lost-run!
  "End the run of a turn whose process ended, so that its chat takes the next turn."
  [user-id {:keys [id state]}]
  (when (= "stopped" state)
    (let [{:keys [status run_uuid]} (run-of user-id id)]
      (when (active? status)
        (db/fail-assistant-run! run_uuid db/interrupted-by-restart)))))

(defn runs-handler
  "GET /api/web/assistant/runs?ids=ID,ID"
  [request]
  (jobs/with-ids request
    (fn [user-id ids]
      (doseq [id ids]
        (when-let [end (turn-end user-id id)] (jobs/end! user-id id end)))
      (let [{:keys [jobs] :as states} (jobs/states! user-id ids)]
        (run! #(end-lost-run! user-id %) jobs)
        (jobs/json-response 200 (assoc states :turns (mapv #(turn user-id (:id %)) jobs)))))))

;; ── The open chat of a document ────────────────────────────────────

(defn chat-handler
  "GET /api/web/assistant/chat?topic=ID
   Post: {chat, rows, more, running}. `rows` are the newest 50, `more` says if there are older ones, and `running` if
         an answer or a compaction runs in the chat. With no chat, or with no such topic, `chat` is null."
  [request]
  (let [{:keys [user-id]} (desktop-auth/requester request)
        topic (some-> (local-http/query-param request "topic") parse-long)]
    (cond
      (nil? user-id) (jobs/json-response 401 {:error "unauthorized"})
      (nil? topic) (jobs/bad-request)
      :else
      (let [root (when (db/owns-topic? user-id topic) (db/get-root-topic-id topic))
            chat (when root (assistant/last-opened-chat-id* user-id root))
            page (when chat (assistant/transcript-page* nil user-id chat nil))]
        (jobs/json-response 200
          {:chat (when chat (chat-row user-id chat))
           :rows (mapv wire-row (:rows page))
           :more (boolean (:more? page))
           :running (some? (assistant/active-run* nil user-id chat))})))))
