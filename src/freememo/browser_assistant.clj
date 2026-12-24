(ns freememo.browser-assistant
  "Ask the Reading Assistant from the app at `/app/`. A turn is a job of `freememo.browser-jobs`,
   and the id of the job is the `client_id` of the message. So a request that comes two times
   starts one run.

   | Route                         | Takes                                             | Does                                   |
   |-------------------------------|---------------------------------------------------|----------------------------------------|
   | POST /api/web/assistant/ask   | `job`, `topic`, `chat`, `text`, `mode`, `webSearch`, `references` | starts the turn        |
   | POST /api/web/assistant/retry | `job`, `topic`, `chat`, `answer`                  | sends the turn of a failed answer again |
   | GET  /api/web/assistant/runs  | `ids`, with commas                                | the state and the text of these turns  |
   | GET  /api/web/assistant/chat  | `topic`, `chat`, `before`                         | one page of a chat                     |
   | GET  /api/web/assistant/chats | `topic`, `search`, `offset`                       | one page of the chats of a document    |
   | POST /api/web/assistant/chats | `chat`, `op`, `title`, `pinned`                   | opens, renames, pins or deletes a chat |

   `POST /api/web/jobs/cancel` stops a turn, and the text that came until then stays.

   `ask` and `retry` answer as each job does. `chat` is the id of the chat, or null for a new one.
   The server builds the request (`freememo.assistant`), so the browser sends no text of a document.
   `references` has the ids of the documents that the message names with `@`, or null.

   `runs` answers as `GET /api/web/jobs` does, with `turns`: [{job, chat, rows}]. A row is one of
     {id, role: user, inherited, text, job, images}
     {id, role: assistant, inherited, status, error, notice, html or text, sources: [{key, label, title, page, html or text}]}
     {id, role: event, inherited, type, text}
   An inherited row is of the chat that this one is a fork of.
   The HTML is sanitized, and its formulas are TeX. A citation is a link with the title `evidence:KEY`.

   THE RUN DECIDES the end of the job, also when the Electric app stopped it."
  (:require [clojure.string :as str]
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

(def ^:private chat-gone "This chat is not on the server any more.")

(defn- failed [error]
  (jobs/failed error "The Assistant could not answer."))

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

(defn- run-of-answer
  "The id of the run that gave the message `answer` of `chat`, or nil."
  [user-id chat answer]
  (:run_uuid
    (jdbc/execute-one! db/ds
      ["SELECT r.run_uuid FROM assistant_runs r JOIN assistant_chats c ON c.id = r.chat_id
         WHERE c.user_id = ? AND c.id = ? AND r.assistant_message_id = ?" user-id chat answer]
      opts)))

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

(defn- wire-row [{:assistant_messages/keys [id role content client_id image_media_ids render-mode safe-html inherited?]
                  :assistant_run/keys [status error notice evidence]
                  :assistant_event/keys [type]}]
  (let [row {:id (str id) :role role :inherited (boolean inherited?)}]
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

(defn- document-of
  "The Source Document of `topic`, or nil when the account has no such topic."
  [user-id topic]
  (when (db/owns-topic? user-id topic) (db/get-root-topic-id topic)))

(defn- chat-in
  "`chat`, if it is a live chat of the document `root`, or nil."
  [user-id root chat]
  (when (and root chat (= root (:assistant_chats/root_topic_id (db/get-assistant-chat user-id chat))))
    chat))

(defn- place-problem
  "Why no turn can start in `chat` of the document `root`, or nil. A `chat` of nil is a new one."
  [user-id root chat]
  (cond
    (nil? (when root (db/get-topic-for-user user-id root))) "This topic is not on the server any more."
    (and chat (nil? (chat-in user-id root chat))) chat-gone))

(defn- active-problem [user-id chat]
  (when (and chat (assistant/active-run* nil user-id chat))
    "This chat already has an active operation."))

(defn- problem
  "Why the turn cannot start, or nil. `root` is the document of the topic."
  [user-id root {:strs [chat text references]}]
  (or (place-problem user-id root chat)
    (when (slash/parse text)
      (str (first (str/split (str/trim text) #"\s")) " is not yet available in this app."))
    (when-not (every? #(db/get-topic-for-user user-id %) references)
      "A document of this message is not on the server any more. Remove its reference and send the message again.")
    (active-problem user-id chat)))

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
  [user-id id {:strs [topic chat text mode webSearch references] :as body} !chat]
  (let [root (document-of user-id topic)
        error (or (problem user-id root body)
                (when chat (choose! user-id chat body)))
        result (if error
                 {:error error}
                 (assistant/submit-chat-input! user-id root topic chat mode webSearch text (vec (distinct references)) id))]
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

(defn- begin-retry!
  "`begin!` for the turn of the failed answer `answer`. The provider gets the same request again."
  [user-id id {:strs [topic chat answer]} !chat]
  (let [error (or (place-problem user-id (document-of user-id topic) chat)
                (active-problem user-id chat))
        run (when-not error (run-of-answer user-id chat answer))
        result (cond
                 error {:error error}
                 (nil? run) {:error "This answer is not on the server any more."}
                 :else (assistant/retry-answer-run! user-id run id))]
    (if (:error result)
      (failed result)
      (do (reset! !chat chat)
          nil))))

(defn- with-turn
  "Start the job of a turn, if its body is `good?`. `begin!` is the function above for its route."
  [request good? begin!]
  (jobs/with-job request
    (fn [user-id id body]
      (if-not (good? body)
        (jobs/bad-request)
        (let [!chat (atom nil)]
          (jobs/start!
            {:user-id user-id :id id :kind "assistant"
             :begin! #(begin! user-id id body !chat)
             :settled #(settled user-id id @!chat)
             :cancel! #(stop! user-id id @!chat)})
          nil)))))

(defn- good-turn? [{:strs [topic chat text mode webSearch references]}]
  (and (integer? topic) (or (nil? chat) (integer? chat)) (string? text) (modes/known-id? mode) (boolean? webSearch)
    (or (nil? references) (and (sequential? references) (every? integer? references)))))

(defn ask-handler
  "POST /api/web/assistant/ask"
  [request]
  (with-turn request good-turn? begin!))

(defn retry-handler
  "POST /api/web/assistant/retry. `answer` is the id of the failed answer."
  [request]
  (with-turn request (fn [{:strs [topic chat answer]}] (every? integer? [topic chat answer])) begin-retry!))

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

;; ── The pages of a chat ────────────────────────────────────────────

(defn- number-param
  "A number of the query: nil when it is absent, and :bad when it is no number."
  [request param]
  (when-let [text (local-http/query-param request param)]
    (or (parse-long text) :bad)))

(defn- cursor-param
  "The place in the query that a page ends before: nil when it is absent, and :bad when it is no place."
  [request]
  (when-let [text (local-http/query-param request "before")]
    (let [place (mapv parse-long (str/split text #","))]
      (if (and (= 4 (count place)) (every? some? place)) place :bad))))

(defn chat-handler
  "GET /api/web/assistant/chat?topic=ID&chat=ID&before=PLACE
   With no `chat`, it is the chat that the document had open last. With `before`, the page has the rows before
   that place, and a `chat` must be there too.
   Post: {chat, rows, more, before, running}. `rows` are at most 50, the newest ones. `more` says if there are older
         ones, and `before` is the place for them. `running` says if an answer or a compaction runs in the chat.
         With no such chat in the document, `chat` is null."
  [request]
  (let [{:keys [user-id]} (desktop-auth/requester request)
        topic (number-param request "topic")
        named (number-param request "chat")
        before (cursor-param request)]
    (cond
      (nil? user-id) (jobs/json-response 401 {:error "unauthorized"})
      (or (nil? topic) (some #{:bad} [topic named before]) (and before (nil? named))) (jobs/bad-request)
      :else
      (let [root (document-of user-id topic)
            chat (when root (if named (chat-in user-id root named) (assistant/last-opened-chat-id* user-id root)))
            page (when chat (assistant/transcript-page* nil user-id chat before))]
        (jobs/json-response 200
          {:chat (when chat (chat-row user-id chat))
           :rows (mapv wire-row (:rows page))
           :more (boolean (:more? page))
           :before (when (:more? page) (str/join "," (:cursor page)))
           :running (some? (assistant/active-run* nil user-id chat))})))))

;; ── The chats of a document ────────────────────────────────────────

(defn- list-row [{:keys [id label activity-ms pinned-ms parent-id]}]
  {:id id :title label :activity activity-ms :pinned (some? pinned-ms) :parent parent-id})

(defn chats-handler
  "GET /api/web/assistant/chats?topic=ID&search=TEXT&offset=N
   Post: {chats, more}: at most 50 chats of the document whose titles have the text, and if there are more. The pinned
         ones come first, and then the newest. A chat is {id, title, activity, pinned, parent}, with the time of its
         last activity in milliseconds. `parent` is the id of the chat that it is a fork of, or null."
  [request]
  (let [{:keys [user-id]} (desktop-auth/requester request)
        topic (number-param request "topic")
        offset (or (number-param request "offset") 0)]
    (cond
      (nil? user-id) (jobs/json-response 401 {:error "unauthorized"})
      (or (nil? topic) (some #{:bad} [topic offset]) (neg? offset)) (jobs/bad-request)
      :else
      (let [root (document-of user-id topic)
            {:keys [rows more?]} (when root
                                   (history/chat-page user-id root (local-http/query-param request "search") offset))]
        (jobs/json-response 200 {:chats (mapv list-row rows) :more (boolean more?)})))))

(defn- change-of
  "The action of `assistant/apply-chat-history-action!` that the body asks for, or nil."
  [{:strs [chat op title pinned]}]
  (when (integer? chat)
    (case op
      ("open" "delete") {:op (keyword op) :chat-id chat}
      "rename" (when (string? title) {:op :rename :chat-id chat :title title})
      "pin" (when (boolean? pinned) {:op :pin :chat-id chat :pinned? pinned})
      nil)))

(defn change-handler
  "POST /api/web/assistant/chats. `op` is open, rename, pin or delete. A delete takes the forks of the chat too, and
   the history of the Electric app can undo it.
   Post: {chat, error}: the chat as it is now, or null when it is not there."
  [request]
  (let [{:keys [user-id]} (desktop-auth/requester request)
        change (when user-id (change-of (desktop-auth/request-params request)))]
    (cond
      (nil? user-id) (jobs/json-response 401 {:error "unauthorized"})
      (nil? change) (jobs/bad-request)
      :else
      (let [{:keys [chat-id]} change
            root (:assistant_chats/root_topic_id (db/get-assistant-chat user-id chat-id))
            {:keys [success]} (when root (assistant/apply-chat-history-action! user-id change))]
        (jobs/json-response 200
          {:chat (some-> (when root (history/active-chat user-id root chat-id)) list-row)
           :error (when-not success chat-gone)})))))
