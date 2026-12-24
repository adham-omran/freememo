(ns freememo.assistant-history
  "Bounded reads for the assistant transcript, history picker, and mentions."
  (:require [clojure.string :as str]
            [freememo.assistant-chat-tree :as tree]
            [freememo.db :as db]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(def page-size 50)
(def ^:private read-options {:builder-fn rs/as-unqualified-maps})

(defn- literal-pattern [query]
  (str "%" (str/replace (str/lower-case (str/trim (or query "")))
             #"[\\%_]" #(str "\\" %)) "%"))

(defn document-options
  "Return at most 50 owned document titles matching literal query text."
  [user-id current-root-id query]
  (jdbc/execute! db/ds
    ["SELECT id, coalesce(title, 'Untitled') AS title FROM topics
       WHERE user_id = ? AND parent_id IS NULL AND staged_delete_id IS NULL
         AND id <> ? AND kind NOT IN ('repo', 'score')
         AND lower(coalesce(title, 'Untitled')) LIKE ?
       ORDER BY (lower(coalesce(title, 'Untitled')) = ?) DESC, created_at DESC, id DESC LIMIT ?"
     user-id current-root-id (literal-pattern query)
     (str/lower-case (str/trim (or query ""))) page-size]
    read-options))

(defn chat-option [row]
  (when row
    {:id (:id row) :label (or (:title row) "Untitled")
     :mode (:mode row) :web-search? (:web_search row)
     :activity-ms (:activity_ms row) :pinned-ms (:pinned_ms row)
     :parent-id (:parent_chat_id row) :fork-message-id (:fork_message_id row)
     :fork-position (tree/fork-position row)
     :excluded? (boolean (:excluded row))}))

(def ^:private chats-sql
  "The chats `c` as `chat-option` reads them. A query adds its own WHERE and
   ORDER BY."
  (str "SELECT c.id, c.title, c.mode, c.web_search, c.parent_chat_id, c.fork_message_id,
               c.excluded_at IS NOT NULL AS excluded, "
    db/assistant-chat-fork-columns ", " db/assistant-chat-activity-column ",
               (extract(epoch FROM (c.pinned_at AT TIME ZONE current_setting('TimeZone'))) * 1000)::bigint AS pinned_ms
          FROM assistant_chats c
          LEFT JOIN assistant_messages fm ON fm.id = c.fork_message_id "))

(defn active-chat
  "Read active metadata independently from any history result page."
  [user-id root-topic-id chat-id]
  (when chat-id
    (chat-option
      (jdbc/execute-one! db/ds
        [(str chats-sql
           "WHERE c.user_id = ? AND c.root_topic_id = ? AND c.id = ?
              AND c.staged_delete_id IS NULL")
         user-id root-topic-id chat-id] read-options))))

(defn chat-page
  "Read one bounded search page. Extra metadata establishes the next-page flag."
  [user-id root-topic-id query offset]
  (let [rows (jdbc/execute! db/ds
               [(str chats-sql
                  "WHERE c.user_id = ? AND c.root_topic_id = ? AND c.staged_delete_id IS NULL
                     AND lower(coalesce(c.title, 'Untitled')) LIKE ?
                   ORDER BY c.pinned_at DESC NULLS LAST, activity_ms DESC, c.id DESC
                   LIMIT ? OFFSET ?")
                user-id root-topic-id (literal-pattern query) (inc page-size) (max 0 (long offset))]
               read-options)]
    {:query query :offset offset
     :rows (mapv chat-option (take page-size rows)) :more? (> (count rows) page-size)}))

(defn branch-options
  "Read immediate branch navigation with a fixed bound. History search reaches all other chats."
  [user-id root-topic-id chat-id]
  (if-not chat-id
    []
    (mapv chat-option
      (jdbc/execute! db/ds
        [(str chats-sql
           "WHERE c.user_id = ? AND c.root_topic_id = ? AND c.staged_delete_id IS NULL
              AND (c.id = ? OR c.id = (SELECT parent_chat_id FROM assistant_chats WHERE id = ? AND user_id = ?)
                   OR c.parent_chat_id = ?)
            ORDER BY (c.id = ?) DESC,
                     (c.id = (SELECT parent_chat_id FROM assistant_chats WHERE id = ? AND user_id = ?)) DESC,
                     activity_ms DESC, c.id DESC LIMIT ?")
         user-id root-topic-id chat-id chat-id user-id chat-id chat-id chat-id user-id page-size]
        read-options))))

(def ^:private timeline-sql
  "Every event of a chat's transcript as (section, position, kind, event_id).

   No position comes from a message id, because an id does not follow time in
   a chat that sync filled (plans/assistant-message-order.md). A row's
   position is 2 x its `ord`, and a checkpoint after a row is at 2 x ord + 1.
   The chat's own rows are section 2 and its fork event section 1. An
   ancestor at depth d is section -d, so the root comes first.

   Each ancestor line carries a cut: the message its rows end at, and the chat
   that holds it. A parent's cut is its child's fork message, unless the
   child's own cut lives above the child. Then the cut passes up unchanged and
   the child adds no rows, as for a fork at a row the parent inherited."
  "WITH RECURSIVE line AS (
     SELECT c.id, c.parent_chat_id, c.fork_message_id, fm.chat_id AS fork_chat_id,
            c.title, c.user_id, 0 AS depth,
            NULL::bigint AS cut_id, NULL::bigint AS cut_chat, true AS own
       FROM assistant_chats c LEFT JOIN assistant_messages fm ON fm.id = c.fork_message_id
      WHERE c.id = ? AND c.user_id = ? AND c.staged_delete_id IS NULL
     UNION ALL
     SELECT c.id, c.parent_chat_id, c.fork_message_id, fm.chat_id, c.title, c.user_id,
            line.depth + 1,
            CASE WHEN line.own OR line.cut_chat = line.id
                 THEN line.fork_message_id ELSE line.cut_id END,
            CASE WHEN line.own OR line.cut_chat = line.id
                 THEN line.fork_chat_id ELSE line.cut_chat END,
            false
       FROM assistant_chats c JOIN line ON c.id = line.parent_chat_id
       LEFT JOIN assistant_messages fm ON fm.id = c.fork_message_id
      WHERE c.user_id = line.user_id),
   events AS (
     SELECT CASE WHEN l.own THEN 2 ELSE -l.depth END AS section, m.ord::bigint * 2 AS position,
            0 AS kind, m.id AS event_id, m.id AS message_id, NULL::bigint AS checkpoint_id,
            NOT l.own AS inherited, NULL::text AS chat_title
       FROM assistant_messages m JOIN line l ON l.id = m.chat_id
       LEFT JOIN assistant_messages cut ON cut.id = l.cut_id
      WHERE l.own OR (l.cut_chat = l.id AND (m.ord, m.id) <= (cut.ord, cut.id))
     UNION ALL
     SELECT CASE WHEN cp.scope = 'inherited' THEN coalesce(-cl.depth, 0) ELSE 2 END,
            coalesce(cm.ord, 0)::bigint * 2 + 1, 1, cp.id,
            NULL::bigint, cp.id, false, NULL::text
       FROM assistant_checkpoints cp JOIN line l ON l.id = cp.chat_id AND l.own
       LEFT JOIN assistant_messages cm ON cm.id = cp.covered_through_message_id
       LEFT JOIN line cl ON cl.id = cm.chat_id
     UNION ALL
     SELECT 2, coalesce((SELECT m.ord FROM assistant_messages m
                          WHERE m.chat_id = cp.for_chat_id AND m.created_at <= cp.created_at
                          ORDER BY m.ord DESC, m.id DESC LIMIT 1), 0)::bigint * 2 + 1,
            1, cp.id, NULL::bigint, cp.id, false, src.title
       FROM assistant_checkpoints cp JOIN line l ON l.id = cp.for_chat_id AND l.own
       JOIN assistant_chats src ON src.id = cp.chat_id AND src.user_id = l.user_id
      WHERE cp.chat_id <> cp.for_chat_id
     UNION ALL
     SELECT 1, 0, 2, l.id, NULL::bigint, NULL::bigint, false, p.title
       FROM line l JOIN assistant_chats p ON p.id = l.parent_chat_id AND p.user_id = l.user_id
      WHERE l.own)
   SELECT * FROM events
    WHERE (?::bigint IS NULL OR (section, position, kind, event_id) < (?, ?, ?, ?))
    ORDER BY section DESC, position DESC, kind DESC, event_id DESC LIMIT ?")

(defn transcript-index
  "Read timeline identities without message bodies. Keep this projection on the server."
  [user-id chat-id]
  (if-not chat-id
    []
    (let [sql (subs timeline-sql 0 (.indexOf timeline-sql "   SELECT * FROM events"))]
      (jdbc/execute! db/ds
        [(str sql " SELECT * FROM events ORDER BY section, position, kind, event_id")
         chat-id user-id]
        read-options))))

(defn chat-index
  "Read owned chat metadata for the server-side tree projection."
  [user-id root-topic-id]
  (mapv chat-option
    (jdbc/execute! db/ds
      [(str chats-sql
         "WHERE c.user_id = ? AND c.root_topic_id = ? AND c.staged_delete_id IS NULL
          ORDER BY activity_ms DESC, c.id DESC")
       user-id root-topic-id] read-options)))

(defn transcript-page
  "Read at most 50 events. Cursor includes all tie breakers, including checkpoint identity."
  [user-id chat-id before]
  (let [[section position kind id] before
        candidates (if chat-id
                     (jdbc/execute! db/ds
                       [timeline-sql chat-id user-id section section position kind id (inc page-size)]
                       read-options)
                     [])
        events (vec (reverse (take page-size candidates)))
        cursor (some-> events first ((juxt :section :position :kind :event_id)))]
    {:events events :more? (> (count candidates) page-size) :cursor cursor}))

(defn message-rows
  "Read bodies only for the requested owned message IDs."
  [user-id ids]
  (if (seq ids)
    (jdbc/execute! db/ds
      ["SELECT m.id, m.chat_id, m.role, m.content, m.client_id,
               r.run_uuid, r.status, r.error_text, r.notice, r.retry_of_run_uuid,
               r.response_text
         FROM assistant_messages m JOIN assistant_chats c ON c.id = m.chat_id
         LEFT JOIN assistant_runs r ON r.assistant_message_id = m.id
        WHERE c.user_id = ? AND m.id = ANY(?)"
       user-id (long-array ids)] read-options)
    []))

(defn cited-evidence
  "Read cited evidence for a bounded set of answer messages, in the order of the
   answers in their chat. A fork's window holds answers of its ancestors too.
   Positions of two chats do not compare, so the rows of one chat are together.
   The chat id only makes the order of the chats stable."
  [user-id ids]
  (if (seq ids)
    (jdbc/execute! db/ds
      ["SELECT e.*, r.run_uuid FROM assistant_evidence e
         JOIN assistant_runs r ON r.id = e.run_id
         JOIN assistant_chats c ON c.id = r.chat_id
         JOIN assistant_messages m ON m.id = r.assistant_message_id
        WHERE c.user_id = ? AND r.assistant_message_id = ANY(?)
          AND strpos(r.response_text, e.citation_key) > 0
          AND r.response_text ~ (? || e.citation_key || ?)
        ORDER BY r.chat_id, m.ord, m.id, r.id, e.id"
       user-id (long-array ids)
       "\\[evidence:[^]]*(?<![A-Za-z0-9_-])" "(?![A-Za-z0-9_-])[^]]*\\]"]
      read-options)
    []))

(defn checkpoints
  "Read checkpoint bodies only for the bounded event page."
  [user-id ids]
  (if (seq ids)
    (jdbc/execute! db/ds
      ["SELECT cp.*, r.run_uuid FROM assistant_checkpoints cp
         JOIN assistant_runs r ON r.id = cp.run_id
         JOIN assistant_chats c ON c.id = cp.chat_id
        WHERE c.user_id = ? AND cp.id = ANY(?)"
       user-id (long-array ids)] read-options)
    []))

(def ^:private active-run-from-sql
  "The active run `r` of an owned chat. Params: user id, chat id. The active
   run is the one whose answer is last in the chat, because a run id does not
   follow time in a chat that sync filled. A compaction has no answer message,
   so the join is outer and a run with an answer comes first."
  "FROM assistant_runs r
     JOIN assistant_chats c ON c.id = r.chat_id
     LEFT JOIN assistant_messages m ON m.id = r.assistant_message_id
    WHERE c.user_id = ? AND c.id = ? AND c.staged_delete_id IS NULL
      AND r.status IN ('queued', 'streaming', 'stop-requested')
    ORDER BY m.ord DESC NULLS LAST, m.id DESC LIMIT 1")

(defn active-run-summary
  "Read active UI metadata without loading retained prompts or source snapshots."
  [user-id chat-id]
  (jdbc/execute-one! db/ds
    [(str "SELECT r.run_uuid, r.kind, r.status " active-run-from-sql) user-id chat-id]
    read-options))

(defn active-message-id
  "Read only the active answer ID on a stream publication."
  [user-id chat-id]
  (:assistant_message_id
    (jdbc/execute-one! db/ds
      [(str "SELECT r.assistant_message_id " active-run-from-sql) user-id chat-id]
      read-options)))

(defn latest-answer-message-id
  "Keep the newest answer available through its terminal transition. Newest
   is the answer's position in the chat: a run id does not follow time in a
   chat that sync filled."
  [user-id chat-id]
  (:assistant_message_id
    (jdbc/execute-one! db/ds
      ["SELECT r.assistant_message_id FROM assistant_runs r
         JOIN assistant_chats c ON c.id = r.chat_id
         JOIN assistant_messages m ON m.id = r.assistant_message_id
        WHERE c.user_id = ? AND c.id = ? AND c.staged_delete_id IS NULL
        ORDER BY m.ord DESC, m.id DESC LIMIT 1"
       user-id chat-id] read-options)))
