(ns freememo.sync-deletes
  "POST /api/sync/deletes: the deletes of a browser that the user can undo, and their undos
   (ticket 36 of the browser app). It is a part of Sync Protocol 1 beside the routes of
   `freememo.sync-server`.

   A grave (`/api/sync/graves`) is a final delete. A Local Install has an undo of its own, and
   it sends a grave only after its purge. A browser does not wait. It sends the delete at
   once, and this gives it to the delete of the Electric app. So the delete is in Action
   history there, the server counts the undo window, and the purge is the usual one.

   The request: {\"undos\": [item ...], \"deletes\": [item ...]}. The undos go first, and each list
   goes in its order. An item is {\"t\": table, \"id\": id, \"request\": name}, and only this delete and
   its undo have the name. With it, a request that comes again does nothing again, also when the
   user undid the delete meanwhile. An undo also has \"entry\", the `:entry` of the answer to its
   delete, when that answer came. The undo of a chat has no name.

   The answer: {:undos [answer ...] :deletes [answer ...] :after xid}. Each row that a delete or an
   undo wrote has a `usn` below `after`. So a download whose window ends at `after` or later has them all.

   | Answer to a delete               | Means                                                       |
   |----------------------------------|-------------------------------------------------------------|
   | `{:state deleted :entry id}`     | it is deleted, and `id` is its row of `undo_log`            |
   | `{:state undone}`                | the user undid this delete in another place                 |
   | `{:state absent}`                | the server does not have it, or a delete of more took it    |
   | `{:state refused :why text}`     | a card of an image or a score, which goes only with its group |

   | Answer to an undo                | Means                                                       |
   |----------------------------------|-------------------------------------------------------------|
   | `{:state undone}`                | the delete that it names is undone                          |
   | `{:state here}`                  | that delete did not arrive                                  |
   | `{:state gone :why text}`        | too late. With `:entry`, it waits for the purge             |
   | `{:state refused :why text}`     | it cannot come back now, and its delete stays               |

   `:entry` of an undo is the delete that hides a topic now."
  (:require [freememo.commands :as commands]
            [freememo.db :as db]
            [freememo.logging :as log]
            [freememo.sync-server :as server]
            [freememo.undo :as undo]
            [freememo.undo-window :as undo-window]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(defn- one [conn sql & params] (jdbc/execute-one! conn (into [sql] params) opts))

(def ^:private kinds
  "Each table that an item can name: the action and the entity type of its entry in `undo_log`, and what
   the audit calls it. `:row` reads the row, when it is of the user. `:deleted_by` is the delete that hides it."
  {"topics" {:action "delete-document" :entity "document" :audit :document
             :row "SELECT staged_delete_id AS deleted_by FROM topics WHERE id = ?
                     AND freememo_sync_owner('topics', jsonb_build_object('id', id)) = ?"}
   "flashcards" {:action "delete-card" :entity "flashcard" :audit :card
                 :row "SELECT NULL AS deleted_by, occlusion_group_id IS NOT NULL OR score_group_id IS NOT NULL AS grouped
                         FROM flashcards WHERE id = ? AND freememo_sync_owner('flashcards', jsonb_build_object('id', id)) = ?"}
   "topic_pins" {:action "remove-pin" :entity "pin" :audit :pin
                 :row "SELECT NULL AS deleted_by FROM topic_pins WHERE id = ?
                         AND freememo_sync_owner('topic_pins', jsonb_build_object('id', id)) = ?"}
   ;; A chat is not synced, so a browser deletes it with `freememo.browser-assistant`. Here is only its undo.
   "assistant_chats" {:action "delete-assistant-chat"
                      :row "SELECT staged_delete_id AS deleted_by FROM assistant_chats WHERE id = ? AND user_id = ?"}})

(defn- entry-of
  "The entry of `undo_log` that names only the item `id`, or nil: {:id :undone :live :parent_deleted}. One that the user
   did not undo comes first, and then the newest one. `:live` is
   true inside the undo window. `:parent_deleted` is for a card and a pin: whether the topic is in a deleted
   document, or nil when the topic is gone."
  [conn user-id action id]
  (one conn (str "SELECT u.id, u.undone_at IS NOT NULL AS undone, u.occurred_at > " undo-window/start-sql " AS live,
                    (SELECT t.staged_delete_id IS NOT NULL OR t.new_in_delete_id IS NOT NULL FROM topics t
                      WHERE t.id = COALESCE(u.snapshot->'cards'->0->>'topic_id', u.snapshot->0->>'topic_id')::bigint) AS parent_deleted
                  FROM undo_log u WHERE u.user_id = ? AND u.action_type = ? AND u.entity_refs = jsonb_build_array(?::bigint)
                  ORDER BY u.undone_at IS NOT NULL, u.occurred_at DESC, u.id DESC LIMIT 1") user-id action id))

(defn- named-entry
  "The entry of `undo_log` that the item names with \"request\" or \"entry\", or nil: {:id :undone}."
  [conn user-id action {:strs [id request entry]}]
  (one conn "SELECT id, undone_at IS NOT NULL AS undone FROM undo_log
              WHERE user_id = ? AND action_type = ? AND entity_refs = jsonb_build_array(?::bigint)
                AND (request_id = ?::text OR id = ?::bigint)
              ORDER BY id DESC LIMIT 1"
    user-id action id (when (string? request) request) (when (int? entry) entry)))

;; ── Deletes ────────────────────────────────────────────────────────

(defn- stage!
  "Delete the item on `tx`. Post: the id of its entry in `undo_log`, which has the name `request`."
  [tx user-id table id action request]
  (let [entry-id (case table
                   "topics" (:entry-id (db/stage-topics-for-deletion-tx! tx user-id [id]))
                   "flashcards" (:undo-id (db/delete-cards-with-undo-tx! tx user-id [id] action nil))
                   "topic_pins" (db/remove-pin-with-undo-tx! tx user-id id))]
    (when (string? request)
      (one tx "UPDATE undo_log SET request_id = ? WHERE id = ?" request entry-id))
    ;; An entry with a name does not count for the limit of the log, so the name comes first.
    (db/prune-undo-log! tx user-id)
    entry-id))

(defn- delete-item!
  "Post: the answer to the delete `item`, and `:new?` when this call deleted it."
  [user-id {:strs [t id request] :as item}]
  (let [{:keys [action row]} (get (dissoc kinds "assistant_chats") t)]
    (if-not (and action (int? id))
      {:state "absent"}
      (jdbc/with-transaction [tx db/ds]
        ;; Two requests of one browser can overlap, when it did not get the first answer.
        (db/lock-topic-tree! tx user-id)
        (let [{:keys [deleted_by grouped] :as here} (one tx row id user-id)
              named (named-entry tx user-id action item)
              entry (entry-of tx user-id action id)]
          (cond
            (:undone named) {:state "undone"}
            named {:state "deleted" :entry (:id named)}
            (and here (nil? deleted_by) grouped)
            {:state "refused" :why "Delete this card in the current FreeMemo app."}
            (and here (nil? deleted_by))
            {:state "deleted" :entry (stage! tx user-id t id action request) :new? true}
            ;; It is deleted already, and nothing else went with that delete.
            (and entry (not (:undone entry)) (or (nil? here) (= deleted_by (:id entry))))
            {:state "deleted" :entry (:id entry)}
            :else {:state "absent"}))))))

;; ── Undos ──────────────────────────────────────────────────────────

(defn- wait-for-deletes!
  "Wait for each delete that runs or waits now. A browser stops to wait for its delete after some
   time. An undo that did not see that delete would answer `here`, and then the delete would run."
  [user-id]
  (jdbc/with-transaction [tx db/ds] (db/lock-topic-tree! tx user-id)))

(defn- undo-item!
  "Post: the answer to the undo of the delete of `item`. `undo/undo-entry!` tells the views and the audit.
   Pre: `wait-for-deletes!`."
  [user-id {:strs [t id request entry] :as item}]
  (let [{:keys [action row]} (get kinds t)
        no (fn [state why deleted-by] (cond-> {:state state :why why} deleted-by (assoc :entry deleted-by)))
        purged "The server has already deleted it for good."]
    (if-not (and action (int? id))
      (no "gone" purged nil)
      (let [{:keys [deleted_by] :as here} (one db/ds row id user-id)
            named (named-entry db/ds user-id action item)
            {:keys [live undone parent_deleted] :as latest} (entry-of db/ds user-id action id)
            ;; The snapshot of a document names the topics of its own cards.
            card-or-pin? (contains? #{"flashcards" "topic_pins"} t)]
        (cond
          ;; Another delete can have the item since then, and it stays.
          (:undone named) {:state "undone"}
          ;; The browser knows an `entry` only when its delete arrived.
          (and here (nil? deleted_by)) {:state (if (or named entry (and latest (nil? request))) "undone" "here")}
          (or (nil? latest) undone) (no "gone" purged deleted_by)
          (not live) (no "gone" undo-window/ended deleted_by)
          (and card-or-pin? (nil? parent_deleted)) (no "gone" "Its topic is deleted for good." nil)
          (or (and card-or-pin? parent_deleted) (and deleted_by (not= deleted_by (:id latest)))) (no "refused" undo/in-deleted-document deleted_by)
          :else (let [{:keys [ok? error]} (undo/undo-entry! user-id (:id latest))]
                  (cond
                    ok? {:state "undone"}
                    (= undo-window/ended error) (no "gone" error deleted_by)
                    :else (no "refused" error deleted_by))))))))

;; ── The route ──────────────────────────────────────────────────────

(defn- transaction-id
  "A new transaction id. It is larger than the one of each transaction that wrote before this call."
  []
  (:x (one db/ds "SELECT pg_current_xact_id()::text::bigint AS x")))

(defn- tell-views! [user-id items answers]
  (doseq [[{:strs [t id]} {:keys [new?]}] (map vector items answers) :when new?]
    (log/audit! {:id ::deleted :user-id user-id :action :delete :entity (get-in kinds [t :audit]) :entity-id id}))
  (when-let [entities (seq (for [[{:strs [t]} {:keys [new?]}] (map vector items answers) :when new?] (get-in kinds [t :entity])))]
    (commands/bump-channels! user-id
      (reduce into #{:undo-mutations :queue-mutations} (map commands/entity-views entities)))))

(defn deletes-handler
  "Undo and make the deletes of a browser, as the namespace says."
  [request]
  (server/with-access request :graves
    (fn [{:keys [user-id]} body _]
      (let [items #(let [items (get body %)] (if (sequential? items) (vec items) []))
            _ (when (seq (items "undos")) (wait-for-deletes! user-id))
            undos (mapv #(undo-item! user-id %) (items "undos"))
            deletes (mapv #(delete-item! user-id %) (items "deletes"))]
        (tell-views! user-id (items "deletes") deletes)
        (server/json-response 200 {:undos undos
                                   :deletes (mapv #(dissoc % :new?) deletes)
                                   :after (transaction-id)})))))
