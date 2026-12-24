(ns freememo.sync-e2e
  "One desktop and one real server, for the end-to-end sync tests.

   Opt-in, with the setup of `sync-crash-test`: a server JVM on
   SYNC_E2E_ORIGIN over SERVER_DB_NAME, and this JVM as a desktop
   (FREEMEMO_PEER=desktop) on a fresh DB_NAME. A suite that uses this needs a
   JVM and a database of its own, and `e2e?` is false in any other run."
  (:require [clojure.test :refer [is]]
            [freememo.db :as db]
            [freememo.desktop-auth :as auth]
            [freememo.desktop-link :as link]
            [freememo.peer :as peer]
            [freememo.staged-delete :as staged-delete]
            [freememo.sync-client :as client]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(def opts {:builder-fn rs/as-unqualified-lower-maps})
(def origin (System/getenv "SYNC_E2E_ORIGIN"))

(def server-ds
  (delay (jdbc/get-datasource {:dbtype "postgresql" :host (or (System/getenv "DB_HOST") "localhost")
                               :port (parse-long (or (System/getenv "DB_PORT") "5432"))
                               :dbname (System/getenv "SERVER_DB_NAME")
                               :user "cardmaker" :password (or (System/getenv "DB_PASSWORD") "dev")})))

(defn one [ds sql & ps] (jdbc/execute-one! ds (into [sql] ps) opts))
(defn all [ds sql & ps] (jdbc/execute! ds (into [sql] ps) opts))

(def desktop-user
  "The account of this desktop. One desktop holds one account, so the tests
   share it, and each test makes its own documents."
  (delay
    (let [s @server-ds
          u (:id (one s "INSERT INTO users (username) VALUES (?) RETURNING id" (str "e2e-" (System/nanoTime))))
          token (str "e2e-token-" u)
          tok (:id (one s "INSERT INTO desktop_tokens (user_id, token_hash) VALUES (?, ?) RETURNING id"
                     u (auth/sha256-hex token)))
          block (auth/allocate-block! s u tok)]
      (one s "INSERT INTO desktop_accounts (user_id, scm) VALUES (?, md5(random()::text)) RETURNING user_id" u)
      (db/setup-schema)
      (one db/ds "INSERT INTO users (id, username) VALUES (?, 'e2e') RETURNING id" u)
      (one db/ds "INSERT INTO sync_state (singleton, user_id, server_origin) VALUES (true, ?, ?) RETURNING user_id" u origin)
      (one db/ds "INSERT INTO local_id_blocks VALUES (?, ?, ?) RETURNING block_start" (:start block) (:end block) (:start block))
      (link/configure! {:origin origin :token token :user-id u})
      ;; The first sync needs an empty desktop.
      (client/sync-now!)
      u)))

(defn e2e? [] (and origin (peer/desktop?)))

(defn topic! [parent title]
  (:topics/id (db/create-topic! {:user-id @desktop-user :parent-id parent :title title})))

(defn card!
  "A card in `topic` with one earlier version."
  [topic question]
  (let [root (db/get-root-topic-id topic)
        id (:id (one db/ds "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                            VALUES (?, ?, ?, 'a', 'basic') RETURNING id" topic root question))]
    (one db/ds "INSERT INTO card_versions (root_topic_id, scope_type, scope_id, kind, question, answer)
                VALUES (?, 'card', ?, 'basic', ?, 'a') RETURNING id" root id (str "old " question))
    id))

(defn synced-library!
  "Document A with topic B, and B with topic G, each with one card, on both peers."
  []
  (let [a (topic! nil "A") b (topic! a "B") g (topic! b "G")
        ids {:a a :b b :g g :in-a (card! a "in A") :in-b (card! b "in B") :in-g (card! g "in G")}]
    (is (= :idle (:state (client/sync-now!))) "the library is on both peers")
    ids))

(defn two-documents!
  "`synced-library!`, and document O with the child topic C, each with one card."
  []
  (let [o (topic! nil "O") c (topic! o "C")]
    (into {:o o :c c :in-o (card! o "in O") :in-c (card! c "in C")} (synced-library!))))

(defn delete!
  "Delete a topic as the user does. Returns the undo entry. The purge comes when the undo window ends."
  [topic]
  (:entry-id (staged-delete/stage-deletion! @desktop-user topic true)))

(defn purge!
  "Let the undo window of each delete pass, and run the purge."
  []
  (jdbc/execute! db/ds ["UPDATE undo_log SET occurred_at = now() - interval '25 hours'
                         WHERE action_type = 'delete-document'"])
  (db/purge-staged-documents!))

(defn delete-for-good!
  "Delete a topic as the user does, and let the undo window pass."
  [topic]
  (delete! topic)
  (purge!))

(defn on-the-web
  "Run `(f)` on the database of the server, as the web app does."
  [f]
  (with-redefs [db/ds @server-ds] (f)))

(defn sync! []
  (let [status (client/sync-now!)]
    (is (= :idle (:state status)) (str "the sync completes: " (:error status)))
    (is (not (:full-sync-required status)) "both peers hold the same rows")))

(defn take-conflicts!
  "The open rows of the conflict report, and clear it for the next test."
  []
  (let [rows (all db/ds "SELECT table_name, row_key->>'id' AS id FROM sync_conflicts
                         WHERE resolved_at IS NULL ORDER BY 1, 2")]
    (jdbc/execute! db/ds ["DELETE FROM sync_conflicts"])
    (mapv (juxt :table_name (comp parse-long :id)) rows)))

(defn on-both
  "What `f` reads on the desktop, when the server reads the same. Otherwise both."
  [f]
  (let [desktop (f db/ds) server (f @server-ds)]
    (if (= desktop server) desktop {:desktop desktop :server server})))

(defn tree [& ids]
  (on-both (fn [ds] (into {} (map (juxt :id :parent_id))
                      (all ds "SELECT id, parent_id FROM topics WHERE id = ANY(?)" (long-array ids))))))

(defn roots [& ids]
  (on-both (fn [ds] (into {} (map (juxt :id :root_topic_id))
                      (all ds "SELECT id, root_topic_id FROM flashcards WHERE id = ANY(?)" (long-array ids))))))

(defn version-roots [& ids]
  (on-both (fn [ds] (into {} (map (juxt :scope_id :root_topic_id))
                      (all ds "SELECT scope_id, root_topic_id FROM card_versions
                               WHERE scope_type = 'card' AND scope_id = ANY(?)" (long-array ids))))))

(defn shown
  "The topics of `ids` that the peer of `ds` shows: they are there, and not deleted."
  [ds & ids]
  (into #{} (map :id)
    (all ds "SELECT id FROM topics WHERE id = ANY(?) AND staged_delete_id IS NULL" (long-array ids))))

(defn file!
  "A PDF of 4 bytes on `topic`, on this desktop. The next sync sends it."
  [topic]
  (jdbc/execute! db/ds ["INSERT INTO topic_files (topic_id, mime_type, file_size, file_data)
                         VALUES (?, 'application/pdf', 4, ?)" topic (.getBytes "%PDF")]))

(defn used-bytes
  "What the storage counter of the account has on the peer of `ds`."
  [ds]
  (:usage_bytes (one ds "SELECT usage_bytes FROM users WHERE id = ?" @desktop-user)))

(defn grouped-cards!
  "In `topic`, on this desktop: an occlusion group of two cards with one earlier version, a
   score group of one card, and an overlapping card. Returns the ids of the cards."
  [topic]
  (let [root (db/get-root-topic-id topic)
        media (fn [kind mime]
                (:id (one db/ds "INSERT INTO media (user_id, kind, sha256, mime_type, byte_size, bytes)
                                 VALUES (?, ?, ?, ?, 1, '\\x00') RETURNING id"
                       @desktop-user kind (format "%064x" (System/nanoTime)) mime)))
        occlusion (db/insert-occlusion-group!
                    {:topic-id topic :root-topic-id root :image-media-id (media "image" "image/png") :mode "hide-all"
                     :geometry {:width 10 :height 10 :rects [{:x 1 :y 1 :w 2 :h 2} {:x 5 :y 5 :w 2 :h 2}]}
                     :io-fields {:header "the header"}})
        score (db/insert-score-group!
                {:topic-id topic :root-topic-id root :start-ms 0 :end-ms 100 :clip-media-id (media "audio" "audio/mpeg")
                 :geometry {:pages []} :directions ["audio-front"]})
        overlapping (:id (one db/ds "INSERT INTO flashcards (topic_id, root_topic_id, kind, cloze, overlapping)
                                     VALUES (?, ?, 'overlapping', '{{c1::a}}', '{\"items\": [\"a\", \"b\"]}') RETURNING id"
                            topic root))]
    (one db/ds "INSERT INTO card_versions (root_topic_id, scope_type, scope_id, kind)
                VALUES (?, 'occlusion_group', ?, 'occlusion') RETURNING id" root (:group-id occlusion))
    (-> (:ids occlusion) (into (:ids score)) (conj overlapping))))

(defn grouped-cards
  "What `on-both` compares for `cards`: each card with its group and its place, and the
   documents that the versions of their occlusion groups name."
  [cards]
  (on-both (fn [ds]
             {:cards (into {} (map (juxt :id #(dissoc % :id)))
                       (all ds "SELECT f.id, f.kind, f.root_topic_id, f.mask_ordinal, f.score_direction, f.cloze,
                                       f.io_fields::text, f.overlapping::text, o.anki_key AS occlusion, s.anki_key AS score
                                FROM flashcards f LEFT JOIN occlusion_groups o ON o.id = f.occlusion_group_id
                                LEFT JOIN score_groups s ON s.id = f.score_group_id
                                WHERE f.id = ANY(?)" (long-array cards)))
              :version-roots (mapv :root_topic_id
                               (all ds "SELECT DISTINCT v.root_topic_id FROM card_versions v
                                        JOIN flashcards f ON f.occlusion_group_id = v.scope_id
                                        WHERE v.scope_type = 'occlusion_group' AND f.id = ANY(?)" (long-array cards)))})))

(defn moved-to
  "`grouped`, an answer of `grouped-cards`, after its cards moved to document `root`."
  [grouped root]
  (-> grouped
    (update :cards update-vals #(assoc % :root_topic_id root))
    (assoc :version-roots [root])))

(defn is-kept!
  "B is in `place` with G, their cards and the history of those cards, on both peers. A is gone."
  [{:keys [a b g in-a in-b in-g]} place]
  (let [root (or place b)]
    (is (= {b place g b} (tree a b g)))
    (is (= {in-b root in-g root} (roots in-a in-b in-g)))
    (is (= {in-b root in-g root} (version-roots in-a in-b in-g)))))
