(ns freememo.sync-apply-test
  "plans/electron-local-db-sync.md 2.4, 2.9: one fixture per class, with a
   two-device conflict and the expected winner, plus the apply's refusals.

   The server side runs on `db/ds`, which must carry the server schema. The
   desktop side runs on a second database, DESKTOP_DB_NAME (default
   fm_desktop), set up with FREEMEMO_PEER=desktop. Tests skip what is down."
  (:require [clojure.test :refer [deftest is testing]]
            [cheshire.core :as json]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.db :as db]
            [freememo.staged-delete :as staged-delete]
            [freememo.statement-limit :refer [limited with-statement-limit]]
            [freememo.sync-apply :as apply]
            [freememo.sync-schema :as schema]
            [freememo.undo :as undo]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT freememo_sync_peer()"]) true (catch Exception _ false)))

(defn- one [conn sql & params] (jdbc/execute-one! conn (into [sql] params) opts))

(defn- xmin [] (:x (one db/ds "SELECT pg_snapshot_xmin(pg_current_snapshot())::text::bigint AS x")))

(defn- account!
  "A user with a token and one id block. Returns {:user :block-start}."
  []
  (let [u (:id (one db/ds "INSERT INTO users (username) VALUES (?) RETURNING id" (str "sync-apply-" (System/nanoTime))))
        tok (:id (one db/ds "INSERT INTO desktop_tokens (user_id, token_hash) VALUES (?, ?) RETURNING id"
                   u (str "h" (System/nanoTime))))
        n (:n (one db/ds "SELECT nextval('id_block_seq') AS n"))
        start (+ schema/client-id-floor (* n schema/block-size))]
    (jdbc/execute! db/ds ["INSERT INTO id_blocks (block_start, block_end, user_id, token_id) VALUES (?, ?, ?, ?)"
                          start (+ start schema/block-size) u tok])
    {:user u :block-start start}))

(defn- topic! [u & {:keys [parent title content] :or {title "T" content "<p>c</p>"}}]
  (:id (one db/ds "INSERT INTO topics (user_id, parent_id, title, content) VALUES (?, ?, ?, ?) RETURNING id"
         u parent title content)))

(defn- card! [topic-id question]
  (:id (one db/ds "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                   VALUES (?, ?, ?, 'a', 'basic') RETURNING id" topic-id topic-id question)))

(defn- wire [table key-map]
  (apply/read-row db/ds table key-map))

(defn- one-byte-file []
  (doto (java.io.File/createTempFile "blob" ".bin") (.deleteOnExit) (spit "x")))

(defn- upload! [u base rows & {:keys [deleting]}]
  (apply/with-apply-tx db/ds
    #(apply/apply-rows! % {:peer :server :user-id u :base-usn base :graves-to base :deleting deleting
                           :blob-file (fn [row _] (when (seq (get row "b")) (one-byte-file)))}
       rows)))

(defn- sha64 [] (format "%064x" (System/nanoTime)))

(defn- at [^long ms-from-now]
  (str (.plus (java.time.OffsetDateTime/now java.time.ZoneOffset/UTC) (java.time.Duration/ofMillis ms-from-now))))

;; ── Class 2 (6.1) ──────────────────────────────────────────────────

(deftest class-2-concurrent-edit-newer-wins-and-the-loser-is-history
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u)
          c (card! t "original")
          base (xmin)
          _ (jdbc/execute! db/ds ["UPDATE flashcards SET question = 'web edit' WHERE id = ?" c])
          stale (-> (wire :flashcards {"id" c}) (assoc-in ["r" "question"] "desktop edit"))]
      (testing "the desktop edit is newer: it wins, the web edit goes to history"
        (let [result (upload! u base [(assoc-in stale ["r" "mtime"] (at 60000))])]
          (is (= "desktop edit" (:question (one db/ds "SELECT question FROM flashcards WHERE id = ?" c))))
          (is (= ["web edit"] (mapv :question (jdbc/execute! db/ds ["SELECT question FROM card_versions
                                                                     WHERE scope_type = 'card' AND scope_id = ?" c] opts))))
          (is (contains? (:corrections result) [:flashcards {"id" c}]))))
      (testing "an older concurrent desktop edit loses, and is the history row"
        (let [base2 (xmin)
              _ (jdbc/execute! db/ds ["UPDATE flashcards SET question = 'web again' WHERE id = ?" c])
              result (upload! u base2 [(-> stale (assoc-in ["r" "question"] "old desktop")
                                         (assoc-in ["r" "mtime"] (at -60000)))])]
          (is (= "web again" (:question (one db/ds "SELECT question FROM flashcards WHERE id = ?" c))))
          (is (some #{"old desktop"} (map :question (jdbc/execute! db/ds ["SELECT question FROM card_versions
                                                                           WHERE scope_id = ?" c] opts))))
          (is (contains? (:corrections result) [:flashcards {"id" c}])))))))

(deftest class-2-a-sequential-edit-wins-over-a-slow-clock
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u :title "before")
          base (inc (xmin))
          row (-> (wire :topics {"id" t}) (assoc-in ["r" "title"] "after")
                (assoc-in ["r" "mtime"] "2000-01-01T00:00:00Z"))]
      (upload! u (+ base 1000000) [row])
      (is (= "after" (:title (one db/ds "SELECT title FROM topics WHERE id = ?" t)))
        "the desktop had seen the stored row, so its edit wins whatever its clock says"))))

(deftest class-2-a-partial-payload-keeps-other-columns
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u :title "keep" :content "<p>keep</p>")
          row (-> (wire :topics {"id" t}) (update "r" select-keys ["id" "user_id" "title" "mtime" "usn"])
                (assoc-in ["r" "title"] "renamed"))]
      (upload! u (+ (xmin) 1000000) [row])
      (is (= {:title "renamed" :content "<p>keep</p>"}
             (one db/ds "SELECT title, content FROM topics WHERE id = ?" t)) "2.4.3"))))

;; ── Class 1 ────────────────────────────────────────────────────────

(deftest class-1-an-existing-key-is-never-overwritten
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u)
          rep (:id (one db/ds "INSERT INTO topic_repetitions (topic_id, user_id, event_type, interval_days_before)
                               VALUES (?, ?, 'advance', 1) RETURNING id" t u))
          row (-> (wire :topic_repetitions {"id" rep}) (assoc-in ["r" "event_type"] "touch")
                (assoc-in ["r" "mtime"] (at 60000)))]
      (upload! u (+ (xmin) 1000000) [row])
      (is (= "advance" (:event_type (one db/ds "SELECT event_type FROM topic_repetitions WHERE id = ?" rep)))))))

(deftest a-version-follows-its-card-to-another-document
  (when (db-up?)
    (let [{u :user} (account!)
          old (topic! u) new (topic! u)
          c (card! old "q")
          v (:id (one db/ds "INSERT INTO card_versions (root_topic_id, scope_type, scope_id, kind, question)
                             VALUES (?, 'card', ?, 'basic', 'first text') RETURNING id" old c))
          moved-card (-> (wire :flashcards {"id" c})
                       (update "r" assoc "topic_id" new "root_topic_id" new "mtime" (at 60000)))
          moved (-> (wire :card_versions {"id" v})
                  (update "r" assoc "root_topic_id" new "question" "rewritten" "mtime" (at 60000)))]
      (upload! u (+ (xmin) 1000000) [moved-card moved])
      (is (= {:root_topic_id new :question "first text"}
             (one db/ds "SELECT root_topic_id, question FROM card_versions WHERE id = ?" v))
        "only its document changes"))))

(deftest a-lost-edit-goes-to-the-document-that-the-card-is-in
  (when (db-up?)
    (let [{u :user} (account!)
          old (topic! u) new (topic! u)
          c (card! old "original")
          base (xmin)
          _ (jdbc/execute! db/ds ["UPDATE flashcards SET question = 'web edit' WHERE id = ?" c])
          moved (-> (wire :flashcards {"id" c})
                  (update "r" assoc "topic_id" new "root_topic_id" new "question" "desktop edit" "mtime" (at 60000)))]
      (upload! u base [moved])
      (is (= {:root_topic_id new :question "web edit"}
             (one db/ds "SELECT root_topic_id, question FROM card_versions WHERE scope_id = ?" c))
        "so it stays when the old document goes"))))

(deftest a-lost-edit-that-comes-twice-is-in-the-history-once
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u) c (card! t "original")
          base (xmin)
          older (mapv #(assoc-in % ["r" "mtime"] (at -60000))
                  [(assoc-in (wire :topics {"id" t}) ["r" "content"] "desktop edit")
                   (assoc-in (wire :flashcards {"id" c}) ["r" "question"] "desktop edit")])]
      (jdbc/execute! db/ds ["UPDATE topics SET content = 'web edit' WHERE id = ?" t])
      (jdbc/execute! db/ds ["UPDATE flashcards SET question = 'web edit' WHERE id = ?" c])
      (dotimes [_ 2] (upload! u base older))
      (is (= [["desktop edit"] ["desktop edit"]]
             [(mapv :content (jdbc/execute! db/ds ["SELECT content FROM topic_versions WHERE topic_id = ?" t] opts))
              (mapv :question (jdbc/execute! db/ds ["SELECT question FROM card_versions WHERE scope_id = ?" c] opts))])))))

(deftest a-card-follows-its-topic-when-the-move-lost-the-merge
  (when (db-up?)
    (let [{u :user} (account!)
          old (topic! u) t (topic! u :parent old)
          c (:id (one db/ds "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                             VALUES (?, ?, 'q', 'a', 'basic') RETURNING id" t old))
          base (xmin)
          moved-topic (-> (wire :topics {"id" t}) (update "r" assoc "parent_id" nil "mtime" (at -60000)))
          moved-card (-> (wire :flashcards {"id" c}) (update "r" assoc "root_topic_id" t "mtime" (at 60000)))]
      (jdbc/execute! db/ds ["UPDATE topics SET content = 'web edit' WHERE id = ?" t])
      (upload! u base [moved-topic])
      (let [result (upload! u base [moved-card])]
        (is (= old (:root_topic_id (one db/ds "SELECT root_topic_id FROM flashcards WHERE id = ?" c))))
        (is (contains? (:corrections result) [:flashcards {"id" c}]) "and the sender hears of it")))))

(deftest a-version-follows-its-card-when-the-move-lost-the-merge
  ;; The desktop moved T to the top level, and the server keeps it in OLD. So the version
  ;; names T. It would go with T, and nothing repairs it later.
  (when (db-up?)
    (let [{u :user} (account!)
          old (topic! u) t (topic! u :parent old)
          image (:id (one db/ds "INSERT INTO media (user_id, kind, sha256, mime_type, byte_size, bytes)
                                 VALUES (?, 'image', ?, 'image/png', 1, '\\x00') RETURNING id" u (sha64)))
          group (:id (one db/ds "INSERT INTO occlusion_groups (anki_key, image_media_id, mode, geometry)
                                 VALUES (?, ?, 'hide-all', '[]'::jsonb) RETURNING id" (str (random-uuid)) image))
          card! (fn [root group]
                  (:id (one db/ds "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind, occlusion_group_id)
                                   VALUES (?, ?, ?, 'a', 'basic', ?) RETURNING id" t root (str (random-uuid)) group)))
          version! (fn [scope id]
                     (:id (one db/ds "INSERT INTO card_versions (root_topic_id, scope_type, scope_id, kind, question)
                                      VALUES (?, ?, ?, 'basic', 'first text') RETURNING id" t scope id)))
          of-card (version! "card" (card! old nil))
          _ (card! old group)
          of-group (version! "occlusion_group" group)
          of-a-card-with-no-document (version! "card" (card! nil nil))
          rows (mapv #(wire :card_versions {"id" %}) [of-card of-group of-a-card-with-no-document])
          result (upload! u (+ (xmin) 1000000) rows)]
      (is (= [] (:rejected result)))
      (is (= {of-card old of-group old of-a-card-with-no-document t}
             (into {} (map (juxt :id :root_topic_id))
               (jdbc/execute! db/ds ["SELECT id, root_topic_id FROM card_versions WHERE id = ANY(?)"
                                     (long-array [of-card of-group of-a-card-with-no-document])] opts))))
      (is (= #{[:card_versions {"id" of-card}] [:card_versions {"id" of-group}]} (:corrections result))
        "and the sender hears of it"))))

;; ── The early upload (2.3, step 2) ─────────────────────────────────

(deftest an-early-upload-carries-the-place-of-a-row-and-nothing-else
  (when (db-up?)
    (let [{u :user start :block-start} (account!)
          ;; The client has seen none of these rows, as after an edit on the web.
          base (xmin)
          old (topic! u) moved (topic! u :parent old) stays (topic! u)
          c (card! old "original")
          place (fn [id] (one db/ds "SELECT parent_id, content, mtime FROM topics WHERE id = ?" id))
          send! (fn [deleting]
                  (upload! u base
                    [(-> (wire :topics {"id" moved})
                       (update "r" assoc "parent_id" nil "content" "desktop edit" "mtime" (at -60000)))
                     (-> (wire :topics {"id" stays})
                       (update "r" assoc "parent_id" old "content" "desktop edit" "mtime" (at -60000)))
                     (-> (wire :flashcards {"id" c})
                       (update "r" assoc "topic_id" moved "root_topic_id" moved "question" "desktop edit"
                         "mtime" (at -60000)))
                     {"t" "flashcards" "k" {"id" (+ start 7)}
                      "r" {"id" (+ start 7) "topic_id" moved "root_topic_id" moved "question" "new" "kind" "basic"
                           "mtime" (at 0) "usn" -1}}]
                    :deleting deleting))
          before (place moved)]
      (testing "an older move loses, as any older write"
        (send! #{(+ start 9)})
        (is (= before (place moved))))
      (testing "but it wins when the client deletes the old place"
        (is (= [] (:rejected (send! #{old}))))
        (is (= (assoc before :parent_id nil) (place moved)) "the text and its time stay")
        (is (= {:topic_id moved :root_topic_id moved :question "original"}
               (one db/ds "SELECT topic_id, root_topic_id, question FROM flashcards WHERE id = ?" c)))
        (is (nil? (:parent_id (place stays))) "a row in another place stays there"))
      (is (nil? (one db/ds "SELECT id FROM flashcards WHERE id = ?" (+ start 7))) "a new card waits for the ordinary upload")
      (is (nil? (one db/ds "SELECT id FROM card_versions WHERE scope_id = ?" c)) "nothing was lost, so the history is empty"))))

(deftest an-early-upload-does-not-make-the-next-one-lose
  (when (db-up?)
    (let [{u :user} (account!)
          old (topic! u) moved (topic! u :parent old)
          base (xmin)
          ;; The client has seen the row, and its clock runs behind.
          row (-> (wire :topics {"id" moved})
                (update "r" assoc "parent_id" nil "content" "desktop edit" "mtime" (at -60000)))]
      (upload! u base [row] :deleting #{old})
      (upload! u base [row])
      (is (= {:parent_id nil :content "desktop edit"}
             (one db/ds "SELECT parent_id, content FROM topics WHERE id = ?" moved)))
      (is (nil? (one db/ds "SELECT id FROM topic_versions WHERE topic_id = ?" moved))
        "nobody else wrote the row, so nothing was lost"))))

(deftest an-early-upload-gives-a-new-document-its-owner
  (when (db-up?)
    (let [{u :user} (account!)
          base (xmin)
          old (topic! u) moved (topic! u :parent old)
          row (-> (wire :topics {"id" moved}) (update "r" assoc "parent_id" nil "mtime" (at -60000)))]
      (jdbc/execute! db/ds ["UPDATE topics SET user_id = NULL WHERE id = ?" moved])
      (upload! u base [row] :deleting #{old})
      (is (= {:parent_id nil :user_id u} (one db/ds "SELECT parent_id, user_id FROM topics WHERE id = ?" moved))))))

(deftest a-delete-keeps-the-cards-and-versions-of-a-topic-that-moved-out
  (when (db-up?)
    (let [{u :user} (account!)
          old (topic! u) a (topic! u) b (topic! u) c (topic! u)
          media (:id (one db/ds "INSERT INTO media (user_id, kind, sha256, mime_type, byte_size, bytes)
                                 VALUES (?, 'image', ?, 'image/png', 1, ?) RETURNING id" u (sha64) (.getBytes "x")))
          group (:id (one db/ds "INSERT INTO occlusion_groups (anki_key, image_media_id, mode, geometry)
                                 VALUES (?, ?, 'hide-all', '[]') RETURNING id" (sha64) media))
          version! (fn [scope id]
                     (:id (one db/ds "INSERT INTO card_versions (root_topic_id, scope_type, scope_id, kind, question)
                                      VALUES (?, ?, ?, 'basic', 'before') RETURNING id" old scope id)))
          roots (fn [table ids]
                  (into {} (map (juxt :id :root_topic_id))
                    (jdbc/execute! db/ds [(str "SELECT id, root_topic_id FROM " table " WHERE id = ANY(?)")
                                          (long-array ids)] opts)))
          ;; Each row below names the old document. Only the last card is still in it.
          in-a (card! a "the card names the old document")
          in-b (card! b "only its version does")
          in-c (card! c "only the version of its group does")
          in-old (card! old "in the old document")
          _ (one db/ds "UPDATE flashcards SET root_topic_id = ? WHERE id = ? RETURNING id" old in-a)
          _ (one db/ds "UPDATE flashcards SET occlusion_group_id = ? WHERE id = ? RETURNING id" group in-c)
          [of-a of-b of-c :as versions]
          [(version! "card" in-a) (version! "card" in-b) (version! "occlusion_group" group) (version! "card" in-old)]]
      (apply/with-apply-tx db/ds
        #(apply/apply-graves! % {:peer :server :user-id u} [{"t" "topics" "k" {"id" old}}]))
      (is (= {in-a a in-b b in-c c} (roots "flashcards" [in-a in-b in-c in-old])))
      (is (= {of-a a of-b b of-c c} (roots "card_versions" versions))))))

;; ── A topic that moved out of a deleted document (ticket 10) ───────

(defn- mark-of [topic] (:staged_delete_id (one db/ds "SELECT staged_delete_id FROM topics WHERE id = ?" topic)))

(deftest an-upload-that-takes-a-topic-out-of-a-deleted-document-returns-all-its-rows
  ;; The next download of the sender leaves out what its own upload wrote.
  (when (db-up?)
    (let [{u :user} (account!)
          a (topic! u) b (topic! u :parent a) g (topic! u :parent b)
          image (:id (one db/ds "INSERT INTO media (user_id, kind, sha256, mime_type, byte_size, bytes)
                                 VALUES (?, 'image', ?, 'image/png', 1, '\\x00') RETURNING id" u (sha64)))
          group (:id (one db/ds "INSERT INTO occlusion_groups (anki_key, image_media_id, mode, geometry)
                                 VALUES (?, ?, 'hide-all', '[]'::jsonb) RETURNING id" (str (random-uuid)) image))
          card! (fn [topic group]
                  (:id (one db/ds "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind, occlusion_group_id)
                                   VALUES (?, ?, ?, 'a', 'basic', ?) RETURNING id" topic a (str (random-uuid)) group)))
          version! (fn [scope id]
                     (:id (one db/ds "INSERT INTO card_versions (root_topic_id, scope_type, scope_id, kind, question)
                                      VALUES (?, ?, ?, 'basic', 'before') RETURNING id" a scope id)))
          in-a (card! a nil) in-b (card! b nil) in-g (card! g group)
          _ (version! "card" in-a)
          of-b (version! "card" in-b) of-group (version! "occlusion_group" group)
          moved (-> (wire :topics {"id" b}) (update "r" assoc "parent_id" nil "mtime" (at 60000)))
          base (xmin)
          _ (staged-delete/stage-deletion! u a true)
          result (upload! u base [moved])]
      (is (= [] (:rejected result)))
      (is (= #{[:topics {"id" b}] [:topics {"id" g}] [:flashcards {"id" in-b}] [:flashcards {"id" in-g}]
               [:occlusion_groups {"id" group}] [:card_versions {"id" of-b}] [:card_versions {"id" of-group}]}
             (:corrections result)))
      (is (every? some? (for [[table k] (:corrections result)] (wire table k))) "and each of them is here")
      (is (= [nil nil] (map mark-of [b g])))
      (is (some? (mark-of a)))
      (is (nil? (wire :flashcards {"id" in-a})) "a card that stays in the deleted document does not come back"))))

(defn- graves! [u graves]
  (apply/with-apply-tx db/ds #(apply/apply-graves! % {:peer :server :user-id u} graves)))

(deftest what-the-sender-deleted-does-not-come-back-with-a-moved-topic
  ;; The delete of A already removed these cards here, so the graves find no row.
  (when (db-up?)
    (doseq [undo? [false true]]
      (testing (if undo? "the undo brings back the document as it was here" "the upload takes the topic out")
        (let [{u :user} (account!)
              a (topic! u) b (topic! u :parent a)
              image (:id (one db/ds "INSERT INTO media (user_id, kind, sha256, mime_type, byte_size, bytes)
                                     VALUES (?, 'image', ?, 'image/png', 1, '\\x00') RETURNING id" u (sha64)))
              group (:id (one db/ds "INSERT INTO occlusion_groups (anki_key, image_media_id, mode, geometry)
                                     VALUES (?, ?, 'hide-all', '[]'::jsonb) RETURNING id" (str (random-uuid)) image))
              stays (card! b "stays") deleted (card! b "deleted") grouped (card! b "its group is deleted")
              _ (one db/ds "UPDATE flashcards SET occlusion_group_id = ? WHERE id = ? RETURNING id" group grouped)
              moved (-> (wire :topics {"id" b}) (update "r" assoc "parent_id" nil "mtime" (at 60000)))
              base (xmin)
              {:keys [entry-id]} (staged-delete/stage-deletion! u a true)
              here #(mapv :id (jdbc/execute! db/ds ["SELECT id FROM flashcards WHERE topic_id = ? ORDER BY id" b] opts))]
          (graves! u [{"t" "flashcards" "k" {"id" deleted}} {"t" "occlusion_groups" "k" {"id" group}}])
          (when-not undo?
            (is (= [] (:rejected (upload! u base [moved]))))
            (is (nil? (mark-of b)))
            (is (= [stays] (here))))
          (is (= {:ok? true :success true :over-quota? false} (undo/undo-entry! u entry-id)))
          ;; With the undo, the user says that the delete here did not happen.
          (is (= (if undo? [stays deleted] [stays]) (here))))))))

(deftest an-upload-does-not-take-out-a-topic-of-another-account
  (when (db-up?)
    (let [{u :user} (account!) {other :user} (account!)
          a (topic! other) b (topic! other :parent a)
          row (-> (wire :topics {"id" b}) (update "r" assoc "parent_id" nil "mtime" (at 60000)))]
      (staged-delete/stage-deletion! other a true)
      (one db/ds "UPDATE topics SET parent_id = NULL WHERE id = ? RETURNING id" b)
      (is (= 1 (count (:rejected (upload! u (xmin) [row])))))
      (is (some? (mark-of b))))))

(deftest a-restored-text-replaces-the-text-of-the-card-that-is-here
  (when (db-up?)
    (let [{u :user} (account!)
          c (card! (topic! u) "here")
          _ (one db/ds "UPDATE flashcards SET io_fields = '{\"header\": \"h\"}' WHERE id = ? RETURNING id" c)
          replace! (fn [r] (jdbc/with-transaction [tx db/ds] (apply/replace-card-text! tx r)))
          card #(one db/ds "SELECT question, answer, io_fields::text FROM flashcards WHERE id = ?" c)
          history #(mapv :question (jdbc/execute! db/ds ["SELECT question FROM card_versions WHERE scope_type = 'card'
                                                          AND scope_id = ? ORDER BY id" c] opts))
          row {"id" c "question" "from the report" "answer" "b"}]
      (is (true? (replace! row)))
      (is (= {:question "from the report" :answer "b" :io_fields "{\"header\": \"h\"}"} (card))
        "a column that the row does not have stays")
      (is (= ["here"] (history)))
      (is (true? (replace! row)))
      (is (= ["here"] (history)) "the same text again is no edit")
      (is (nil? (replace! (assoc row "id" -1))) "no such card"))))

(deftest a-file-that-lost-the-merge-costs-no-storage
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u)
          base (xmin)
          f (:id (one db/ds "INSERT INTO topic_files (topic_id, file_data, file_size, mime_type)
                             VALUES (?, '\\x0102'::bytea, 2, 'application/pdf') RETURNING id" t))
          used (fn [] (:usage_bytes (one db/ds "SELECT usage_bytes FROM users WHERE id = ?" u)))
          before (used)]
      (upload! u base [(-> (wire :topic_files {"id" f})
                          (update "r" assoc "file_size" 5000 "mtime" (at -60000))
                          (assoc "b" {"file_data" {"sha256" (sha64)}}))])
      (is (= 2 (:file_size (one db/ds "SELECT file_size FROM topic_files WHERE id = ?" f))))
      (is (= before (used))))))

;; ── Class 3 ────────────────────────────────────────────────────────

(deftest class-3-the-later-review-wins-whatever-the-mtime
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u)
          c (card! t "q")
          _ (jdbc/execute! db/ds ["INSERT INTO card_schedules (flashcard_id, ord, reps, last_review)
                                   VALUES (?, 0, 5, now())" c])
          base (xmin)
          row (-> (wire :card_schedules {"flashcard_id" c "ord" 0})
                (assoc-in ["r" "reps"] 2)
                (assoc-in ["r" "last_review"] "2001-01-01T00:00:00Z")
                (assoc-in ["r" "mtime"] (at 60000)))]
      (jdbc/execute! db/ds ["UPDATE card_schedules SET reps = 6 WHERE flashcard_id = ?" c])
      (upload! u base [row])
      (is (= 6 (:reps (one db/ds "SELECT reps FROM card_schedules WHERE flashcard_id = ?" c)))
        "the server's later review stands against a newer edit of an older review"))))

;; ── The Anki link of a card ────────────────────────────────────────

(defn- anki-run!
  "Write what a reconcile writes: the link of the card `c` to `note`, and its baselines."
  [conn c note baseline & {:keys [at] :or {at "now()"}}]
  (jdbc/execute! conn [(str "UPDATE flashcards SET anki_note_id = ?, anki_synced_at = " at ",
                               anki_baseline_digest = ?, local_baseline_digest = ?, baseline_digest_version = 3
                             WHERE id = ?")
                       note baseline baseline c]))

(defn- anki-link [conn c]
  (let [{:keys [question anki_note_id anki_baseline_digest]}
        (one conn "SELECT question, anki_note_id, anki_baseline_digest FROM flashcards WHERE id = ?" c)]
    [question anki_note_id anki_baseline_digest]))

(deftest an-edit-that-did-not-see-the-anki-run-keeps-the-link-of-the-card
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u)
          c (card! t "original")
          edit (fn [row question ms] (update row "r" assoc "question" question "mtime" (at ms)))
          [first-digest second-digest third-digest] (repeatedly 3 sha64)]
      (testing "the edit is of the row before the first run"
        (let [stale (wire :flashcards {"id" c})
              base (xmin)
              _ (anki-run! db/ds c 1001 first-digest)
              result (upload! u base [(edit stale "edited" 60000)])]
          (is (= ["edited" 1001 first-digest] (anki-link db/ds c))
            "without the link, the next run makes a second note")
          (is (contains? (:corrections result) [:flashcards {"id" c}]) "the sender gets the link")))
      (testing "the edit is of the row between two runs"
        (let [stale (wire :flashcards {"id" c})
              base (xmin)]
          (anki-run! db/ds c 1001 second-digest :at "now() + interval '1 second'")
          (upload! u base [(edit stale "edited again" 120000)])
          (is (= ["edited again" 1001 second-digest] (anki-link db/ds c)))))
      (testing "a Local Install ran the reconcile after the last run of the server"
        (let [base (xmin)
              theirs (update (wire :flashcards {"id" c}) "r" assoc "anki_baseline_digest" third-digest
                       "anki_synced_at" "2100-01-01T00:00:00")]
          (jdbc/execute! db/ds ["UPDATE flashcards SET question = 'web edit' WHERE id = ?" c])
          (upload! u base [(edit theirs "older text" -600000)])
          (is (= ["web edit" 1001 third-digest] (anki-link db/ds c))
            "the text and the link each come from the later write")))
      (testing "a peer that saw the row can take the link away"
        (upload! u (+ (xmin) 1000000)
          [(update (wire :flashcards {"id" c}) "r" assoc "anki_note_id" nil "anki_synced_at" nil "anki_baseline_digest" nil)])
        (is (= ["web edit" nil nil] (anki-link db/ds c)))))))

(deftest an-anki-run-is-not-an-edit-of-the-card
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u)
          c (card! t "original")
          stale (wire :flashcards {"id" c})
          base (xmin)
          edited (update stale "r" assoc "question" "edited before the run" "mtime" (at 0))
          baseline (sha64)]
      (Thread/sleep 20)
      (jdbc/execute! db/ds ["UPDATE flashcards SET anki_header_text = 'Chapter 1' WHERE id = ?" c])
      (anki-run! db/ds c 1001 baseline)
      (upload! u base [edited])
      (is (= ["edited before the run" 1001 baseline] (anki-link db/ds c))
        "the run came later, but it changed no text"))))

;; ── Class 4 (2.9.1) ────────────────────────────────────────────────

(deftest class-4-a-duplicate-media-row-merges-and-references-follow
  (when (db-up?)
    (let [{u :user start :block-start} (account!)
          sha (sha64)
          server-media (:id (one db/ds "INSERT INTO media (user_id, kind, sha256, mime_type, byte_size, bytes)
                                        VALUES (?, 'image', ?, 'image/png', 1, '\\x00') RETURNING id" u sha))
          desktop-media (+ start 1)
          desktop-topic (+ start 2)
          media-row {"t" "media" "k" {"id" desktop-media}
                     "r" {"id" desktop-media "user_id" u "kind" "image" "sha256" sha "mime_type" "image/png"
                          "byte_size" 1 "mtime" (at 0) "usn" -1}
                     "b" {"bytes" {}}}
          topic-row {"t" "topics" "k" {"id" desktop-topic}
                     "r" {"id" desktop-topic "user_id" u "title" "with image" "kind" "basic"
                          "content" (str "<img src=\"/api/media/" desktop-media "\">") "mtime" (at 0) "usn" -1}}
          result (upload! u (xmin) [media-row topic-row])]
      (is (= {:media {desktop-media server-media}} (:remaps result)))
      (is (= (str "<img src=\"/api/media/" server-media "\">")
             (:content (one db/ds "SELECT content FROM topics WHERE id = ?" desktop-topic)))
        "a merged media row leaves no /api/media/<loser> in any HTML"))))

;; An Attached Image (plans/assistant-enable-attaching-images.md D1, D4,
;; D18): the image row's media foreign key and the run snapshot's image URL
;; both follow a merged media row, so a retry sends the server's copy.
(deftest class-4-an-attached-image-follows-a-merged-media-row
  (when (db-up?)
    (let [{u :user start :block-start} (account!)
          sha (sha64)
          t (topic! u)
          chat (:id (one db/ds "INSERT INTO assistant_chats (user_id, root_topic_id, provider_session_id)
                                VALUES (?, ?, ?) RETURNING id" u t (str "sync-apply-" (System/nanoTime))))
          message (:id (one db/ds "INSERT INTO assistant_messages (chat_id, role, content)
                                   VALUES (?, 'user', 'What is this?') RETURNING id" chat))
          answer (:id (one db/ds "INSERT INTO assistant_messages (chat_id, role, content)
                                  VALUES (?, 'assistant', '') RETURNING id" chat))
          server-media (:id (one db/ds "INSERT INTO media (user_id, kind, sha256, mime_type, byte_size, bytes)
                                        VALUES (?, 'image', ?, 'image/png', 1, '\\x00') RETURNING id" u sha))
          desktop-media (+ start 1)
          desktop-image (+ start 2)
          desktop-run (+ start 3)
          media-row {"t" "media" "k" {"id" desktop-media}
                     "r" {"id" desktop-media "user_id" u "kind" "image" "sha256" sha "mime_type" "image/png"
                          "byte_size" 1 "mtime" (at 0) "usn" -1}
                     "b" {"bytes" {}}}
          image-row {"t" "assistant_message_images" "k" {"id" desktop-image}
                     "r" {"id" desktop-image "message_id" message "media_id" desktop-media "ord" 0
                          "mtime" (at 0) "usn" -1}}
          run-row {"t" "assistant_runs" "k" {"id" desktop-run}
                   "r" {"id" desktop-run "run_uuid" (str (random-uuid)) "chat_id" chat "kind" "answer"
                        "status" "failed" "user_message_id" message "assistant_message_id" answer
                        "provider_session_id" "s"
                        "request_snapshot"
                        {"messages" [{"role" "user"
                                      "content" [{"type" "text" "text" "What is this?"}
                                                 {"type" "image_url"
                                                  "image_url" {"url" (str "/api/media/" desktop-media)}}]}]}
                        "mtime" (at 0) "usn" -1}}
          result (upload! u (xmin) [media-row image-row run-row])]
      (is (= {:media {desktop-media server-media}} (:remaps result)))
      (is (= server-media
             (:media_id (one db/ds "SELECT media_id FROM assistant_message_images WHERE id = ?" desktop-image)))
        "the image row names the server's media row")
      (is (= [{"type" "text" "text" "What is this?"}
              {"type" "image_url" "image_url" {"url" (str "/api/media/" server-media)}}]
             (-> (one db/ds "SELECT request_snapshot::text AS s FROM assistant_runs WHERE id = ?" desktop-run)
               :s json/parse-string (get-in ["messages" 0 "content"])))
        "the run snapshot names the server's media row, and its text part is unchanged"))))

;; A chapter PDF (plans/pdf-chapter-split-wizard.md, story 70) syncs like
;; any topic: its two split columns travel in the payload, and the source id
;; follows a remap like any other topic foreign key.
(deftest a-chapter-pdf-carries-its-split-columns-and-remaps-its-source-id
  (when (db-up?)
    (let [{u :user start :block-start} (account!)
          original (topic! u :title "Book")
          chapter (+ start 1)
          row {"t" "topics" "k" {"id" chapter}
               "r" {"id" chapter "user_id" u "title" "Book: pages 5-9" "kind" "pdf"
                    "pdf_split_source_id" original "pdf_split_first_page" 5
                    "mtime" (at 0) "usn" -1}}]
      (upload! u (xmin) [row])
      (is (= {:pdf_split_source_id original :pdf_split_first_page 5}
             (one db/ds "SELECT pdf_split_source_id, pdf_split_first_page FROM topics WHERE id = ?" chapter))
        "the upload stores both columns")
      (is (= {"pdf_split_source_id" original "pdf_split_first_page" 5}
             (select-keys (get (wire :topics {"id" chapter}) "r")
               ["pdf_split_source_id" "pdf_split_first_page"]))
        "the wire row sends both columns")
      (is (= {"pdf_split_source_id" 99 "pdf_split_first_page" 5}
             (select-keys (#'apply/rewrite-payload (get row "r") :topics {:topics {original 99}})
               ["pdf_split_source_id" "pdf_split_first_page"]))
        "the source id is rewritten through the fk map"))))

;; ── Class 5 ────────────────────────────────────────────────────────

(deftest class-5-a-colliding-mask-ordinal-is-reminted
  (when (db-up?)
    (let [{u :user start :block-start} (account!)
          t (topic! u)
          m (:id (one db/ds "INSERT INTO media (user_id, kind, sha256, mime_type, byte_size, bytes)
                             VALUES (?, 'image', ?, 'image/png', 1, '\\x00') RETURNING id" u (sha64)))
          g (:id (one db/ds "INSERT INTO occlusion_groups (anki_key, image_media_id, mode, geometry, next_ordinal)
                             VALUES ('k', ?, 'hide-all', '{}'::jsonb, 2) RETURNING id" m))
          _ (one db/ds "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind, occlusion_group_id, mask_ordinal)
                        VALUES (?, ?, 'mask 1', 'a', 'occlusion', ?, 1) RETURNING id" t t g)
          card (+ start 7)
          row {"t" "flashcards" "k" {"id" card}
               "r" {"id" card "topic_id" t "root_topic_id" t "question" "desktop mask" "answer" "a" "kind" "occlusion"
                    "occlusion_group_id" g "mask_ordinal" 1 "mtime" (at 0) "usn" -1}}
          result (upload! u (xmin) [row])]
      (is (= 1 (:applied result)))
      (is (= 2 (:mask_ordinal (one db/ds "SELECT mask_ordinal FROM flashcards WHERE id = ?" card))))
      (is (contains? (:corrections result) [:flashcards {"id" card}])))))

;; ── Document summaries ─────────────────────────────────────────────

(deftest an-apply-keeps-document-summaries-right
  ;; Under the bypass the summary triggers only record their roots, and
  ;; with-apply-tx refreshes each root once before the commit.
  (when (db-up?)
    (let [{u :user start :block-start} (account!)
          root-a (+ start 10)
          root-b (+ start 11)
          kids (mapv #(+ start 100 %) (range 300))
          topic (fn [id parent]
                  {"t" "topics" "k" {"id" id}
                   "r" (cond-> {"id" id "user_id" u "title" (str id) "kind" "basic" "mtime" (at 0) "usn" -1}
                         parent (assoc "parent_id" parent))})
          card (fn [id t]
                 {"t" "flashcards" "k" {"id" id}
                  "r" {"id" id "topic_id" t "root_topic_id" root-a "question" (str "q" id) "answer" "a"
                       "kind" "basic" "mtime" (at 0) "usn" -1}})
          summary (fn [root] (one db/ds "SELECT total_items, total_cards FROM document_summaries
                                         WHERE root_topic_id = ?" root))]
      (upload! u (xmin) (concat [(topic root-a nil) (topic root-b nil)]
                          (map #(topic % root-a) kids)
                          (map-indexed (fn [i t] (card (+ start 1000 i) t)) (take 20 (rest kids)))))
      (is (= {:total_items 301 :total_cards 20} (summary root-a)) "the root and its 300 topics")
      (is (= {:total_items 1 :total_cards 0} (summary root-b)))
      (testing "a move refreshes the old root and the new one"
        (upload! u (+ (xmin) 1000000)
          [(-> (wire :topics {"id" (first kids)})
             (assoc-in ["r" "parent_id"] root-b)
             (assoc-in ["r" "mtime"] (at 60000)))])
        (is (= 300 (:total_items (summary root-a))))
        (is (= 2 (:total_items (summary root-b)))))
      (testing "a write outside a sync apply still refreshes at once"
        (jdbc/execute! db/ds ["INSERT INTO topics (user_id, parent_id, title) VALUES (?, ?, 'web')" u root-b])
        (is (= 3 (:total_items (summary root-b))))))))

;; ── Refusals ───────────────────────────────────────────────────────

(deftest an-edit-uploaded-after-a-delete-is-refused
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u)
          row (wire :topics {"id" t})
          base (xmin)]
      (jdbc/execute! db/ds ["DELETE FROM topics WHERE id = ?" t])
      (is (= ["deleted-elsewhere"] (mapv #(get % "reason") (:rejected (upload! u base [row]))))
        "2.4.2"))))

(deftest a-card-under-a-deleted-topic-is-returned
  (when (db-up?)
    (let [{u :user start :block-start} (account!)
          gone (topic! u)
          _ (jdbc/execute! db/ds ["DELETE FROM topics WHERE id = ?" gone])
          card (+ start 3)
          result (upload! u (+ (xmin) 1000000)
                   [{"t" "flashcards" "k" {"id" card}
                     "r" {"id" card "topic_id" gone "root_topic_id" gone "question" "orphan" "answer" "a"
                          "kind" "basic" "mtime" (at 0) "usn" -1}}])]
      (is (= ["parent-deleted"] (mapv #(get % "reason") (:rejected result))) "2.4.4")
      (is (nil? (one db/ds "SELECT id FROM flashcards WHERE id = ?" card)) "nothing half-inserted"))))

(deftest another-accounts-rows-are-refused
  (when (db-up?)
    (let [{a :user start :block-start} (account!)
          {b :user} (account!)
          b-topic (topic! b :title "bob's")]
      (testing "editing it"
        (let [row (-> (wire :topics {"id" b-topic}) (assoc-in ["r" "user_id"] a) (assoc-in ["r" "title"] "mine"))]
          (is (= "not-yours" (get (first (:rejected (upload! a (+ (xmin) 1000000) [row]))) "reason")))
          (is (= "bob's" (:title (one db/ds "SELECT title FROM topics WHERE id = ?" b-topic))))))
      (testing "hanging a new row under it"
        (let [id (+ start 4)
              r (upload! a (xmin) [{"t" "topics" "k" {"id" id}
                                    "r" {"id" id "user_id" a "parent_id" b-topic "title" "x" "kind" "basic"
                                         "mtime" (at 0) "usn" -1}}])]
          (is (= "not-yours:parent_id" (get (first (:rejected r)) "reason")))))
      (testing "an id outside the account's blocks"
        (let [id (+ schema/client-id-floor 999999999999)
              r (upload! a (xmin) [{"t" "topics" "k" {"id" id}
                                    "r" {"id" id "user_id" a "title" "x" "kind" "basic" "mtime" (at 0) "usn" -1}}])]
          (is (= "unknown-id" (get (first (:rejected r)) "reason"))))))))

(deftest an-unknown-table-is-refused
  (when (db-up?)
    (let [{u :user} (account!)]
      (is (= "invalid:table" (get (first (:rejected (upload! u (xmin) [{"t" "users" "k" {"id" 1} "r" {"id" 1}}])))
                               "reason"))))))

;; ── Reading rows ───────────────────────────────────────────────────

(deftest a-row-reads-without-encoding-its-blob
  ;; to_jsonb renders bytea as hex, two characters per byte, and a jsonb string
  ;; holds at most 268435455 bytes. 135 MB of file_data is over that limit.
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u)
          f (:id (one db/ds "INSERT INTO topic_files (topic_id, file_data, file_size, mime_type)
                             SELECT ?, decode(repeat('ab', 135000000), 'hex'), 135000000, 'application/pdf'
                             RETURNING id" t))]
      (try
        (let [row (wire :topic_files {"id" f})]
          (is (= {"file_data" {}} (get row "b")) "the blob is flagged, not sent")
          (is (not (contains? (get row "r") "file_data")))
          (is (= "application/pdf" (get-in row ["r" "mime_type"])))
          (testing "an upload that matches the stored row reads it too"
            (upload! u (+ (xmin) 1000000)
              [(-> row (assoc-in ["r" "mime_type"] "application/x-pdf")
                 (assoc "b" {"file_data" {"sha256" (sha64)}}))])
            (is (= "application/x-pdf" (:mime_type (one db/ds "SELECT mime_type FROM topic_files WHERE id = ?" f))))))
        (finally (jdbc/execute! db/ds ["DELETE FROM topic_files WHERE id = ?" f]))))))

(deftest a-wire-row-holds-every-sent-column-and-no-other
  (when (db-up?)
    (let [{u :user} (account!)
          t (topic! u :content "<p>c</p>")
          row (wire :topics {"id" t})]
      (is (= (:sent (apply/table-meta db/ds :topics)) (set (keys (get row "r")))))
      (is (= "<p>c</p>" (get-in row ["r" "content"]))))))

;; ── Desktop side (D8, 6.8) ─────────────────────────────────────────

(def ^:private desktop-ds
  (delay (jdbc/get-datasource {:dbtype "postgresql" :host (or (System/getenv "DB_HOST") "localhost")
                               :port (parse-long (or (System/getenv "DB_PORT") "5432"))
                               :dbname (or (System/getenv "DESKTOP_DB_NAME") "fm_desktop")
                               :user "cardmaker" :password (or (System/getenv "DB_PASSWORD") "dev")})))

(defn- desktop-up? []
  (try (= "desktop" (:p (one @desktop-ds "SELECT freememo_sync_peer() AS p"))) (catch Exception _ false)))

(deftest a-server-delete-moves-pending-local-work-to-the-conflict-report
  (when (desktop-up?)
    (let [d @desktop-ds
          u (:id (one d "INSERT INTO users (username) VALUES (?) RETURNING id" (str "desk-" (System/nanoTime))))
          start (+ schema/client-id-floor (* 1000 schema/block-size) (rand-int 1000000))
          _ (jdbc/execute! d ["INSERT INTO local_id_blocks VALUES (?, ?, ?) ON CONFLICT DO NOTHING"
                              start (+ start 1000) start])
          parent (:id (one d "INSERT INTO topics (user_id, title) VALUES (?, 'synced parent') RETURNING id" u))
          ;; Synced: a server usn, which only an apply may write on a desktop.
          _ (apply/with-apply-tx d (fn [tx] (jdbc/execute! tx ["UPDATE topics SET usn = 5 WHERE id = ?" parent])))
          child (:id (one d "INSERT INTO topics (user_id, parent_id, title) VALUES (?, ?, 'made offline') RETURNING id"
                       u parent))
          before (:n (one d "SELECT count(*) AS n FROM sync_conflicts"))]
      (apply/with-apply-tx d #(apply/apply-graves! % {:peer :desktop :user-id u}
                                [{"t" "topics" "k" {"id" parent}}]))
      (is (nil? (one d "SELECT id FROM topics WHERE id = ?" child)) "the delete wins")
      (is (= (inc before) (:n (one d "SELECT count(*) AS n FROM sync_conflicts"))))
      (is (= "made offline" (get (json/parse-string (str (:row_data (one d "SELECT row_data::text AS row_data FROM sync_conflicts
                                                                             ORDER BY id DESC LIMIT 1"))))
                              "title"))
        "6.8: the offline work is in the conflict report"))))

(deftest the-bypass-keeps-the-derived-triggers
  (when (desktop-up?)
    (let [d @desktop-ds
          u (:id (one d "INSERT INTO users (username) VALUES (?) RETURNING id" (str "desk-" (System/nanoTime))))
          id (+ schema/client-id-floor 5000000000 (rand-int 1000000))]
      (apply/with-apply-tx d
        #(apply/apply-rows! % {:peer :desktop :user-id u :blob-file (constantly nil)}
           [{"t" "topics" "k" {"id" id}
             "r" {"id" id "user_id" u "title" "from server" "kind" "pdf" "usn" 77 "mtime" "2026-01-01T00:00:00Z"}}]))
      (is (= {:usn 77} (one d "SELECT usn FROM topics WHERE id = ?" id)) "1.5: an applied row keeps the server's usn")
      (is (one d "SELECT root_topic_id FROM document_summaries WHERE root_topic_id = ?" id)
        "1.5.2: document_summaries still updates under the bypass"))))

(defn- desktop-id-block!
  "One unused id block on the desktop, as `ensure-id-blocks!` leaves a sync."
  [d]
  (let [start (+ schema/client-id-floor 8000000000 (* 1000 (rand-int 1000000)))]
    (jdbc/execute! d ["INSERT INTO local_id_blocks (block_start, block_end, next_id)
                       VALUES (?, ?, ?) ON CONFLICT DO NOTHING" start (+ start 1000) start])))

(deftest a-pending-edit-on-a-desktop-takes-the-link-of-the-anki-run
  (when (desktop-up?)
    (let [d @desktop-ds
          u (:id (one d "INSERT INTO users (username) VALUES (?) RETURNING id" (str "desk-" (System/nanoTime))))
          t (+ schema/client-id-floor 6000000000 (rand-int 1000000000))
          c (inc t)
          baseline (sha64)
          card {"id" c "topic_id" t "root_topic_id" t "kind" "basic" "question" "original" "answer" "a"
                "usn" 77 "mtime" "2026-01-01T00:00:00Z"}
          download! (fn [& rows]
                      (apply/with-apply-tx d
                        #(apply/apply-rows! % {:peer :desktop :user-id u :blob-file (constantly nil)} rows)))]
      ;; The older text goes to the card history, and that row needs a new id.
      (desktop-id-block! d)
      (download! {"t" "topics" "k" {"id" t}
                  "r" {"id" t "user_id" u "title" "T" "usn" 77 "mtime" "2026-01-01T00:00:00Z"}}
        {"t" "flashcards" "k" {"id" c} "r" card})
      (jdbc/execute! d ["UPDATE flashcards SET question = 'edited here' WHERE id = ?" c])
      (download! {"t" "flashcards" "k" {"id" c}
                  "r" (assoc card "usn" 78 "anki_note_id" 1001 "anki_synced_at" "2026-01-02T00:00:00"
                        "anki_baseline_digest" baseline "local_baseline_digest" baseline)})
      (is (= ["edited here" 1001 baseline] (anki-link d c))
        "the next upload would take the link from the server"))))

(deftest a-newer-pending-local-edit-stays-pending
  (when (desktop-up?)
    (let [d @desktop-ds
          u (:id (one d "INSERT INTO users (username) VALUES (?) RETURNING id" (str "desk-" (System/nanoTime))))
          id (+ schema/client-id-floor 6000000000 (rand-int 1000000))
          row (fn [title mtime] {"t" "topics" "k" {"id" id}
                                 "r" {"id" id "user_id" u "title" title "kind" "basic" "usn" 40 "mtime" mtime}})]
      ;; The loser's history row takes a local id.
      (desktop-id-block! d)
      (apply/with-apply-tx d #(apply/apply-rows! % {:peer :desktop :user-id u :blob-file (constantly nil)}
                                [(row "server v1" "2026-01-01T00:00:00Z")]))
      ;; A local edit, after the server's version.
      (jdbc/execute! d ["UPDATE topics SET title = 'local edit' WHERE id = ?" id])
      ;; An older server version arrives (it was written before the local edit).
      (apply/with-apply-tx d #(apply/apply-rows! % {:peer :desktop :user-id u :blob-file (constantly nil)}
                                [(row "server v2" "2026-01-02T00:00:00Z")]))
      (is (= {:title "local edit" :usn -1} (one d "SELECT title, usn FROM topics WHERE id = ?" id))
        "the local edit keeps its columns and stays pending, so the next sync uploads it")
      (is (= ["server v2"] (mapv :title (jdbc/execute! d ["SELECT title FROM topic_versions WHERE topic_id = ?" id] opts)))
        "D4: the older server version is the history row"))))

(deftest a-failed-history-write-is-reported-as-itself
  ;; The history row is written inside the row's savepoint. A failure there
  ;; once rolled back to the released savepoint, and the driver's
  ;; "Cannot reference a savepoint after it has been released" hid it.
  (when (desktop-up?)
    (let [d @desktop-ds
          u (:id (one d "INSERT INTO users (username) VALUES (?) RETURNING id" (str "desk-" (System/nanoTime))))
          id (+ schema/client-id-floor 6000000000 (rand-int 1000000))
          row (fn [title mtime] {"t" "topics" "k" {"id" id}
                                 "r" {"id" id "user_id" u "title" title "kind" "basic" "usn" 40 "mtime" mtime}})
          apply! #(apply/with-apply-tx d (fn [tx] (apply/apply-rows! tx {:peer :desktop :user-id u
                                                                          :blob-file (constantly nil)} [%])))]
      (apply! (row "server v1" "2026-01-01T00:00:00Z"))
      (jdbc/execute! d ["UPDATE topics SET title = 'local edit' WHERE id = ?" id])
      (let [result (with-redefs [apply/save-loser!
                                 (fn [& _] (throw (org.postgresql.util.PSQLException.
                                                    "history write failed" org.postgresql.util.PSQLState/UNKNOWN_STATE)))]
                     (apply! (row "server v2" "2026-01-02T00:00:00Z")))]
        (is (zero? (:applied result)))
        (is (re-find #"history write failed" (get (first (:rejected result)) "reason" ""))
          "the rejection names the real error")
        (is (= {:title "local edit" :usn -1} (one d "SELECT title, usn FROM topics WHERE id = ?" id))
          "the row's write rolled back with its history")))))

(deftest chapter-schedule-round-trips-between-disposable-peers
  (when (and (db-up?) (desktop-up?))
    (let [server db/ds desktop @desktop-ds
          {u :user id :block-start}
          (loop [account (account!)]
            (if (one desktop "SELECT id FROM users WHERE id=?" (:user account))
              (recur (account!))
              account))
          other (:user (account!))
          k {"id" id}
          read-plan #(apply/read-row % :study_schedules k)
          download! #(apply/with-apply-tx desktop
                       (fn [tx] (apply/apply-rows! tx {:peer :desktop :user-id u} [(read-plan server)])))
          upload-plan! #(upload! u (xmin) [(read-plan desktop)])
          snapshot (fn [conn]
                     [(dissoc (get (read-plan conn) "r") "usn" "mtime")])
          grave {"t" "study_schedules" "k" k}
          delete! (fn [conn peer user]
                    (apply/with-apply-tx conn
                      #(apply/apply-graves! % {:peer peer :user-id user} [grave])))]
      ;; Start with the same PDF on both sides. Its ID deliberately collides
      ;; with the desktop schedule ID. Keep both items due.
      (one desktop "INSERT INTO users(id,username) VALUES (?,?)"
        u (str "chapter-" (random-uuid)))
      (doseq [conn [desktop server]]
        (one conn "INSERT INTO topics(id,user_id,kind,title) VALUES (?,?,'pdf','Atlas')" id u)
        (one conn "INSERT INTO topic_files(id,topic_id,file_data,mime_type)
                   VALUES (?,?,?,'application/pdf')" id id (.getBytes "%PDF-a")))
      (one desktop "INSERT INTO study_schedules
                     (id,user_id,root_topic_id,first_page,last_page,target_date,chapter_name,
                      chapter_priority,chapter_interval_days,chapter_a_factor,chapter_next_review_at)
                     VALUES (?,?,?,7,24,CURRENT_DATE+10,'Tides',13,1,2,CURRENT_DATE)" id u id)
      (is (= 1 (:applied (upload-plan!))))
      (is (= "Tides" (get-in (read-plan server) ["r" "chapter_name"])))
      (is (= 1 (count (:rejected (upload! other (xmin) [(read-plan desktop)])))))
      (is (= 0 (:deleted (delete! server :server other))))
      (let [foreign (assoc-in (read-plan desktop) ["r" "root_topic_id"] (topic! other))]
        (is (= "not-yours:root_topic_id"
              (get-in (upload! u (xmin) [foreign]) [:rejected 0 "reason"]))))
      (db/archive-study-schedule! u id)
      (is (= 1 (:applied (download!))))
      (with-redefs [db/ds desktop] (db/restore-study-schedule! u id))
      (dotimes [_ 2] (is (= 1 (:applied (upload-plan!)))))
      (one desktop "UPDATE study_schedules SET chapter_interval_days=2 WHERE id=?" id)
      (dotimes [_ 2] (is (= 1 (:applied (upload-plan!)))))
      (is (== 2.0 (get-in (read-plan server) ["r" "chapter_interval_days"])))
      (db/archive-study-schedule! u id)
      (is (= 1 (:applied (download!))))
      (is (some? (get-in (read-plan desktop) ["r" "archived_at"])))
      (is (= (snapshot server) (snapshot desktop)))
      (db/restore-study-schedule! u id)
      (dotimes [_ 2] (is (= 1 (:applied (download!)))))
      (is (nil? (get-in (read-plan desktop) ["r" "archived_at"])))
      (is (= (snapshot server) (snapshot desktop)))
      (doseq [[conn peer] [[server :server] [desktop :desktop]]]
        (is (= 1 (:deleted (delete! conn peer u))))
        (is (= 0 (:deleted (delete! conn peer u))))))))

;; ── A topic inside itself (2.4.5, plans/sync-correctness ticket 06) ─

(defn- on-each-peer
  "Run `(f peer)` for the server and for the desktop. Each statement has a time limit.
   `peer` has :conn, :user and two functions. `(topic! parent)` adds a topic that both
   peers have, and `(apply! rows & ctx)` applies rows that this peer did not change."
  [f]
  (when (db-up?)
    (with-statement-limit
      (fn []
        (testing "on the server"
          (let [{u :user} (account!)]
            (f {:conn db/ds :user u
                :topic! (fn [parent] (topic! u :parent parent))
                :apply! (fn [rows & {:as ctx}]
                          (apply/with-apply-tx db/ds
                            #(apply/apply-rows! % (merge {:peer :server :user-id u :base-usn (+ (xmin) 1000000)
                                                          :graves-to (+ (xmin) 1000000) :blob-file (constantly nil)} ctx)
                               rows)))}))))))
  (when (desktop-up?)
    (testing "on the desktop"
      (let [d (limited (or (System/getenv "DESKTOP_DB_NAME") "fm_desktop"))
            u (:id (one d "INSERT INTO users (username) VALUES (?) RETURNING id" (str "desk-" (System/nanoTime))))]
        (desktop-id-block! d)
        (f {:conn d :user u
            :topic! (fn [parent]
                      (apply/with-apply-tx d
                        #(:id (one % "INSERT INTO topics (user_id, parent_id, title, usn) VALUES (?, ?, 'T', 5) RETURNING id"
                                u parent))))
            :apply! (fn [rows & {:as ctx}]
                      (apply/with-apply-tx d
                        #(apply/apply-rows! % (merge {:peer :desktop :user-id u :blob-file (constantly nil)} ctx) rows)))})))))

(defn- moved
  "The wire row of the topic `id`, as the other peer sends it after a move to `parent`."
  [conn id parent]
  (-> (apply/read-row conn :topics {"id" id})
    (update "r" assoc "parent_id" parent "mtime" (at 60000))))

(defn- places [conn & ids]
  (into {} (map (juxt :id :parent_id))
    (jdbc/execute! conn ["SELECT id, parent_id FROM topics WHERE id = ANY(?)" (long-array ids)] opts)))

(deftest a-change-of-places-applies-in-each-order
  (on-each-peer
    (fn [{:keys [conn topic! apply!]}]
      (doseq [in-order [identity reverse]]
        (let [a (topic! nil) b (topic! a) c (topic! b)
              ;; C is now the document, B is in C, and A is in B.
              result (apply! (in-order [(moved conn a b) (moved conn b c) (moved conn c nil)]))]
          (is (= {a b b c c nil} (places conn a b c)))
          (is (= [] (:rejected result))))))))

(deftest a-topic-whose-new-parent-is-inside-it-waits-or-keeps-its-place
  (on-each-peer
    (fn [{:keys [conn topic! apply!]}]
      ;; B is in A, or in M, and M is in A. The other peer moved A into B, and it does
      ;; not know that B is in A.
      (doseq [between [0 1]]
        (testing (str (+ 2 between) " topics")
          (let [old (topic! nil) a (topic! old)
                b (topic! (if (= 0 between) a (topic! a)))
                before (places conn old a b)
                rows [(-> (moved conn a b) (assoc-in ["r" "title"] "new title"))]
                title #(:title (one conn "SELECT title FROM topics WHERE id = ?" a))]
            (testing "with no last round, the row is refused"
              (is (= ["invalid:parent-inside"] (map #(get % "reason") (:rejected (apply! rows)))))
              (is (= before (places conn old a b)))
              (is (= "T" (title))))
            (testing "in the last round, the rest of the row applies"
              (let [result (apply! rows :keep-place? true)]
                (is (= [] (:rejected result)))
                (is (= before (places conn old a b)))
                (is (= "new title" (title)))
                (is (contains? (:corrections result) [:topics {"id" a}])
                  "the sender takes the place of this peer")))))))))

(deftest a-topic-does-not-keep-a-place-that-goes-next
  ;; In the early upload and the early download, `:deleting` holds the topics that the
  ;; sender deletes after these rows (2.3).
  (on-each-peer
    (fn [{:keys [conn user topic! apply!]}]
      (doseq [edited-here? [false true]]
        (testing (if edited-here? "the topic also changed here" "the topic did not change here")
          (let [old (topic! nil) a (topic! old) b (topic! a)
                ;; A child can have no owner, because the document above it has one.
                _ (apply/with-apply-tx conn #(one % "UPDATE topics SET user_id = NULL WHERE id = ?" a))
                row (-> (moved conn a b) (assoc-in ["r" "title"] "new title"))]
            (when edited-here? (one conn "UPDATE topics SET title = 'edited here' WHERE id = ?" a))
            (is (= [] (:rejected (apply! [row] :deleting #{old} :keep-place? true
                                   :base-usn (if edited-here? 0 (+ (xmin) 1000000))))))
            (is (= {old nil a nil b a} (places conn old a b)) "it goes to the top level")
            (is (= {:user_id user :title (if edited-here? "edited here" "new title")}
                   (one conn "SELECT user_id, title FROM topics WHERE id = ?" a))
              "with an owner")))))))

(deftest an-apply-and-a-move-of-the-user-at-the-same-moment-make-no-loop
  (on-each-peer
    (fn [{:keys [conn user topic! apply!]}]
      (with-redefs [db/ds conn]
        (let [x (topic! nil) d (topic! x) y (topic! nil)
              move (promise)
              ;; D is in X. The user moves Y into D after X went into Y, and before the
              ;; commit. The two transactions share no row, so no row lock helps.
              result (with-redefs [apply/finish! (let [finish! @#'apply/finish!]
                                                   (fn [& args]
                                                     (deliver move (future (db/reparent-topic! user y d)))
                                                     (deref @move 1000 nil)
                                                     (apply finish! args)))]
                       (apply! [(moved conn x y)]))]
          (is (= [] (:rejected result)))
          (is (nil? (deref @move 10000 :stuck)) "the move sees the apply, and it is refused")
          (is (= {x y d x y nil} (places conn x d y))))))))

(deftest a-new-topic-inside-itself-is-refused
  ;; No client makes such a row, but the server does not trust an upload.
  (when (db-up?)
    (with-statement-limit
      (fn []
        (let [{u :user id :block-start} (account!)
              row (-> (moved db/ds (topic! u) id) (assoc-in ["k" "id"] id) (assoc-in ["r" "id"] id))]
          (is (= ["invalid:parent-inside"] (map #(get % "reason") (:rejected (upload! u (xmin) [row])))))
          (is (= {} (places db/ds id))))))))
