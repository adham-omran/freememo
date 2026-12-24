(ns freememo.sync-deletes-test
  "A browser sends a delete that the user can undo, and the undo of it (ticket 36 of
   the browser app). The requests go through the handler of the route, with Ring request maps.
   The delete, the undo and the purge are those of the Electric app.

   Needs PostgreSQL with the server schema on `db/ds`. The tests skip when it is down."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [cheshire.core :as json]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.anki-digest :as digest]
            [freememo.anki-reconcile :as reconcile]
            [freememo.cards :as cards]
            [freememo.db :as db]
            [freememo.desktop-auth :as auth]
            [freememo.pin-side-panel :as pins]
            [freememo.staged-delete :as staged-delete]
            [freememo.sync-deletes :as deletes]
            [freememo.sync-schema :as sync-schema]
            [freememo.sync-server :as server]
            [freememo.undo :as undo]
            [freememo.undo-window :as window])
  (:import [java.io ByteArrayInputStream]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(defn- db-up? []
  (try (= "server" (:p (jdbc/execute-one! db/ds ["SELECT freememo_sync_peer() AS p"] opts))) (catch Exception _ false)))

(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))
(defn- all [sql & params] (jdbc/execute! db/ds (into [sql] params) opts))

;; ── The account ────────────────────────────────────────────────────

(defn- topic! [u parent title]
  (:topics/id (db/create-topic! {:user-id u :parent-id parent :title title})))

(defn- card!
  "A card in Anki, with a schedule and two reviews."
  [u topic question]
  (let [id (:id (one "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind, anki_note_id, anki_synced_at)
                      VALUES (?, freememo_root_topic_id(?), ?, 'a', 'basic', ?, now()) RETURNING id" topic topic question (+ 5000000 topic)))]
    (one "INSERT INTO card_schedules (flashcard_id, ord, state, stability, difficulty, due, reps, last_review)
          VALUES (?, 0, 2, 3.1262, 5.314577, '2027-01-02T03:04:05.678901Z', 2, now())" id)
    (doseq [rating [2 3]]
      (one "INSERT INTO kg_reviews (user_id, flashcard_id, ord, rating, state_before, state_after, reps_before, stability_after, user_answer)
            VALUES (?, ?, 0, ?, 1, 2, 1, 0.1234567, 'an \"answer\"')" u id rating))
    id))

(defn- pin! [u topic]
  (let [media (:id (one "INSERT INTO media (user_id, kind, bytes, mime_type, sha256, byte_size)
                         VALUES (?, 'image', '\\x01', 'image/png', md5(random()::text) || md5(random()::text), 1) RETURNING id" u))]
    (:id (one "INSERT INTO topic_pins (topic_id, media_id, placement, ord) VALUES (?, ?, 'front', 0) RETURNING id" topic media))))

(defn- account!
  "Document A has topic B, and document O is another one. Each has a card, and A has a file of
   3 bytes and a pin."
  [f]
  (let [u (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "sync-deletes-" (System/nanoTime))))
        token (str "sync-deletes-token-" u)]
    (try
      (one "INSERT INTO desktop_tokens (user_id, token_hash, kind) VALUES (?, ?, 'web')" u (auth/sha256-hex token))
      (let [a (topic! u nil "A") b (topic! u a "B") o (topic! u nil "O")]
        (one "INSERT INTO topic_files (topic_id, file_data, file_size, mime_type) VALUES (?, '\\x010203', 3, 'application/pdf')" a)
        (one "UPDATE users SET usage_bytes = 3 WHERE id = ?" u)
        (f {:u u :token token :a a :b b :o o :in-a (card! u a "in A") :in-b (card! u b "in B") :in-o (card! u o "in O") :pin (pin! u a)}))
      (finally
        (one "DELETE FROM topics WHERE user_id = ?" u)
        (one "DELETE FROM users WHERE id = ?" u)))))

(defn- post! [handler {:keys [token]} body]
  (handler {:request-method :post
            :headers {"authorization" (str "Bearer " token)}
            :body (ByteArrayInputStream. (.getBytes (json/generate-string body) "UTF-8"))}))

(defn- send! [account body]
  (let [{:keys [status body]} (post! deletes/deletes-handler account body)]
    (assert (= 200 status) (str "HTTP " status " " body))
    (json/parse-string body true)))

(defn- delete! [account table id & [more]]
  (-> (send! account {:deletes [(merge {:t table :id id} more)]}) :deletes first))
(defn- undo! [account table id & [more]]
  (-> (send! account {:undos [(merge {:t table :id id} more)]}) :undos first))

(defn- records
  "Everything of a card that the user can see: its text, its schedule and its reviews."
  [card]
  {:card (one "SELECT id, topic_id, question, answer, kind, created_at FROM flashcards WHERE id = ?" card)
   :schedules (all "SELECT flashcard_id, ord, state, stability, difficulty, due, reps, lapses, last_review FROM card_schedules WHERE flashcard_id = ?" card)
   :reviews (all "SELECT id, rating, stability_after, user_answer, reviewed_at, missed_fact_ids::text FROM kg_reviews WHERE flashcard_id = ? ORDER BY id" card)})

(defn- usage [{:keys [u]}] (:usage_bytes (one "SELECT usage_bytes FROM users WHERE id = ?" u)))
(defn- history [{:keys [u]}] (mapv (juxt :id :action_type :entity_refs) (db/get-undo-entries u)))
(defn- staged [& topics] (mapv #(:staged_delete_id (one "SELECT staged_delete_id FROM topics WHERE id = ?" %)) topics))
(defn- age! [entry hours] (one "UPDATE undo_log SET occurred_at = now() - make_interval(hours => ?) WHERE id = ?" (int hours) entry))

;; ── The tests ──────────────────────────────────────────────────────

(deftest a-deleted-topic-is-in-the-history-of-the-electric-app-and-comes-back
  (when (db-up?)
    (account!
      (fn [{:keys [a b o in-a in-b pin] :as account}]
        (let [before (mapv records [in-a in-b])
              {:keys [state entry]} (delete! account "topics" a {:request "first"})]
          (is (= "deleted" state))
          (is (= [[entry "delete-document" [a]]] (history account)))
          (is (= [[entry entry nil] 0] [(staged a b o) (usage account)]))
          (is (= [nil nil] (mapv (comp :card records) [in-a in-b])))
          (testing "a request that comes again changes nothing"
            (is (= {:state "deleted" :entry entry} (delete! account "topics" a {:request "first"})))
            (is (= 1 (count (history account)))))
          (is (= {:state "undone"} (undo! account "topics" a)))
          (is (= [[nil nil nil] 3 []] [(staged a b o) (usage account) (history account)]))
          (is (= before (mapv records [in-a in-b])))
          (is (some? (one "SELECT 1 FROM topic_pins WHERE id = ?" pin)))
          (is (nil? (:anki_note_id (one "SELECT anki_note_id FROM flashcards WHERE id = ?" in-a))) "the card is not in Anki any more")
          (testing "an undo that comes again changes nothing"
            (is (= {:state "undone"} (undo! account "topics" a)))
            (is (= 3 (usage account)))))))))

(deftest a-deleted-card-and-a-removed-pin-come-back
  (when (db-up?)
    (account!
      (fn [{:keys [u a in-a in-b pin] :as account}]
        (doseq [[table id action] [["flashcards" in-a "delete-card"] ["topic_pins" pin "remove-pin"]]]
          (testing table
            (let [read-row #(if (= "topic_pins" table) (one "SELECT id, topic_id, media_id, placement, ord, mtime FROM topic_pins WHERE id = ?" id) (records id))
                  before (read-row)
                  {:keys [state entry]} (delete! account table id)]
              (is (= "deleted" state))
              (is (= [[entry action [id]]] (history account)))
              (is (nil? (one (str "SELECT 1 FROM " table " WHERE id = ?") id)))
              (is (= {:state "deleted" :entry entry} (delete! account table id)) "another browser deletes it too")
              (is (= {:state "undone"} (undo! account table id)))
              (is (= before (read-row)))
              (is (= {:state "undone"} (undo! account table id))))))
        (testing "the undo of the Electric app brings the same back"
          (let [before (records in-b)]
            (is (:ok? (undo/undo-entry! u (:entry (delete! account "flashcards" in-b)))))
            (is (= before (records in-b)))))
        (testing "and so does the undo of its own deletes"
          (let [before (mapv records [in-a in-b])]
            (cards/delete-cards! u [in-a in-b])
            (is (:ok? (undo/undo-entry! u (ffirst (history account)))))
            (is (= before (mapv records [in-a in-b])))
            (pins/remove-pin!* u pin)
            (is (:ok? (undo/undo-entry! u (ffirst (history account)))))
            (is (= a (:topic_id (one "SELECT topic_id FROM topic_pins WHERE id = ?" pin))))))))))

(deftest the-next-anki-run-makes-one-new-note-for-a-card-that-comes-back
  (when (db-up?)
    (account!
      (fn [{:keys [u a in-a in-o] :as account}]
        (one "UPDATE flashcards SET anki_baseline_digest = repeat('b', 64), anki_baseline_mod = 7, anki_conflict_at = now() WHERE id IN (?, ?)" in-a in-o)
        (db/restamp-card-digests! db/ds [in-a in-o])
        (one "UPDATE flashcards SET local_baseline_digest = local_current_digest, baseline_digest_version = ? WHERE id IN (?, ?)" (int digest/digest-version) in-a in-o)
        (doseq [[table id card] [["topics" a in-a] ["flashcards" in-o in-o]]]
          (testing table
            (delete! account table id)
            (is (= {:state "undone"} (undo! account table id)))
            (is (= #{nil} (set (vals (one (str "SELECT " (str/join ", " (get-in sync-schema/anki-link [:flashcards :columns])) " FROM flashcards WHERE id = ?") card)))))
            (is (= :create (:outcome (reconcile/card-decision (first (db/get-cards-for-reconcile u [card])) {} #{}))))))))))

(deftest a-delete-that-was-undone-in-the-electric-app-is-not-made-again
  (when (db-up?)
    (account!
      (fn [{:keys [u a in-b pin] :as account}]
        (doseq [[table id] [["flashcards" in-b] ["topic_pins" pin] ["topics" a]]]
          (undo/undo-entry! u (:entry (delete! account table id {:request (str "one " table)})))
          ;; The browser did not get the answer, so it asks again.
          (is (= {:state "undone"} (delete! account table id {:request (str "one " table)})) table)
          (is (= [] (history account)))
          (testing "but the user can delete it again"
            (is (= "deleted" (:state (delete! account table id {:request (str "two " table)}))) table)
            (undo! account table id)))))))

(deftest an-undo-of-a-delete-that-did-not-arrive-finds-the-item
  (when (db-up?)
    (account!
      (fn [{:keys [a in-b pin] :as account}]
        (doseq [[table id] [["topics" a] ["flashcards" in-b] ["topic_pins" pin]]]
          (is (= {:state "here"} (undo! account table id)) table))
        (is (some? (:anki_note_id (one "SELECT anki_note_id FROM flashcards WHERE id = ?" in-b))) "the card is still in Anki")))))

(deftest an-undo-names-its-delete
  (when (db-up?)
    (account!
      (fn [{:keys [u a in-b pin] :as account}]
        (doseq [[table id] [["flashcards" in-b] ["topic_pins" pin] ["topics" a]]
                :let [[one two three] (map #(str table " " %) ["one" "two" "three"])
                      entry (:entry (delete! account table id {:request one}))]]
          (testing table
            (is (= {:state "undone"} (undo! account table id {:request one})))
            (testing "the second delete did not arrive, and the undo of the first one is not its undo"
              (is (= {:state "here"} (undo! account table id {:request two}))))
            (testing "the server knew this delete by the entry of another one, which the user undid"
              (is (= {:state "undone"} (undo! account table id {:request two :entry entry}))))
            (testing "an undo that comes again leaves a later delete alone"
              (let [later (:entry (delete! account table id {:request three}))]
                (is (= {:state "undone"} (undo! account table id {:request one :entry entry})))
                (is (= [later] (map first (history account))))
                (is (= {:state "undone"} (undo! account table id {:request three :entry later})))))))
        (testing "an entry of another account is no name"
          (let [entry (:entry (delete! account "topics" a {:request "last"}))]
            (account!
              (fn [other]
                (is (= {:state "here"} (undo! other "topics" (:a other) {:request "last"})))
                (is (= {:state "gone"} (select-keys (undo! other "topics" a {:request "last" :entry entry}) [:state])))))
            (is (= [entry] (staged a)))))
        (is (= 1 (count (db/get-undo-entries u))))))))

(deftest an-undo-waits-for-a-delete-that-still-runs
  ;; The browser stops to wait for its delete after some time, but the server still makes it.
  (when (db-up?)
    (account!
      (fn [{:keys [u in-b] :as account}]
        (let [before (records in-b)
              running (promise)
              [delete undo] (jdbc/with-transaction [tx db/ds]
                              (db/lock-topic-tree! tx u)
                              (let [waiting #(:n (one "SELECT count(*) AS n FROM pg_locks WHERE locktype = 'advisory' AND NOT granted AND objid = ?::bigint" u))
                                    wait-for! (fn [n] (let [deadline (+ (System/currentTimeMillis) 5000)]
                                                        (while (and (< (waiting) n) (< (System/currentTimeMillis) deadline)) (Thread/sleep 10))))
                                    delete (future (delete! account "flashcards" in-b {:request "slow"}))
                                    _ (wait-for! 1)
                                    undo (future (undo! account "flashcards" in-b {:request "slow"}))]
                                (wait-for! 2)
                                (deliver running (not (or (realized? delete) (realized? undo))))
                                [delete undo]))]
          (is (true? @running))
          (is (= ["deleted" "undone"] (mapv #(:state (deref % 10000 nil)) [delete undo])))
          (is (= before (records in-b))))))))

(deftest a-card-that-the-topic-has-again-does-not-come-back
  (when (db-up?)
    (account!
      (fn [{:keys [u b in-b] :as account}]
        (let [before (records in-b)
              {:keys [entry]} (delete! account "flashcards" in-b {:request "twin"})
              twin (:id (one "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                              VALUES (?, freememo_root_topic_id(?), 'in B', 'another', 'basic') RETURNING id" b b))
              why "That card already exists in this topic."]
          (is (= {:state "refused" :why why} (undo! account "flashcards" in-b {:request "twin"})))
          (is (= {:ok? false :error why} (select-keys (undo/undo-entry! u entry) [:ok? :error])) "the Electric app says the same")
          (is (= [entry] (map first (history account))) "the delete stays in Action history")
          (one "DELETE FROM flashcards WHERE id = ?" twin)
          (is (= {:state "undone"} (undo! account "flashcards" in-b {:request "twin"})))
          (is (= before (records in-b))))))))

(deftest the-log-keeps-each-delete-of-a-browser-for-the-whole-window
  ;; A browser makes one entry for each card, and it offers the undo of all of them.
  (when (db-up?)
    (account!
      (fn [{:keys [u o in-b] :as account}]
        (let [ordinary (db/insert-undo-entry! u "remove-pin" "pin" [0] [])
              first-card (:entry (delete! account "flashcards" in-b {:request "card"}))
              items (mapv (fn [n] {:t "flashcards" :id (card! u o (str "many " n)) :request (str "many " n)}) (range 101))]
          (is (= #{"deleted"} (set (map :state (:deletes (send! account {:deletes items}))))))
          (is (every? some? (map db/get-undo-entry [ordinary first-card])))
          (is (= {:state "undone"} (undo! account "flashcards" in-b {:request "card" :entry first-card}))))
        (testing "the other actions still keep their newest 100"
          (dotimes [_ 101] (db/insert-undo-entry! u "remove-pin" "pin" [0] []))
          (is (= 100 (:n (one "SELECT count(*) AS n FROM undo_log WHERE user_id = ? AND request_id IS NULL" u)))))))))

(deftest an-undo-after-the-time-or-the-purge-says-that-the-item-is-gone
  (when (db-up?)
    (account!
      (fn [{:keys [a o in-o] :as account}]
        (let [document (:entry (delete! account "topics" a))
              card (:entry (delete! account "flashcards" in-o))]
          (age! document 23)
          (age! card 23)
          (is (= ["undone" "undone"] (mapv #(:state (apply undo! account %)) [["topics" a] ["flashcards" in-o]]))))
        (let [document (:entry (delete! account "topics" a))
              card (:entry (delete! account "flashcards" in-o))]
          (age! document (inc window/hours))
          (age! card (inc window/hours))
          (testing "the document is still on the server, and its delete stays"
            (is (= {:state "gone" :entry document :why window/ended} (undo! account "topics" a)))
            (is (= [document] (staged a))))
          (is (= {:state "gone" :why window/ended} (undo! account "flashcards" in-o)))
          (db/purge-staged-documents!)
          (is (= "gone" (:state (undo! account "topics" a)))))
        (testing "a delete of something that is gone does nothing"
          (is (= {:state "absent"} (delete! account "topics" a)))
          (is (= {:state "absent"} (delete! account "flashcards" 1))))
        (let [card (delete! account "flashcards" (card! (:u account) o "Another"))]
          (is (= "deleted" (:state card))))))))

(deftest an-item-in-another-deleted-document-does-not-come-back
  (when (db-up?)
    (account!
      (fn [{:keys [a b in-a in-b pin] :as account}]
        (delete! account "flashcards" in-a)
        (delete! account "topic_pins" pin)
        (delete! account "topics" b)
        (delete! account "topics" a)
        (doseq [[table id] [["topics" b] ["flashcards" in-a] ["topic_pins" pin]]]
          (is (= {:state "refused" :why "Undo the delete of the document first."} (dissoc (undo! account table id) :entry)) table))
        (is (= (staged b) [(:entry (undo! account "topics" b))]) "the browser hides the topic again with this mark")
        (testing "one request can undo the deletes in the right order"
          (is (= #{"undone"} (set (map :state (:undos (send! account {:undos [{:t "topics" :id a} {:t "topics" :id b} {:t "flashcards" :id in-a} {:t "topic_pins" :id pin}]})))))))
        (is (= [nil nil] (staged a b)))
        (is (every? (comp some? :card records) [in-a in-b]))
        (testing "the document of the card is gone"
          (delete! account "flashcards" in-a)
          (one "DELETE FROM topics WHERE id = ?" a)
          (is (= "gone" (:state (undo! account "flashcards" in-a)))))))))

(deftest a-delete-that-names-more-than-this-item-is-not-the-one-of-the-browser
  (when (db-up?)
    (account!
      (fn [{:keys [u a o] :as account}]
        (let [{:keys [entry-id]} (staged-delete/stage-deletions! u [a o])]
          ;; Its undo in the browser would bring O back too.
          (is (= {:state "absent"} (delete! account "topics" a)))
          (is (= "gone" (:state (undo! account "topics" a))))
          (is (= [entry-id entry-id] (staged a o))))))))

(deftest a-browser-deletes-nothing-of-another-account
  (when (db-up?)
    (account!
      (fn [{:keys [a in-a pin]}]
        (account!
          (fn [other]
            (doseq [[table id] [["topics" a] ["flashcards" in-a] ["topic_pins" pin] ["users" 1] ["topics" "x"]]]
              (is (= {:state "absent"} (delete! other table id)) table)
              (is (= "gone" (:state (undo! other table id))) table))
            (is (= [nil] (staged a)))
            (is (some? (:card (records in-a))))
            (is (= 401 (:status (post! deletes/deletes-handler {:token "wrong"} {}))))))))))

(deftest a-card-of-an-image-or-a-score-is-refused
  (when (db-up?)
    (account!
      (fn [{:keys [in-a] :as account}]
        (let [group (:id (one "INSERT INTO score_groups (anki_key, start_ms, end_ms, clip_media_id, geometry)
                               SELECT gen_random_uuid(), 0, 1, media_id, '{}' FROM topic_pins WHERE id = ? RETURNING id" (:pin account)))]
          (one "UPDATE flashcards SET score_group_id = ? WHERE id = ?" group in-a)
          (is (= "refused" (:state (delete! account "flashcards" in-a))))
          (is (some? (:card (records in-a))))
          (one "UPDATE flashcards SET score_group_id = NULL WHERE id = ?" in-a))))))

(deftest a-chat-that-the-browser-deleted-comes-back
  (when (db-up?)
    (account!
      (fn [{:keys [u a] :as account}]
        (let [chat (:id (one "INSERT INTO assistant_chats (user_id, root_topic_id, title, provider_session_id) VALUES (?, ?, 'C', 'p') RETURNING id" u a))
              live? #(nil? (:staged_delete_id (one "SELECT staged_delete_id FROM assistant_chats WHERE id = ?" chat)))
              {:keys [entry-id]} (db/stage-assistant-chat-for-deletion! u chat)]
          (is (not (live?)))
          (is (= {:state "undone"} (undo! account "assistant_chats" chat)))
          (is (live?))
          (is (= {:state "undone"} (undo! account "assistant_chats" chat)))
          (is (some? entry-id))
          (age! (:entry-id (db/stage-assistant-chat-for-deletion! u chat)) 25)
          (is (= "gone" (:state (undo! account "assistant_chats" chat)))))))))

(deftest the-answer-has-a-transaction-after-its-work
  (when (db-up?)
    (account!
      (fn [{:keys [a b in-b] :as account}]
        (let [deleted (send! account {:deletes [{:t "topics" :id a}]})
              undone (send! account {:undos [{:t "topics" :id a}]})
              usns (mapv :usn [(one "SELECT usn FROM topics WHERE id = ?" b) (one "SELECT usn FROM flashcards WHERE id = ?" in-b)
                               (one "SELECT usn FROM card_schedules WHERE flashcard_id = ?" in-b) (one "SELECT min(usn) AS usn FROM kg_reviews WHERE flashcard_id = ?" in-b)])]
          (is (every? #(< (:after deleted) % (:after undone)) usns) "each row that came back has a new usn"))))))

(deftest the-browser-hears-of-a-delete-and-of-its-undo
  (when (db-up?)
    (account!
      (fn [{:keys [a in-a in-b] :as account}]
        (let [download #(json/parse-string (:body (post! server/download-handler account {:from %})) true)
              settle! (fn [{:keys [after]}]
                        (let [deadline (+ (System/currentTimeMillis) 20000)]
                          (while (and (< (server/snapshot-xmin db/ds) after) (< (System/currentTimeMillis) deadline)) (Thread/sleep 20))))
              before (:to (download 0))
              deleted (send! account {:deletes [{:t "topics" :id a}]})
              _ (settle! deleted)
              first-window (download before)
              undone (send! account {:undos [{:t "topics" :id a}]})
              _ (settle! undone)
              second-window (download (:to first-window))
              ids (fn [rows table] (set (keep (fn [{:keys [t r k]}] (when (= table t) (:id (or r k)))) rows)))]
          (is (= #{in-a in-b} (ids (:graves first-window) "flashcards")))
          (is (= #{in-a in-b} (ids (:rows second-window) "flashcards")))
          (is (= 2 (count (filter #(= "card_schedules" (:t %)) (:rows second-window)))))
          (is (= 4 (count (ids (:rows second-window) "kg_reviews"))))
          (is (= [] (:graves second-window))))))))

(deftest a-topic-that-moved-out-of-a-deleted-document-takes-the-schedules-of-its-cards
  (when (db-up?)
    (account!
      (fn [{:keys [u a b o in-a in-b] :as account}]
        (let [[card-a card-b] (mapv records [in-a in-b])]
          (delete! account "topics" a)
          ;; Another browser moved B before it knew of the delete.
          (jdbc/with-transaction [tx db/ds]
            (jdbc/execute-one! tx ["SELECT set_config('freememo.sync_apply', 'on', true)"])
            (db/lock-topic-tree! tx u)
            (db/set-topic-parent! tx u b o)
            (db/keep-topics-that-moved-out! tx u [b]))
          (is (= card-b (records in-b)))
          (undo! account "topics" a)
          (is (= [card-a card-b] (mapv records [in-a in-b])))
          (is (= [nil nil] (staged a b))))))))

;; ── The records of a card ──────────────────────────────────────────

(deftest each-table-that-goes-with-a-card-has-a-decision
  ;; A new table whose rows go with a card needs one: the undo of a delete brings its rows
  ;; back (`db/card-records`), or it has a reason here.
  (when (db-up?)
    (let [left-out {"anki_card_states" "the note in Anki is deleted, and the card comes back as not synced"
                    "anki_missing_notes" "the card comes back with no note, so there is no question about it"}
          tables (into #{} (map :child)
                   (all "SELECT conrelid::regclass::text AS child FROM pg_constraint WHERE contype = 'f' AND confrelid = 'flashcards'::regclass"))]
      (is (= tables (set/union (set (vals db/card-records)) (set (keys left-out))))))))
