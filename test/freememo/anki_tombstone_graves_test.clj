(ns freememo.anki-tombstone-graves-test
  "A card that sync deletes on the server leaves an Anki tombstone, like a card
   that the app deletes (`anki-tombstone-paths-test`).

   Each test sends graves to `sync-server/graves-handler` as the Local Install
   and the browser app do, and reads the tombstones as the Anki reconcile does.

   Needs PostgreSQL with the server schema on `db/ds`. The tests skip when it
   is down."
  (:require [clojure.test :refer [deftest is testing]]
            [cheshire.core :as json]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.anki-reconcile-server :as reconcile]
            [freememo.db :as db]
            [freememo.desktop-auth :as auth]
            [freememo.sync-server :as server])
  (:import [java.io ByteArrayInputStream]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT freememo_sync_peer()"]) true (catch Exception _ false)))

(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))

(defn- account!
  "A user in its trial, with a token. Returns {:user :token}."
  []
  (let [u (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "graves-" (System/nanoTime))))
        token (str "graves-token-" u "-" (System/nanoTime))]
    (one "INSERT INTO desktop_tokens (user_id, token_hash) VALUES (?, ?)" u (auth/sha256-hex token))
    (one "INSERT INTO desktop_accounts (user_id, scm) VALUES (?, 'graves')" u)
    {:user u :token token}))

(defn- topic! [u & [parent]]
  (:id (one "INSERT INTO topics (user_id, parent_id, title) VALUES (?, ?, 'T') RETURNING id" u parent)))

(defn- digest
  "A digest that stands for the content of Anki note `note-id`."
  [note-id]
  (format "%064x" note-id))

(defn- card!
  "A card in `topic` under `root`. With a `note-id`, it is in Anki."
  [root topic note-id]
  (:id (one "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind, anki_note_id, anki_baseline_digest)
             VALUES (?, ?, ?, 'a', 'basic', ?, ?) RETURNING id"
         topic root (str "q" (System/nanoTime)) note-id (some-> note-id digest))))

(defn- media! [u]
  (:id (one "INSERT INTO media (user_id, kind, bytes, mime_type, sha256, byte_size)
             VALUES (?, 'image', ?, 'image/png', ?, 1) RETURNING id"
         u (byte-array [1]) (digest (System/nanoTime)))))

(defn- occlusion-group!
  "A group on the image `media`, with one card for each note id."
  [topic media & note-ids]
  (let [group (:id (one "INSERT INTO occlusion_groups (anki_key, image_media_id, mode, geometry)
                         VALUES (gen_random_uuid(), ?, 'hide-all', '{}') RETURNING id" media))]
    (doseq [[ordinal note-id] (map-indexed vector note-ids)]
      (one "UPDATE flashcards SET occlusion_group_id = ?, mask_ordinal = ? WHERE id = ?"
        group ordinal (card! topic topic note-id)))
    group))

(defn- score-group!
  "A group with the clip `media`, with one card for each note id."
  [topic media & note-ids]
  (let [group (:id (one "INSERT INTO score_groups (anki_key, start_ms, end_ms, clip_media_id, geometry)
                         VALUES (gen_random_uuid(), 0, 1, ?, '{}') RETURNING id" media))]
    (doseq [note-id note-ids]
      (one "UPDATE flashcards SET score_group_id = ? WHERE id = ?" group (card! topic topic note-id)))
    group))

(defn- grave [table id] {"t" table "k" {"id" id}})

(defn- post! [handler token body]
  (let [response (handler
                   {:request-method :post
                    :headers {"authorization" (str "Bearer " token) "content-type" "application/json"}
                    :body (ByteArrayInputStream. (.getBytes (json/generate-string body) "UTF-8"))})]
    (assert (= 200 (:status response)) (str "HTTP " (:status response) " " (:body response)))
    (json/parse-string (:body response))))

(defn- send-graves! [token & graves]
  (post! server/graves-handler token {:checkpoint 0 :graves graves}))

(defn- tombstones
  "{note-id baseline-digest} for each outstanding tombstone of user `u`."
  [u]
  (into {} (map (juxt :anki_note_tombstones/anki_note_id :anki_note_tombstones/anki_baseline_digest))
    (db/list-anki-tombstones u)))

(deftest a-card-grave-records-a-tombstone-when-the-card-is-in-anki
  (when (db-up?)
    (let [{:keys [user token]} (account!)
          t (topic! user)
          in-anki (card! t t 1001)
          kept (card! t t 1002)
          never-pushed (card! t t nil)]
      (is (= 2 (get (send-graves! token (grave "flashcards" in-anki) (grave "flashcards" never-pushed)) "deleted")))
      (is (= {1001 (digest 1001)} (tombstones user))
        "one tombstone, with the baseline that the reconcile compares")
      (is (some? (one "SELECT id FROM flashcards WHERE id = ?" kept)))
      (testing "a grave that comes again adds nothing"
        (send-graves! token (grave "flashcards" in-anki))
        (is (= {1001 (digest 1001)} (tombstones user)))))))

(deftest a-topic-grave-records-a-tombstone-for-each-card-that-cascades
  (when (db-up?)
    (let [{:keys [user token]} (account!)
          root (topic! user)
          child (topic! user root)
          other-document (topic! user)]
      (card! root root 2001)
      (card! root child 2002)
      (card! root child nil)
      (card! other-document other-document 2003)
      (send-graves! token (grave "topics" root))
      (is (= {2001 (digest 2001) 2002 (digest 2002)} (tombstones user))))))

(deftest a-group-or-media-grave-records-a-tombstone-for-each-card-that-cascades
  ;; A Local Install that deletes a whole group sends a grave for the group and for
  ;; each card. When the group comes first, its cards go by the cascade.
  (when (db-up?)
    (let [{:keys [user token]} (account!)
          t (topic! user)
          occlusion (occlusion-group! t (media! user) 3001 3002 nil)
          score (score-group! t (media! user) 3003)
          shared (media! user)]
      (occlusion-group! t shared 3004)
      (score-group! t shared 3005)
      (testing "an occlusion group"
        (send-graves! token (grave "occlusion_groups" occlusion))
        (is (= #{3001 3002} (set (keys (tombstones user))))))
      (testing "a score group"
        (send-graves! token (grave "score_groups" score))
        (is (= #{3001 3002 3003} (set (keys (tombstones user))))))
      (testing "the media row of both kinds of group"
        (send-graves! token (grave "media" shared))
        (is (= {3001 (digest 3001) 3002 (digest 3002) 3003 (digest 3003) 3004 (digest 3004) 3005 (digest 3005)}
              (tombstones user)))))))

(deftest every-table-that-cascades-to-a-card-is-tested-here
  ;; A new foreign key with ON DELETE CASCADE can add a path that records no
  ;; tombstone. Add its table to `sync-apply/removed-cards`, and test it above.
  (when (db-up?)
    (is (= #{"flashcards" "topics" "occlusion_groups" "score_groups" "media"
             "users"} ; not synced, so no grave names it
          (set (map :name (jdbc/execute! db/ds
                            ["WITH RECURSIVE up AS (
                                SELECT 'flashcards'::regclass::oid AS t
                                UNION
                                SELECT c.confrelid FROM pg_constraint c JOIN up ON c.conrelid = up.t
                                WHERE c.contype = 'f' AND c.confdeltype = 'c')
                              SELECT t::regclass::text AS name FROM up"] opts)))))))

(deftest a-tombstone-commits-only-with-its-delete
  (when (db-up?)
    (let [{:keys [user token]} (account!)
          t (topic! user)
          c (card! t t 4001)]
      (is (thrown? java.sql.SQLException
            (send-graves! token (grave "flashcards" c) (grave "flashcards" "not a number")))
        "the second grave fails the transaction")
      (is (some? (one "SELECT id FROM flashcards WHERE id = ?" c)))
      (is (= {} (tombstones user))))))

(deftest a-grave-for-another-accounts-card-records-nothing
  (when (db-up?)
    (let [owner (:user (account!))
          {:keys [user token]} (account!)
          t (topic! owner)
          c (card! t t 5001)]
      (is (= 0 (get (send-graves! token (grave "flashcards" c) (grave "topics" t)) "deleted")))
      (is (some? (one "SELECT id FROM flashcards WHERE id = ?" c)))
      (is (= [{} {}] (map tombstones [owner user]))))))

(deftest a-full-upload-records-no-tombstone
  ;; It deletes every card of the account, and the Local Install then sends the same
  ;; cards with the same notes. A tombstone would delete the note of a live card.
  (when (db-up?)
    (let [{:keys [user token]} (account!)
          t (topic! user)
          c (card! t t 6001)]
      (post! server/full-upload-handler token {})
      (is (nil? (one "SELECT id FROM flashcards WHERE id = ?" c)))
      (is (= {} (tombstones user))))))

(deftest the-next-reconcile-deletes-the-note-of-a-card-that-sync-deleted
  (when (db-up?)
    (let [{:keys [user token]} (account!)
          t (topic! user)
          untouched (card! t t 7001)
          edited-in-anki (card! t t 7002)]
      (send-graves! token (grave "flashcards" untouched) (grave "flashcards" edited-in-anki))
      (is (= #{7001 7002} (set (:note-ids (reconcile/scan-targets user)))))
      (is (= [7001] (:note-ids-to-delete
                      (reconcile/plan user {7001 (digest 7001) 7002 (digest 9999)} #{})))
        "a note that changed in Anki stays, as for a card that the app deleted"))))

(deftest a-reconcile-never-deletes-the-note-of-a-live-card
  (when (db-up?)
    (let [{:keys [user token]} (account!)
          t (topic! user)
          c (card! t t 8001)
          other (card! t t 8002)
          to-delete #(:note-ids-to-delete (reconcile/plan user {8001 (digest 8001)} #{}))]
      (one "UPDATE flashcards SET anki_note_id = 8001 WHERE id = ?" other)
      (testing "when a second card holds the same note"
        (send-graves! token (grave "flashcards" c))
        (is (= [] (to-delete))))
      (testing "until the last card that holds it is gone"
        (send-graves! token (grave "flashcards" other))
        (is (= [8001] (to-delete))))
      (testing "when a full upload sends the deleted card again"
        (card! t t 8001)
        (is (= [] (to-delete)))))))
