(ns freememo.media-sweep-db-test
  "The media sweep against PostgreSQL
   (plans/assistant-enable-attaching-images/issues/11-delete-media-nothing-refers-to.md).
   Each test sweeps only its own users, with a grace period of 0 days, so two
   sweeps in a row stand for \"marked, then the grace period passed\". Every
   test skips when the database is down."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.db :as db]
            [freememo.media-sweep :as sweep]
            [freememo.undo :as undo]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(def ^:private opts {:builder-fn rs/as-unqualified-maps})

(defn- create-user! []
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO users (username, email) VALUES (?, ?) RETURNING id"
          (str "media-sweep-test-" (random-uuid)) (str (random-uuid) "@example.test")]
         opts)))

(defmacro ^:private with-user [sym & body]
  `(if-not (db-up?)
     (is true "PostgreSQL is unavailable; integration assertion skipped")
     (let [~sym (create-user!)]
       (try ~@body
         (finally (jdbc/execute! db/ds ["DELETE FROM users WHERE id = ?" ~sym]))))))

(defn- store! [user-id n]
  (let [b (byte-array n)]
    (.nextBytes (java.util.Random.) b)
    (db/upsert-media! {:user-id user-id :kind "image" :bytes b :mime-type "image/png"})))

(defn- sweep-twice! [user-id]
  (sweep/sweep! db/ds {:grace-days 0 :user-ids [user-id]})
  (Thread/sleep 5)
  (sweep/sweep! db/ds {:grace-days 0 :user-ids [user-id]}))

(defn- present? [media-id]
  (some? (jdbc/execute-one! db/ds ["SELECT 1 FROM media WHERE id = ?" media-id])))

(defn- usage-bytes [user-id]
  (:usage_bytes (jdbc/execute-one! db/ds ["SELECT usage_bytes FROM users WHERE id = ?" user-id] opts)))

(defn- topic! [user-id content]
  (:id (jdbc/execute-one! db/ds
         ["INSERT INTO topics (user_id, kind, title, content) VALUES (?, 'basic', 'Sweep', ?) RETURNING id"
          user-id content]
         opts)))

(defn- chat-with-image! [user-id topic-id media-id]
  (let [chat (:id (jdbc/execute-one! db/ds
                    ["INSERT INTO assistant_chats (user_id, root_topic_id, title, provider_session_id)
                      VALUES (?, ?, 'Image', ?) RETURNING id"
                     user-id topic-id (str "sweep-" (random-uuid))] opts))
        msg (:id (jdbc/execute-one! db/ds
                   ["INSERT INTO assistant_messages (chat_id, role, content) VALUES (?, 'user', '')
                     RETURNING id" chat] opts))]
    (jdbc/execute! db/ds ["INSERT INTO assistant_message_images (message_id, media_id, ord) VALUES (?, ?, 0)"
                          msg media-id])
    {:chat chat :message msg}))

(deftest unreferenced-media-is-deleted-and-its-bytes-refunded
  (with-user u
    (let [orphan (store! u 1000)
          in-html (store! u 1100)
          pinned (store! u 1200)
          in-undo (store! u 1300)
          in-geometry (store! u 1400)
          topic (topic! u (str "<p><img src=\"/api/media/" in-html "\"></p>"))
          before (usage-bytes u)]
      (jdbc/execute! db/ds ["INSERT INTO topic_pins (topic_id, media_id, placement) VALUES (?, ?, 'front')"
                            topic pinned])
      (jdbc/execute! db/ds ["INSERT INTO undo_log (user_id, action_type, entity_type, entity_refs, snapshot)
                             VALUES (?, 'remove-pin', 'pin', '{}'::jsonb, ?::jsonb)"
                            u (str "{\"topic_pins/media_id\": " in-undo "}")])
      (jdbc/execute! db/ds ["INSERT INTO score_groups (anki_key, start_ms, end_ms, clip_media_id, geometry)
                             VALUES (?, 0, 1000, ?, ?::jsonb)"
                            (str (random-uuid)) in-html
                            (str "{\"pages\": [{\"rects\": [{\"media-id\": " in-geometry "}]}]}")])
      (let [result (sweep-twice! u)]
        (is (not (present? orphan)) "nothing refers to it")
        (is (every? present? [in-html pinned in-undo in-geometry])
            "HTML, a foreign key, an undo snapshot and score geometry each keep their row")
        (is (= 1 (:deleted result)))
        (is (= (- before 1000) (usage-bytes u)) "the storage meter drops by the deleted bytes")))))

(deftest a-reference-that-arrives-after-the-mark-keeps-the-row
  (with-user u
    (let [m (store! u 900)]
      (sweep/sweep! db/ds {:grace-days 0 :user-ids [u]})
      (testing "the row is marked, then a synced or edited row refers to it"
        (topic! u (str "<img src=\"/api/media/" m "\">")))
      (Thread/sleep 5)
      (let [result (sweep/sweep! db/ds {:grace-days 0 :user-ids [u]})]
        (is (present? m))
        (is (= 1 (:kept result)) "the delete pass scans again and drops the mark")))))

(deftest a-re-upload-of-the-same-bytes-takes-the-mark-off
  (with-user u
    (let [b (byte-array 800)
          _ (.nextBytes (java.util.Random.) b)
          m (db/upsert-media! {:user-id u :kind "image" :bytes b :mime-type "image/png"})]
      (sweep/sweep! db/ds {:grace-days 0 :user-ids [u]})
      (is (= m (db/upsert-media! {:user-id u :kind "image" :bytes b :mime-type "image/png"})))
      (is (nil? (jdbc/execute-one! db/ds ["SELECT 1 FROM media_orphan_marks WHERE media_id = ?" m])))
      (Thread/sleep 5)
      (sweep/delete-pass! db/ds {:grace-days 0 :user-ids [u]})
      (is (present? m) "the id the upload returned is not deleted under the composer"))))

(deftest an-undone-chat-delete-gets-its-images-back
  (with-user u
    (let [m (store! u 700)
          topic (topic! u "")
          {:keys [chat message]} (chat-with-image! u topic m)
          {:keys [entry-id]} (db/stage-assistant-chat-for-deletion! u chat)]
      (sweep-twice! u)
      (is (present? m) "a staged chat keeps its rows, so its image is still referenced")
      (is (:ok? (undo/undo-entry! u entry-id)))
      (is (= {message [m]} (db/get-assistant-message-images [message]))))))

(deftest a-purged-chat-frees-its-images
  (with-user u
    (let [m (store! u 600)
          topic (topic! u "")
          {:keys [chat]} (chat-with-image! u topic m)
          before (usage-bytes u)]
      (jdbc/execute! db/ds ["DELETE FROM assistant_chats WHERE id = ?" chat])
      (sweep-twice! u)
      (is (not (present? m)))
      (is (= (- before 600) (usage-bytes u))))))

(deftest an-account-with-a-local-install-is-never-swept
  (with-user u
    (let [m (store! u 500)]
      (jdbc/execute! db/ds ["INSERT INTO desktop_tokens (user_id, token_hash) VALUES (?, ?)"
                            u (str (random-uuid))])
      (sweep-twice! u)
      (is (present? m) "a desktop may hold a reference the server has not seen"))))
