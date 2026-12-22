(ns freememo.topic-move-cards-test
  "A topic keeps its cards when it moves, also after its old document is gone.

   `flashcards.root_topic_id` names the document at the top of the tree, and it
   cascades. A card that still names the old document goes when that document
   goes (plans/moved-topic-data-loss).

   Each test moves with `topic-move/move-topic!`, and deletes with the staged
   delete and the purge, as the app does. Needs PostgreSQL. The tests skip when
   it is down."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.cards :as cards]
            [freememo.db :as db]
            [freememo.staged-delete :as staged-delete]
            [freememo.topic-move :as topic-move]
            [freememo.undo :as undo]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT 1"]) true (catch Exception _ false)))

(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))

(defn- user! []
  (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "move-" (System/nanoTime)))))

(defn- topic! [u parent title]
  (:topics/id (db/create-topic! {:user-id u :parent-id parent :title title})))

(defn- card!
  "A card in `topic` with one earlier version. Its question is `question`."
  [topic question]
  (let [root (db/get-root-topic-id topic)
        id (:id (one "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                      VALUES (?, ?, ?, 'a', 'basic') RETURNING id" topic root question))]
    (one "INSERT INTO card_versions (root_topic_id, scope_type, scope_id, kind, question, answer)
          VALUES (?, 'card', ?, 'basic', ?, 'a')" root id (str "old " question))
    id))

(defn- library
  "Document A with topic B, and B with topic G. Each has one card."
  []
  (let [u (user!)
        a (topic! u nil "A") b (topic! u a "B") g (topic! u b "G")]
    {:u u :a a :b b :g g
     :in-a (card! a "in A") :in-b (card! b "in B") :in-g (card! g "in G")}))

(defn- cards-of
  "The questions that the card table of document `root` shows."
  [root]
  (set (map :flashcards/question (db/get-all-flashcards root))))

(defn- history [u card] (mapv :question (db/get-card-versions u card)))

(defn- counted
  "The card count of document `root` in the Library."
  [root]
  (:total_cards (one "SELECT total_cards FROM document_summaries WHERE root_topic_id = ?" root)))

(defn- delete-for-good!
  "Delete a topic as the user does, and let the undo window pass."
  [u topic]
  (staged-delete/stage-deletion! u topic true)
  (one "UPDATE undo_log SET occurred_at = now() - interval '13 hours'
        WHERE user_id = ? AND action_type = 'delete-document'" u)
  (db/purge-staged-documents!))

(deftest a-moved-topic-keeps-its-cards-when-its-old-document-is-deleted
  (when (db-up?)
    (let [{:keys [u a b in-a in-b in-g]} (library)]
      (topic-move/move-topic! u b nil)
      (delete-for-good! u a)
      (is (nil? (one "SELECT id FROM flashcards WHERE id = ?" in-a)) "the card of the document goes with it")
      (is (= #{"in B" "in G"} (cards-of b)))
      (is (= [["old in B"] ["old in G"]] (mapv #(history u %) [in-b in-g]))))))

(deftest a-move-gives-the-cards-to-the-document-at-the-top
  (when (db-up?)
    (let [{:keys [u a b g]} (library)
          c (topic! u nil "C")]
      (testing "a move to the top level"
        (topic-move/move-topic! u b nil)
        (is (= [#{"in A"} #{"in B" "in G"}] (map cards-of [a b])))
        (is (= [1 2] (map counted [a b]))))
      (testing "a move into another document"
        (topic-move/move-topic! u g c)
        (is (= [#{"in B"} #{"in G"}] (map cards-of [b c])))
        (is (= [1 1] (map counted [b c]))))
      (testing "a document that moves into a document"
        (topic-move/move-topic! u b c)
        (is (= #{"in B" "in G"} (cards-of c)))
        (is (= 2 (counted c)))))))

(deftest the-undo-of-a-move-gives-the-cards-back
  (when (db-up?)
    (let [{:keys [u a b in-b]} (library)
          {:keys [entry-id]} (topic-move/move-topic! u b nil)]
      (is (:ok? (undo/undo-entry! u entry-id)))
      (is (= #{"in A" "in B" "in G"} (cards-of a)))
      (is (= 3 (counted a)))
      (testing "with their history, when the topic is then deleted alone"
        (topic-move/move-topic! u a (topic! u nil "C"))
        (is (= ["old in B"] (history u in-b)))))))

(deftest a-topic-with-no-owner-of-its-own-gets-one-at-the-top-level
  ;; A child can have no `user_id`, because the document above it has the owner.
  (when (db-up?)
    (let [{:keys [u b]} (library)]
      (one "UPDATE topics SET user_id = NULL WHERE id = ?" b)
      (topic-move/move-topic! u b nil)
      (is (db/owns-topic? u b))
      (is (= #{"in A" "in B" "in G"} (set (map :flashcards/question (db/get-user-flashcards u))))))))

(deftest an-undone-card-delete-keeps-its-history-after-a-move
  (when (db-up?)
    (let [{:keys [u a b in-b]} (library)
          {:keys [undo-id]} (cards/delete-card-row! u [in-b])]
      (topic-move/move-topic! u b nil)
      (is (:ok? (undo/undo-entry! u undo-id)))
      (delete-for-good! u a)
      (is (= #{"in B" "in G"} (cards-of b)))
      (is (= ["old in B"] (history u in-b))))))

(deftest an-undone-card-delete-follows-its-topic
  (when (db-up?)
    (let [{:keys [u a b in-b]} (library)
          {:keys [undo-id]} (cards/delete-card-row! u [in-b])]
      (topic-move/move-topic! u b nil)
      (delete-for-good! u a)
      (is (:ok? (undo/undo-entry! u undo-id)))
      (is (= #{"in B" "in G"} (cards-of b))))))

(deftest a-move-keeps-the-history-of-an-occlusion-group
  (when (db-up?)
    (let [{:keys [u a b in-b]} (library)
          media (:id (one "INSERT INTO media (user_id, kind, bytes, mime_type, sha256, byte_size)
                           VALUES (?, 'image', ?, 'image/png', ?, 1) RETURNING id"
                       u (byte-array [1]) (format "%064x" (System/nanoTime))))
          group (:id (one "INSERT INTO occlusion_groups (anki_key, image_media_id, mode, geometry)
                           VALUES (gen_random_uuid(), ?, 'hide-all', '{}') RETURNING id" media))]
      (one "UPDATE flashcards SET occlusion_group_id = ?, mask_ordinal = 0 WHERE id = ?" group in-b)
      (one "INSERT INTO card_versions (root_topic_id, scope_type, scope_id, kind, question)
            VALUES (?, 'occlusion_group', ?, 'occlusion', 'old group')" a group)
      (topic-move/move-topic! u b nil)
      (delete-for-good! u a)
      (is (= #{"old in B" "old group"} (set (history u in-b)))))))

(deftest a-move-leaves-a-synced-card-synced
  (when (db-up?)
    (let [{:keys [u b in-b in-g]} (library)]
      (doseq [id [in-b in-g]]
        (one "UPDATE flashcards SET anki_note_id = id, local_current_digest = ?, local_baseline_digest = ? WHERE id = ?"
          (format "%064x" id) (format "%064x" id) id))
      (topic-move/move-topic! u b nil)
      (is (= 0 (db/get-unsynced-card-count-for-root b))))))

(defn- move-without-cards!
  "Write only the new parent, as an older version does on a move."
  [topic]
  (one "UPDATE topics SET parent_id = NULL WHERE id = ?" topic))

(defn- edited-at [card] (:mtime (one "SELECT mtime FROM flashcards WHERE id = ?" card)))

(deftest the-repair-corrects-the-cards-of-earlier-moves
  (when (db-up?)
    (let [{:keys [u a b in-b in-g]} (library)
          no-topic (:id (one "INSERT INTO flashcards (root_topic_id, question, answer, kind)
                              VALUES (?, 'no topic', 'a', 'basic') RETURNING id" a))
          before (edited-at in-b)]
      (move-without-cards! b)
      (is (<= 2 (@#'db/repair-card-roots!)))
      (is (= #{"in B" "in G"} (cards-of b)))
      (is (= 2 (counted b)))
      (is (= #{"in A"} (cards-of a)))
      (is (= a (:root_topic_id (one "SELECT root_topic_id FROM flashcards WHERE id = ?" no-topic)))
        "a card with no topic keeps its root")
      (is (= before (edited-at in-b)) "a repair is not an edit, so it cannot win over one in sync")
      (is (= 0 (@#'db/repair-card-roots!)) "a second run writes nothing")
      (delete-for-good! u a)
      (is (= [["old in B"] ["old in G"]] (mapv #(history u %) [in-b in-g]))))))

(deftest the-repair-gives-a-moved-topic-its-owner
  (when (db-up?)
    (let [{:keys [u b]} (library)]
      (one "UPDATE topics SET user_id = NULL WHERE id = ?" b)
      (move-without-cards! b)
      (is (not (db/owns-topic? u b)))
      (@#'db/repair-card-roots!)
      (is (db/owns-topic? u b))
      (is (= #{"in B" "in G"} (cards-of b))))))

(deftest the-purge-keeps-the-cards-of-a-move-from-an-older-local-install
  ;; Its sync can bring such a move after the start of the server.
  (when (db-up?)
    (let [{:keys [u a b]} (library)]
      (move-without-cards! b)
      (delete-for-good! u a)
      (is (= #{"in B" "in G"} (cards-of b))))))
