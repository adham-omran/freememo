(ns freememo.topic-move-cards-test
  "A topic keeps its cards when it moves, also after its old document is gone.

   `flashcards.root_topic_id` names the document at the top of the tree, and it
   cascades. A card that still names the old document goes when that document
   goes (plans/moved-topic-data-loss).

   Each test moves with `topic-move/move-topic!`, and deletes with the staged
   delete and the purge, as the app does. Needs PostgreSQL. The tests skip when
   it is down.

   The last tests are for moves that would put a topic inside itself
   (plans/sync-correctness ticket 06), and for moves into a deleted document
   (ticket 05) and out of one (ticket 10)."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.cards :as cards]
            [freememo.db :as db]
            [freememo.staged-delete :as staged-delete]
            [freememo.statement-limit :refer [with-statement-limit]]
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

(defn- let-the-undo-window-pass!
  "Let the undo window of each delete of `u` pass."
  [u]
  (one "UPDATE undo_log SET occurred_at = now() - interval '25 hours'
        WHERE user_id = ? AND action_type = 'delete-document'" u))

(defn- purge!
  "Let the undo window of each delete of `u` pass, and run the purge."
  [u]
  (let-the-undo-window-pass! u)
  (db/purge-staged-documents!))

(defn- delete-for-good!
  "Delete a topic as the user does, and let the undo window pass."
  [u topic]
  (staged-delete/stage-deletion! u topic true)
  (purge! u))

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

;; ── No topic is inside itself (plans/sync-correctness ticket 06) ───

(defn- tree [& ids]
  (into {} (map (juxt :id :parent_id))
    (jdbc/execute! db/ds ["SELECT id, parent_id FROM topics WHERE id = ANY(?)" (long-array ids)] opts)))

(deftest an-undo-that-would-make-a-loop-tells-why-and-changes-nothing
  (when (db-up?)
    (with-statement-limit
      (fn []
        (let [{:keys [u a b g]} (library)
              {:keys [entry-id]} (topic-move/move-topic! u b nil)
              offered? (fn [] (some #(and (= entry-id (:id %)) (nil? (:undone_at %))) (db/get-undo-entries u)))]
          (topic-move/move-topic! u a b)
          (is (= {:ok? false :error "The old parent is now inside this topic. Move it out first."}
                 (select-keys (undo/undo-entry! u entry-id) [:ok? :error])))
          (is (= {a b b nil g b} (tree a b g)))
          (is (= #{"in A" "in B" "in G"} (cards-of b)))
          (is (offered?) "the entry stays in the list")
          (testing "after the user moves the old parent out, the undo works"
            (topic-move/move-topic! u a nil)
            (is (:ok? (undo/undo-entry! u entry-id)))
            (is (= {a nil b a g b} (tree a b g)))
            (is (= #{"in A" "in B" "in G"} (cards-of a)))
            (is (not (offered?)))))))))

(defn- in-the-middle-of-a-move
  "Run `(move)`, and start `(other)` on a second connection just before the
   transaction of the move ends. Returns both results. The move waits 1 s for
   `(other)`, which has to wait for the move when both take the same lock."
  [move other]
  (let [prune! db/prune-undo-log!
        second-result (promise)]
    (with-redefs [db/prune-undo-log! (fn [& args]
                                       (when-not (realized? second-result)
                                         (let [f (future (other))]
                                           (deliver second-result f)
                                           (deref f 1000 nil)))
                                       (apply prune! args))]
      (let [first-result (move)]
        [first-result (deref @second-result 10000 :stuck)]))))

(deftest one-of-two-moves-at-the-same-moment-is-refused-when-they-make-a-loop
  (when (db-up?)
    (with-statement-limit
      (fn []
        (let [u (user!) x (topic! u nil "X") y (topic! u nil "Y")
              ;; `move-topic!` answers nil for a refusal and for an error.
              results (in-the-middle-of-a-move #(db/reparent-topic! u x y) #(db/reparent-topic! u y x))]
          (is (= [true false] (mapv #(some? (:entry-id %)) results)) "the second move sees the first one")
          (is (= {x y y nil} (tree x y))))
        (testing "an undo is a move too"
          (let [u (user!) x (topic! u nil "X") y (topic! u nil "Y")
                _ (topic-move/move-topic! u x y)
                {:keys [entry-id]} (topic-move/move-topic! u x nil)
                [_ undone] (in-the-middle-of-a-move #(topic-move/move-topic! u y x)
                             #(undo/undo-entry! u entry-id))]
            (is (= {:ok? false :error "The old parent is now inside this topic. Move it out first."}
                   (select-keys undone [:ok? :error])))
            (is (= {x nil y x} (tree x y)))))))))

(defn- sqlstate
  "Run one statement. Returns the SQLSTATE of its error, or nil."
  [sql & params]
  (try
    (jdbc/execute! db/ds (into [sql] params))
    nil
    (catch org.postgresql.util.PSQLException e (.getSQLState e))))

(defn- place!
  "Write only the places `parents`, {topic parent}, in one statement and with no check."
  [parents]
  (sqlstate "UPDATE topics t SET parent_id = p.parent_id
             FROM unnest(?::bigint[], ?::bigint[]) p(id, parent_id) WHERE t.id = p.id"
    (into-array Long (keys parents)) (into-array Long (vals parents))))

(deftest the-database-refuses-a-topic-inside-itself
  (when (db-up?)
    (with-statement-limit
      (fn []
        (let [{:keys [u a b g]} (library)]
          (is (= "TL001" (place! {a a}) (place! {a b}) (place! {a g})) "a loop of one, two and three topics")
          (is (= "TL001" (sqlstate "INSERT INTO topics (id, user_id, parent_id, title) SELECT n, ?, n, 'T'
                                    FROM (SELECT max(id) + 1000 AS n FROM topics) m" u))
            "a new topic inside itself")
          (is (= {a nil b a g b} (tree a b g)))
          (testing "a change of places in one statement is not a loop"
            (is (nil? (place! {a b, b nil})))
            (is (= {a b b nil g b} (tree a b g)))
            (is (= {b 3} (into {} (map (juxt :root_topic_id :total_items))
                           (jdbc/execute! db/ds ["SELECT root_topic_id, total_items FROM document_summaries
                                                  WHERE root_topic_id = ANY(?)" (long-array [a b])] opts)))
              "B is the only document, and it holds the three topics")))))))

;; ── A topic that moved into a deleted document (plans/sync-correctness ticket 05) ───

(deftest a-move-into-a-deleted-document-changes-nothing
  ;; Another tab can still show the deleted document.
  (when (db-up?)
    (let [{:keys [u a b g]} (library)
          d (topic! u nil "D")]
      (staged-delete/stage-deletion! u d true)
      (is (nil? (topic-move/move-topic! u b d)))
      (is (nil? (topic-move/move-topic! u b (topic! u (topic! u d "new in D") "in the new one"))))
      (is (= {a nil b a g b} (tree a b g)))
      (is (= #{"in A" "in B" "in G"} (cards-of a)))
      (testing "and the same for a move of a deleted topic"
        (staged-delete/stage-deletion! u b true)
        (is (nil? (topic-move/move-topic! u g a)))
        (is (= {b a g b} (tree b g)))))))

(deftest the-undo-of-a-move-waits-for-the-undo-of-the-delete
  (when (db-up?)
    (doseq [[deleted move-and-delete!]
            [["the old document" (fn [{:keys [u a b]}]
                                   (let [move (topic-move/move-topic! u b nil)]
                                     [move (staged-delete/stage-deletion! u a true)]))]
             ["the topic, with its new document" (fn [{:keys [u b]}]
                                                   (let [d (topic! u nil "D")
                                                         move (topic-move/move-topic! u b d)]
                                                     [move (staged-delete/stage-deletion! u d true)]))]]]
      (testing deleted
        (let [{:keys [u a b g] :as l} (library)
              [move delete] (move-and-delete! l)
              before (tree a b g)
              undo! #(select-keys (undo/undo-entry! u (:entry-id %)) [:ok? :error])]
          (is (= {:ok? false :error "Undo the delete of the document first."} (undo! move)))
          (is (= before (tree a b g)) "nothing changed")
          (is (= {:ok? true} (undo! delete)))
          (is (= {:ok? true} (undo! move)) "after that, the undo of the move works")
          (is (= {a nil b a g b} (tree a b g)))
          (purge! u)
          (is (= #{"in A" "in B" "in G"} (cards-of a))))))))

(deftest the-purge-keeps-a-topic-that-a-sync-moved-into-a-deleted-document
  (when (db-up?)
    (doseq [place ["the document" "a child topic of it" "a topic that is new in it"]]
      (testing (str "into " place)
        (let [{:keys [u a b g in-b]} (library)
              d (topic! u nil "D") child (topic! u d "child")
              _ (staged-delete/stage-deletion! u d true)
              added (topic! u d "new in D")
              edited (edited-at in-b)
              topic-edited #(:mtime (one "SELECT mtime FROM topics WHERE id = ?" b))]
          (one "UPDATE topics SET user_id = NULL WHERE id = ?" b)
          ;; The other peer does not know of the delete, so an apply can write this place.
          (place! {b ({"the document" d "a child topic of it" child} place added)})
          (let [before (topic-edited)]
            (purge! u)
            (is (= {a nil b nil g b} (tree a b g d child added)) "B is a document, and G is still in it")
            (is (= #{"in B" "in G"} (cards-of b)))
            (is (db/owns-topic? u b))
            (is (= [before edited] [(topic-edited) (edited-at in-b)])
              "the purge is not an edit, so it cannot win over one in sync")))))))

(deftest what-is-new-in-a-deleted-document-goes-with-it
  (when (db-up?)
    (let [u (user!) d (topic! u nil "D")
          {:keys [entry-id]} (staged-delete/stage-deletion! u d true)
          page (fn [n] (:id (one "INSERT INTO topics (user_id, parent_id, title, kind, page_number)
                                  VALUES (?, ?, 'page', 'page', ?) RETURNING id" u d n)))
          first-page (page 1)
          section (topic! u d "new in D") inside (topic! u section "new in the section")]
      (testing "but it is there again when the user takes the delete back"
        (is (:ok? (undo/undo-entry! u entry-id)))
        (is (= {d nil first-page d section d inside section} (tree d first-page section inside))))
      (staged-delete/stage-deletion! u d true)
      (let [later (topic! u inside "new after the second delete")
            ;; An import that was open during the delete does not see it.
            open-page (page 2)]
        (one "UPDATE topics SET new_in_delete_id = NULL WHERE id = ?" open-page)
        (purge! u)
        (is (= {} (tree d first-page section inside later open-page)))))))

(deftest the-files-of-an-import-go-with-the-deleted-repository
  ;; An import of a repository is one long transaction. When it was open during the
  ;; delete, neither the delete nor the trigger could mark its files.
  (when (db-up?)
    (let [{:keys [u a b g]} (library)
          node (fn [parent kind path]
                 (:id (one "INSERT INTO topics (user_id, parent_id, title, kind, repo_path)
                            VALUES (?, ?, ?, ?, ?) RETURNING id" u parent (str kind) kind path)))
          repo (node nil "repo" nil)
          file (node (node repo "commit" nil) "code" "core.clj")]
      (staged-delete/stage-deletion! u repo true)
      (let [commit (node repo "commit" nil) dir (node commit "dir" "src")
            files [(node commit "code" "README.md") (node dir "code" "src/a.clj")]]
        (one "UPDATE topics SET new_in_delete_id = NULL WHERE id = ANY(?)" (long-array (into [commit dir] files)))
        (testing "but a file that the user moved stays"
          (one "UPDATE topics SET staged_delete_id = NULL WHERE id = ?" file)
          (place! {b dir, file b}))
        (purge! u)
        (is (= {a nil b nil g b file b} (apply tree a b g file repo commit dir files)))))))

(deftest a-new-topic-that-moved-out-of-a-deleted-document-stays
  ;; The other peer still shows the document, so the user can add a topic and move it out.
  (when (db-up?)
    (let [u (user!) d (topic! u nil "D")]
      (staged-delete/stage-deletion! u d true)
      (let [n (topic! u d "N") inside (topic! u n "in N")]
        (place! {n nil})
        (purge! u)
        (is (= {n nil inside n} (tree d n inside)))))))

(deftest a-topic-that-the-user-deleted-later-keeps-its-own-undo
  (when (db-up?)
    (let [{:keys [u a b g]} (library) d (topic! u nil "D")]
      (staged-delete/stage-deletion! u d true)
      (let-the-undo-window-pass! u)
      (let [{:keys [entry-id]} (staged-delete/stage-deletion! u b true)]
        (place! {b d})
        (db/purge-staged-documents!)
        (is (= {a nil b nil g b} (tree a b g d)))
        (is (:ok? (undo/undo-entry! u entry-id)))
        (is (= #{"in B" "in G"} (cards-of b)))))))

;; ── A topic that moved out of a deleted document (plans/sync-correctness ticket 10) ───

(defn- file!
  "A PDF of 4 bytes on `topic`, which counts for the storage of `u`."
  [u topic]
  (jdbc/execute! db/ds ["INSERT INTO topic_files (topic_id, mime_type, file_size, file_data)
                         VALUES (?, 'application/pdf', 4, ?)" topic (.getBytes "%PDF")])
  (one "UPDATE users SET usage_bytes = usage_bytes + 4 WHERE id = ?" u))

(defn- used-bytes [u] (:usage_bytes (one "SELECT usage_bytes FROM users WHERE id = ?" u)))

(defn- delete-both!
  "Delete document `a`, and then document `d`. A sync then moves topic `b` from `a` into `d`.
   Returns the undo entries of the two deletes."
  [{:keys [u a b]} d]
  (let [entries (mapv #(:entry-id (staged-delete/stage-deletion! u % true)) [a d])]
    (place! {b d})
    entries))

(deftest the-purge-keeps-a-topic-whose-new-document-came-back
  (when (db-up?)
    (let [{:keys [u a b g in-b in-g] :as l} (library)
          d (topic! u nil "D")
          seconds #(quot (.getTime ^java.util.Date (edited-at %)) 1000)
          edited (seconds in-b)]
      (run! #(file! u %) [a g d])
      (let [[_ entry-d] (delete-both! l d)]
        (is (= 0 (used-bytes u)))
        (is (:ok? (undo/undo-entry! u entry-d)))
        (is (= 4 (used-bytes u)) "the undo of the delete of D gives back the file of D only")
        (purge! u))
      (is (= {d nil b d g b} (tree a b g d)))
      (is (nil? (:staged_delete_id (one "SELECT staged_delete_id FROM topics WHERE id = ?" g))))
      (is (= #{"in B" "in G"} (cards-of d)))
      (is (= 2 (counted d)))
      (is (= [["old in B"] ["old in G"]] (mapv #(history u %) [in-b in-g])))
      (is (= 8 (used-bytes u)) "the file of G counts again")
      (is (= edited (seconds in-b)) "the purge is not an edit, so it cannot win over one in sync"))))

(deftest a-deleted-topic-goes-also-when-its-new-document-goes-first
  (when (db-up?)
    (doseq [undo? [false true]]
      (testing (if undo? "and the undo of its delete brings it back" "with no undo")
        (let [{:keys [u a b g] :as l} (library)
              d (topic! u nil "D")]
          (run! #(file! u %) [a g])
          (let [[entry-a entry-d] (delete-both! l d)]
            (one "UPDATE undo_log SET occurred_at = now() - interval '25 hours' WHERE id = ?" entry-d)
            (db/purge-staged-documents!)
            (is (= {a nil b nil g b} (tree a b g d)))
            (when undo? (is (:ok? (undo/undo-entry! u entry-a)))))
          (purge! u)
          (is (= (if undo? {a nil b nil g b} {}) (tree a b g d)))
          (is (= (if undo? [#{"in A"} #{"in B" "in G"}] [#{} #{}]) (map cards-of [a b])))
          (is (= (if undo? 8 0) (used-bytes u))))))))

(deftest the-purge-keeps-a-topic-in-a-topic-that-moved-into-a-deleted-document
  ;; The purge of D takes M out of it. So the new place of B, in M, is live.
  (when (db-up?)
    (let [{:keys [u b g] :as l} (library)
          d (topic! u nil "D") m (topic! u nil "M")]
      (delete-both! l d)
      (place! {m d, b m})
      (purge! u)
      (is (= {m nil b m g b} (tree m b g d)))
      (is (= #{"in B" "in G"} (cards-of m))))))

(deftest what-moved-into-a-topic-that-moved-out-stays-in-it
  (when (db-up?)
    (let [{:keys [u a b g]} (library)
          m (topic! u nil "M")]
      (staged-delete/stage-deletion! u a true)
      (place! {b nil, m g})
      (purge! u)
      (is (= {b nil g b m g} (tree a b g m))))))

(deftest a-topic-that-the-user-deleted-itself-goes-also-after-a-move
  (when (db-up?)
    (testing "alone"
      (let [{:keys [u a b g]} (library)]
        (staged-delete/stage-deletion! u b true)
        (place! {b nil})
        (purge! u)
        (is (= {a nil} (tree a b g)))))
    (testing "and then the document that it is in"
      (let [{:keys [u a b g]} (library)]
        (staged-delete/stage-deletion! u b true)
        (staged-delete/stage-deletion! u a true)
        (place! {b nil})
        (purge! u)
        (is (= {} (tree a b g)))))
    (testing "in one delete with a document, and then into the topic that moved out"
      (let [{:keys [u a b g]} (library)
            x (topic! u nil "X")]
        (staged-delete/stage-deletions! u [a x])
        (place! {b nil, x b})
        (purge! u)
        (is (= {b nil g b} (tree a b g x)))))))

(deftest a-delete-keeps-an-earlier-delete-of-a-topic-in-the-document
  (when (db-up?)
    (let [{:keys [u a b g]} (library)
          _ (run! #(file! u %) [a b g])
          b-entry (:entry-id (staged-delete/stage-deletion! u b true))
          a-entry (:entry-id (staged-delete/stage-deletion! u a true))
          deleted #(set (map :id (jdbc/execute! db/ds ["SELECT id FROM topics WHERE id = ANY(?) AND staged_delete_id IS NOT NULL"
                                                       (long-array [a b g])]
                                   {:builder-fn rs/as-unqualified-maps})))]
      (is (= 0 (used-bytes u)))
      (is (:ok? (undo/undo-entry! u a-entry)))
      (is (= #{b g} (deleted)) "the undo of the second delete does not touch the first one")
      (is (= 4 (used-bytes u)))
      (is (:ok? (undo/undo-entry! u b-entry)))
      (is (= #{} (deleted)))
      (is (= #{"in A" "in B" "in G"} (cards-of a)))
      (is (= 12 (used-bytes u)) "each file counts once"))))

(deftest the-undo-of-a-delete-in-a-deleted-document-waits-for-the-document
  ;; Else the topic is not deleted, but the tree does not show it, and Learn does.
  (when (db-up?)
    (let [{:keys [u a b g]} (library)
          b-entry (:entry-id (staged-delete/stage-deletion! u b true))
          a-entry (:entry-id (staged-delete/stage-deletion! u a true))]
      (is (= {:ok? false :success false :error "Undo the delete of the document first."} (undo/undo-entry! u b-entry)))
      (is (= #{} (cards-of a)))
      (is (:ok? (undo/undo-entry! u a-entry)))
      (is (:ok? (undo/undo-entry! u b-entry)))
      (is (= #{"in A" "in B" "in G"} (cards-of a)))
      (is (= {a nil b a g b} (tree a b g))))))

(deftest a-second-delete-of-the-same-topic-has-an-undo-that-works
  ;; Another tab can still show the topic, and delete it again.
  (when (db-up?)
    (let [{:keys [u a b g]} (library)
          _ (run! #(file! u %) [a g])
          [first-entry second-entry] (mapv :entry-id (repeatedly 2 #(staged-delete/stage-deletion! u a true)))
          mark #(:staged_delete_id (one "SELECT staged_delete_id FROM topics WHERE id = ?" %))]
      (is (:ok? (undo/undo-entry! u second-entry)))
      (is (= [nil nil nil] (map mark [a b g])))
      (is (:ok? (undo/undo-entry! u first-entry)))
      (is (= #{"in A" "in B" "in G"} (cards-of a)))
      (is (= 8 (used-bytes u))))))

(deftest the-undo-of-a-card-delete-says-when-the-topic-is-gone
  (when (db-up?)
    (let [{:keys [u a b in-b]} (library)
          {:keys [undo-id]} (cards/delete-card-row! u [in-b])]
      (one "DELETE FROM topics WHERE id = ? RETURNING id" b)
      (is (= {:ok? false :success false :error "Undo failed"} (undo/undo-entry! u undo-id)))
      (is (= #{"in A"} (cards-of a))))))

(deftest each-kind-of-card-comes-back-after-a-delete
  ;; These columns need a type of their own in the snapshot. One that has none stops the undo.
  (when (db-up?)
    (let [{:keys [u a in-b]} (library)
          card #(one "SELECT overlapping::text, io_fields::text, anki_conflict_at, mtime FROM flashcards WHERE id = ?" in-b)]
      (one "UPDATE flashcards SET overlapping = '{\"items\": [\"a\"]}', io_fields = '{\"header\": \"h\"}',
                                  anki_conflict_at = '2026-01-02 03:04:05' WHERE id = ?" in-b)
      (let [before (dissoc (card) :mtime)
            {:keys [entry-id]} (staged-delete/stage-deletion! u a true)]
        (is (:ok? (undo/undo-entry! u entry-id)))
        (is (= #{"in A" "in B" "in G"} (cards-of a)))
        (is (= (dissoc before :anki_conflict_at) (dissoc (card) :mtime :anki_conflict_at)))
        (is (nil? (:anki_conflict_at (card))) "the undo takes the link to Anki away, and the conflict is a part of it")))))
