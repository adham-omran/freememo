(ns freememo.sync-moves-test
  "A topic that moved out of a deleted document stays on both peers
   (plans/moved-topic-data-loss, plans/electron-local-db-sync.md 2.3).

   Each test works offline on this desktop, as the app does: it moves with
   `topic-move/move-topic!`, and deletes with the staged delete and the purge.
   Then it runs one sync against a real server.

   Opt-in, with the setup of `sync-crash-test`: a server JVM on
   SYNC_E2E_ORIGIN over SERVER_DB_NAME, and this JVM as a desktop
   (FREEMEMO_PEER=desktop) on a fresh DB_NAME."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.article-split :as article-split]
            [freememo.db :as db]
            [freememo.desktop-auth :as auth]
            [freememo.desktop-link :as link]
            [freememo.peer :as peer]
            [freememo.staged-delete :as staged-delete]
            [freememo.sync-client :as client]
            [freememo.topic-move :as topic-move]
            [freememo.undo :as undo]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})
(def ^:private origin (System/getenv "SYNC_E2E_ORIGIN"))

(def ^:private server-ds
  (delay (jdbc/get-datasource {:dbtype "postgresql" :host (or (System/getenv "DB_HOST") "localhost")
                               :port (parse-long (or (System/getenv "DB_PORT") "5432"))
                               :dbname (System/getenv "SERVER_DB_NAME")
                               :user "cardmaker" :password (or (System/getenv "DB_PASSWORD") "dev")})))

(defn- one [ds sql & ps] (jdbc/execute-one! ds (into [sql] ps) opts))
(defn- all [ds sql & ps] (jdbc/execute! ds (into [sql] ps) opts))

(def ^:private desktop-user
  "The account of this desktop. One desktop holds one account, so the tests
   share it, and each test makes its own documents."
  (delay
    (let [s @server-ds
          u (:id (one s "INSERT INTO users (username) VALUES (?) RETURNING id" (str "moves-" (System/nanoTime))))
          token (str "moves-token-" u)
          tok (:id (one s "INSERT INTO desktop_tokens (user_id, token_hash) VALUES (?, ?) RETURNING id"
                     u (auth/sha256-hex token)))
          block (auth/allocate-block! s u tok)]
      (one s "INSERT INTO desktop_accounts (user_id, scm) VALUES (?, md5(random()::text)) RETURNING user_id" u)
      (db/setup-schema)
      (one db/ds "INSERT INTO users (id, username) VALUES (?, 'moves') RETURNING id" u)
      (one db/ds "INSERT INTO sync_state (singleton, user_id, server_origin) VALUES (true, ?, ?) RETURNING user_id" u origin)
      (one db/ds "INSERT INTO local_id_blocks VALUES (?, ?, ?) RETURNING block_start" (:start block) (:end block) (:start block))
      (link/configure! {:origin origin :token token :user-id u})
      ;; The first sync needs an empty desktop.
      (client/sync-now!)
      u)))

(defn- e2e? [] (and origin (peer/desktop?)))

(defn- topic! [parent title]
  (:topics/id (db/create-topic! {:user-id @desktop-user :parent-id parent :title title})))

(defn- card!
  "A card in `topic` with one earlier version."
  [topic question]
  (let [root (db/get-root-topic-id topic)
        id (:id (one db/ds "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                            VALUES (?, ?, ?, 'a', 'basic') RETURNING id" topic root question))]
    (one db/ds "INSERT INTO card_versions (root_topic_id, scope_type, scope_id, kind, question, answer)
                VALUES (?, 'card', ?, 'basic', ?, 'a') RETURNING id" root id (str "old " question))
    id))

(defn- synced-library!
  "Document A with topic B, and B with topic G, each with one card, on both peers."
  []
  (let [a (topic! nil "A") b (topic! a "B") g (topic! b "G")
        ids {:a a :b b :g g :in-a (card! a "in A") :in-b (card! b "in B") :in-g (card! g "in G")}]
    (is (= :idle (:state (client/sync-now!))) "the library is on both peers")
    ids))

(def ^:private article "<p>Intro</p><h2>One</h2><p>First</p><h2>Two</h2><p>Second</p>")

(defn- delete-for-good!
  "Delete a topic as the user does, and let the undo window pass."
  [topic]
  (staged-delete/stage-deletion! @desktop-user topic true)
  (jdbc/execute! db/ds ["UPDATE undo_log SET occurred_at = now() - interval '13 hours'
                         WHERE action_type = 'delete-document'"])
  (db/purge-staged-documents!))

(defn- sync! []
  (let [status (client/sync-now!)]
    (is (= :idle (:state status)) (str "the sync completes: " (:error status)))
    (is (not (:full-sync-required status)) "both peers hold the same rows")))

(defn- take-conflicts!
  "The rows of the conflict report, and clear it for the next test."
  []
  (let [rows (all db/ds "SELECT table_name, row_key->>'id' AS id FROM sync_conflicts ORDER BY 1, 2")]
    (jdbc/execute! db/ds ["DELETE FROM sync_conflicts"])
    (mapv (juxt :table_name (comp parse-long :id)) rows)))

(defn- on-both
  "What `f` reads on the desktop, when the server reads the same. Otherwise both."
  [f]
  (let [desktop (f db/ds) server (f @server-ds)]
    (if (= desktop server) desktop {:desktop desktop :server server})))

(defn- tree [& ids]
  (on-both (fn [ds] (into {} (map (juxt :id :parent_id))
                      (all ds "SELECT id, parent_id FROM topics WHERE id = ANY(?)" (long-array ids))))))

(defn- roots [& ids]
  (on-both (fn [ds] (into {} (map (juxt :id :root_topic_id))
                      (all ds "SELECT id, root_topic_id FROM flashcards WHERE id = ANY(?)" (long-array ids))))))

(defn- version-roots [& ids]
  (on-both (fn [ds] (into {} (map (juxt :scope_id :root_topic_id))
                      (all ds "SELECT scope_id, root_topic_id FROM card_versions
                               WHERE scope_type = 'card' AND scope_id = ANY(?)" (long-array ids))))))

(deftest a-topic-that-moved-out-of-a-deleted-document-stays-on-both-peers
  (when (e2e?)
    (let [{:keys [a b g in-a in-b in-g]} (synced-library!)]
      (topic-move/move-topic! @desktop-user b nil)
      (delete-for-good! a)
      (sync!)
      (is (= {b nil g b} (tree a b g)) "B is a document, G is still in it, and A is gone")
      (is (= {in-b b in-g b} (roots in-a in-b in-g)) "the cards of B and G are there")
      (is (= {in-b b in-g b} (version-roots in-a in-b in-g)) "with their history")
      (is (= [] (take-conflicts!)) "and the conflict report is empty"))))

(deftest a-topic-that-moved-into-a-new-document-stays-on-both-peers
  (when (e2e?)
    (let [{:keys [a b g in-b in-g]} (synced-library!)
          source (:id (one db/ds "INSERT INTO sources (user_id, csl_type, title) VALUES (?, 'book', 'new here') RETURNING id" @desktop-user))
          n (topic! nil "N")]
      (topic-move/move-topic! @desktop-user b n)
      (one db/ds "UPDATE topics SET source_id = ? WHERE id = ? RETURNING id" source b)
      (delete-for-good! a)
      ;; One row in each batch, and N last. So the server gets B before it knows N.
      (with-redefs-fn {#'client/batches (fn [rows] (map vector (sort-by #(= {"id" n} (get % "k")) rows)))}
        sync!)
      (is (= {n nil b n g b} (tree a n b g)) "B is in the new document")
      (is (= {in-b n in-g n} (roots in-b in-g)) "and so are its cards")
      (is (= {in-b n in-g n} (version-roots in-b in-g)) "with their history")
      (is (= [] (take-conflicts!)) "the conflict report is empty"))))

(deftest a-topic-that-a-split-undo-keeps-stays-on-both-peers
  (when (e2e?)
    (let [options {:mode :headings}
          source (:topics/id (db/create-topic! {:user-id @desktop-user :parent-id nil :title "Article"
                                                :content article}))
          preview (article-split/preview @desktop-user source options)
          {:keys [undo-id] :as split} (article-split/create-topics! @desktop-user source
                              {:source-version (:source-version preview) :options options :selected-indices [0]})
          section (:id (one db/ds "SELECT id FROM topics WHERE parent_id = ?" source))
          k (topic! section "K") l (topic! k "L")
          in-k (card! k "in K") in-l (card! l "in L")]
      (is (= 1 (:created split)))
      (sync!)
      (is (:success (undo/undo-entry! @desktop-user undo-id)))
      (sync!)
      (is (= {source nil k source l k} (tree source section k l)) "K is in the article, and the section is gone")
      (is (= {in-k source in-l source} (roots in-k in-l)) "the cards of K and L are there")
      (is (= {in-k source in-l source} (version-roots in-k in-l)) "with their history")
      (is (= [] (take-conflicts!)) "the conflict report is empty"))))

(deftest a-moved-card-can-take-the-text-of-a-deleted-card
  (when (e2e?)
    (let [{:keys [a b g in-b in-g]} (synced-library!)
          y (card! b "Y")]
      (sync!)
      (topic-move/move-topic! @desktop-user b nil)
      (one db/ds "DELETE FROM flashcards WHERE id = ? RETURNING id" in-b)
      (one db/ds "UPDATE flashcards SET question = 'in B' WHERE id = ? RETURNING id" y)
      (delete-for-good! a)
      (sync!)
      (is (= {b nil g b} (tree a b g)))
      (is (= {y b in-g b} (roots in-b y in-g)) "Y is there, and the deleted card is gone")
      (is (= "in B" (on-both #(:question (one % "SELECT question FROM flashcards WHERE id = ?" y)))) "with its new text")
      (is (= [] (take-conflicts!)) "the conflict report is empty"))))

(deftest a-newer-edit-on-the-web-does-not-undo-the-move
  (when (e2e?)
    (let [{:keys [a b g in-a in-b in-g]} (synced-library!)]
      (topic-move/move-topic! @desktop-user b nil)
      (delete-for-good! a)
      (one @server-ds "UPDATE topics SET content = 'web' WHERE id = ? RETURNING id" b)
      (one @server-ds "UPDATE flashcards SET answer = 'web' WHERE id = ? RETURNING id" in-b)
      (sync!)
      (is (= {b nil g b} (tree a b g)) "B is a document, and G is still in it")
      (is (= {in-b b in-g b} (roots in-a in-b in-g)) "the cards of B and G are there")
      (is (= [] (take-conflicts!)) "the conflict report is empty"))))

(deftest a-delete-on-another-device-wins-over-a-move-and-an-edit
  (when (e2e?)
    (doseq [moment ["before this sync" "in the middle of this sync"]]
      (testing moment
        (let [{:keys [a b g in-b]} (synced-library!)
              other (synced-library!)
              delete-there! #(one @server-ds "DELETE FROM topics WHERE id = ? RETURNING id" a)
              send-moves! @#'client/send-moves!]
          (when (= moment "before this sync") (delete-there!))
          (topic-move/move-topic! @desktop-user b nil)
          (one db/ds "UPDATE flashcards SET question = 'edited here' WHERE id = ? RETURNING id" in-b)
          ;; This desktop also deletes a document, so the sync sends its moves first.
          (delete-for-good! (:a other))
          (with-redefs-fn {#'client/send-moves! (fn [base]
                                                  (when (= moment "in the middle of this sync") (delete-there!))
                                                  (send-moves! base))}
            sync!)
          (is (= {} (tree a b g)) "the delete wins (6.2)")
          (is (= {} (roots in-b)))
          (is (some #{["topics" b]} (take-conflicts!)) "and the conflict report has the moved topic"))))))
