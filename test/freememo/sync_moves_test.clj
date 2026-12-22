(ns freememo.sync-moves-test
  "A topic that moved out of a deleted document stays on both peers
   (plans/moved-topic-data-loss, plans/electron-local-db-sync.md 2.3).

   Each test works offline on this desktop, as the app does: it moves with
   `topic-move/move-topic!`, and deletes with the staged delete and the purge.
   Then it runs one sync against a real server. Opt-in: see `freememo.sync-e2e`."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.article-split :as article-split]
            [freememo.db :as db]
            [freememo.sync-client :as client]
            [freememo.sync-e2e
             :refer [all card! delete-for-good! desktop-user e2e? on-both on-the-web one roots server-ds
                     sync! synced-library! take-conflicts! topic! tree version-roots]]
            [freememo.topic-move :as topic-move]
            [freememo.undo :as undo]
            [next.jdbc :as jdbc]))

(def ^:private article "<p>Intro</p><h2>One</h2><p>First</p><h2>Two</h2><p>Second</p>")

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

(deftest a-card-that-the-web-added-to-a-moved-topic-stays
  (when (e2e?)
    (let [{:keys [a b g]} (synced-library!)
          added (:id (one @server-ds "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                                      VALUES (?, ?, 'from the web', 'a', 'basic') RETURNING id" b a))]
      (topic-move/move-topic! @desktop-user b nil)
      (delete-for-good! a)
      (sync!)
      (is (= {b nil g b} (tree a b g)))
      (is (= {added b} (roots added)) "the card is in B on both peers"))))

(deftest the-history-that-the-web-added-to-a-moved-card-stays
  (when (e2e?)
    (let [{:keys [a b g in-b in-g]} (synced-library!)]
      (on-the-web #(db/update-flashcard-versioned! @desktop-user in-b {:question "from the web"}))
      (topic-move/move-topic! @desktop-user b nil)
      (delete-for-good! a)
      (sync!)
      (is (= {b nil g b} (tree a b g)))
      (is (= {in-b b in-g b} (roots in-b in-g)))
      (is (= #{["old in B" b] ["in B" b] ["from the web" b]}
             (on-both #(into #{} (map (juxt :question :root_topic_id))
                         (all % "SELECT question, root_topic_id FROM card_versions
                                 WHERE scope_type = 'card' AND scope_id = ?" in-b))))
        "the text of before the web edit, and the web text that the newer move replaced")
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
          (with-redefs-fn {#'client/send-moves! (fn [& args]
                                                  (when (= moment "in the middle of this sync") (delete-there!))
                                                  (apply send-moves! args))}
            sync!)
          (is (= {} (tree a b g)) "the delete wins (6.2)")
          (is (= {} (roots in-b)))
          (is (some #{["topics" b]} (take-conflicts!)) "and the conflict report has the moved topic"))))))
