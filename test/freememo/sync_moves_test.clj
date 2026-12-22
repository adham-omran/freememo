(ns freememo.sync-moves-test
  "This desktop deletes a document, and a topic of another place stays on both peers
   (plans/moved-topic-data-loss, plans/sync-correctness ticket 05,
   plans/electron-local-db-sync.md 2.3).

   Each test works offline on this desktop, as the app does: it moves with
   `topic-move/move-topic!`, and deletes with the staged delete and the purge.
   In the next tests, the web moves a topic into the document. In the last ones, the
   web moves a topic out of the document before the purge (ticket 10).
   Each sync runs against a real server. Opt-in: see `freememo.sync-e2e`."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.article-split :as article-split]
            [freememo.db :as db]
            [freememo.sync-client :as client]
            [freememo.sync-e2e
             :refer [all card! delete! delete-for-good! desktop-user e2e? file! grouped-cards
                     grouped-cards! is-kept! moved-to on-both on-the-web one purge! roots server-ds shown
                     sync! synced-library! take-conflicts! topic! tree two-documents! used-bytes
                     version-roots]]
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

;; ── The web moves a topic into a document that this desktop deletes (ticket 05) ──

(defn- web-move! [topic parent]
  (is (some? (on-the-web #(topic-move/move-topic! @desktop-user topic parent))) "the user can make this move"))

(defn- web-topic! [parent title]
  (:id (one @server-ds "INSERT INTO topics (user_id, parent_id, title) VALUES (?, ?, ?) RETURNING id"
         @desktop-user parent title)))

(deftest a-topic-that-the-web-moved-into-a-deleted-document-goes-back
  (when (e2e?)
    (doseq [place ["the document" "a child topic of it" "a topic that is new in it"]
            edited ["nobody" "this desktop" "the web"]]
      (testing (str "into " place ", edited by " edited)
        (let [{:keys [a b g o c in-b in-g]} (two-documents!)
              added (web-topic! o "new in O")]
          (when (= edited "this desktop")
            (one db/ds "UPDATE topics SET content = 'edited' WHERE id = ? RETURNING id" b))
          (web-move! b ({"the document" o "a child topic of it" c} place added))
          (when (= edited "the web")
            (one @server-ds "UPDATE topics SET content = 'edited' WHERE id = ? RETURNING id" b))
          (delete-for-good! o)
          (sync!)
          (is (= {a nil b a g b} (tree a b g o c added)) "B is in A again, and G is still in it")
          (is (= {in-b a in-g a} (roots in-b in-g)))
          (is (= {in-b a in-g a} (version-roots in-b in-g)))
          (when-not (= edited "nobody")
            (is (contains? (on-both (fn [ds] (into #{} (map :content)
                                               (all ds "SELECT content FROM topics WHERE id = ?
                                                        UNION SELECT content FROM topic_versions WHERE topic_id = ?" b b))))
                  "edited")
              "the edit is in the topic or in its history"))
          (is (= [] (take-conflicts!))))))))

(deftest the-cards-go-back-when-the-deleted-topic-is-in-a-document-that-stays
  (when (e2e?)
    (let [{:keys [a b g o c in-b in-g in-o]} (two-documents!)]
      (web-move! b c)
      (delete-for-good! c)
      (sync!)
      (is (= {a nil b a g b o nil} (tree a b g o c)))
      (is (= {in-b a in-g a in-o o} (roots in-b in-g in-o)))
      (is (= {in-b a in-g a} (version-roots in-b in-g)))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-whose-old-place-is-inside-it-goes-to-the-top-level
  (when (e2e?)
    (let [{:keys [a b g o in-a in-b in-g]} (two-documents!)]
      (web-move! b o)
      (web-move! a b)
      (delete-for-good! o)
      (sync!)
      (is (= {b nil a b g b} (tree a b g o)))
      (is (= {in-a b in-b b in-g b} (roots in-a in-b in-g)))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-that-the-web-moved-inside-the-kept-tree-keeps-its-new-place
  (when (e2e?)
    (let [{:keys [a b g o]} (two-documents!)
          section (web-topic! b "new in B")]
      (web-move! g section)
      (web-move! b o)
      (delete-for-good! o)
      (sync!)
      (is (= {a nil b a section b g section} (tree a b g section o)))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-stays-when-each-peer-deletes-one-of-its-two-documents
  (when (e2e?)
    (let [{:keys [a b g o in-b in-g]} (two-documents!)]
      (web-move! b o)
      (one @server-ds "DELETE FROM topics WHERE id = ? RETURNING id" a)
      (delete-for-good! o)
      (sync!)
      (is (= {b nil g b} (tree a b g o)))
      (is (= {in-b b in-g b} (roots in-b in-g)))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-stays-when-a-long-transaction-holds-back-the-delete-of-its-old-document
  (when (e2e?)
    (let [{:keys [a b g o in-b in-g]} (two-documents!)]
      (one db/ds "UPDATE topics SET user_id = NULL WHERE id = ? RETURNING id" b)
      (web-move! b o)
      (delete-for-good! o)
      (with-open [long-one (jdbc/get-connection @server-ds)]
        (jdbc/with-transaction [tx long-one]
          (one tx "SELECT pg_current_xact_id()::text")
          ;; So this desktop does not know that A, the place of B here, is gone.
          (one @server-ds "DELETE FROM topics WHERE id = ? RETURNING id" a)
          (sync!)))
      (sync!)
      (is (= {b nil g b} (tree a b g o)))
      (is (= {in-b b in-g b} (roots in-b in-g)))
      (is (= @desktop-user (on-both #(:user_id (one % "SELECT user_id FROM topics WHERE id = ?" b)))))
      (is (= [] (take-conflicts!))))))

(deftest the-delete-wins-when-this-desktop-also-deleted-the-old-document
  (when (e2e?)
    (let [{:keys [a b g o in-b]} (two-documents!)]
      (web-move! b o)
      (delete-for-good! o)
      (delete-for-good! a)
      (sync!)
      (is (= {} (tree a b g o)))
      (is (= {} (roots in-b))))))

(deftest a-topic-that-the-web-moved-in-during-the-undo-window-stays
  (when (e2e?)
    (doseq [deleted ["a document" "a topic in a document that stays"]
            end ["the purge" "the undo of the delete"]]
      (testing (str deleted ", then " end)
        (let [{:keys [a b g o c in-b in-g]} (two-documents!)
              document? (= deleted "a document")
              place (if document? o c)
              entry (delete! place)
              added (web-topic! place "new in the deleted topic")]
          (web-move! b place)
          (sync!)
          (is (= {a nil b place g b added place} (tree a b g added)))
          (when (= end "the undo of the delete")
            (is (:ok? (undo/undo-entry! @desktop-user entry))))
          (purge!)
          (sync!)
          (is (= (if (= end "the purge") {a nil b nil g b} {a nil b place g b added place}) (tree a b g added)))
          (let [root (if (= end "the purge") b o)]
            (is (= {in-b root in-g root} (roots in-b in-g)))
            (is (= {in-b root in-g root} (version-roots in-b in-g))))
          (is (= [] (take-conflicts!))))))))

;; ── The web moves a topic out of a document that this desktop deleted, before the purge (ticket 10) ──

(deftest a-topic-that-the-web-moves-out-during-the-undo-window-stays
  (when (e2e?)
    (doseq [sync-between? [false true]
            place [:top-level :document :new-document]
            other-deletes [#{} #{:here} #{:web} #{:here :web}]]
      (testing (str (when sync-between? "a sync, then ") "a move to " place ", other documents deleted: " other-deletes)
        (let [{:keys [a b g o] :as library} (two-documents!)
              others (into {} (map (juxt identity (fn [_] (:a (synced-library!))))) other-deletes)]
          (delete! a)
          (when sync-between? (sync!))
          (let [place (case place :top-level nil :document o :new-document (web-topic! nil "N"))]
            (web-move! b place)
            ;; Only these deletes are final, so their graves go in the sync that brings the move.
            (doseq [[peer document] others]
              (one (if (= :web peer) @server-ds db/ds) "DELETE FROM topics WHERE id = ? RETURNING id" document))
            (sync!)
            (is (= #{b g} (shown db/ds a b g)) "this desktop shows B again before the purge")
            (is (= [] (take-conflicts!)))
            (purge!)
            (sync!)
            (is-kept! library place)
            (is (= [] (take-conflicts!)))))))))

(deftest the-undo-here-brings-back-the-document-without-the-moved-topic
  (when (e2e?)
    (let [{:keys [a b g in-a in-b in-g]} (synced-library!)
          _ (run! file! [a g])
          _ (sync!)
          used (used-bytes @server-ds)
          entry (delete! a)]
      (web-move! b nil)
      (sync!)
      (one db/ds "DELETE FROM flashcards WHERE id = ? RETURNING id" in-g)
      (is (:ok? (undo/undo-entry! @desktop-user entry)))
      (sync!)
      (is (= {a nil b nil g b} (tree a b g)))
      (is (= #{a b g} (shown db/ds a b g)))
      (is (= {in-a a in-b b} (roots in-a in-b in-g)) "a card that the user deleted since does not come back")
      (is (= used (used-bytes @server-ds)) "each file counts once")
      (is (= [] (take-conflicts!))))))

(deftest a-topic-that-was-deleted-itself-goes-also-after-a-move-on-the-web
  (when (e2e?)
    (let [{:keys [a b g o]} (two-documents!)]
      (delete! b)
      (web-move! b o)
      (sync!)
      (is (= #{a o} (shown db/ds a b g o)))
      (purge!)
      (sync!)
      (is (= {a nil o nil} (tree a b g o)))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-that-the-web-moves-into-another-deleted-document-goes-unless-the-user-undoes-that-delete
  (when (e2e?)
    (doseq [undo? [false true]]
      (testing (if undo? "with the undo" "with no undo")
        (let [{:keys [a b g o in-b in-g]} (two-documents!)
              _ (delete! a)
              entry (delete! o)]
          (web-move! b o)
          (sync!)
          (is (= #{} (shown db/ds a b g o)))
          (when undo? (is (:ok? (undo/undo-entry! @desktop-user entry))))
          (purge!)
          (sync!)
          (is (= (if undo? {o nil b o g b} {}) (tree a b g o)))
          (is (= (if undo? {in-b o in-g o} {}) (roots in-b in-g)))
          (is (= (if undo? {in-b o in-g o} {}) (version-roots in-b in-g)))
          (is (= [] (take-conflicts!))))))))

(deftest grouped-cards-of-a-topic-that-the-web-moves-out-come-back-with-their-group
  (when (e2e?)
    (doseq [sync-between? [false true]]
      (testing (when sync-between? "a sync between the delete and the move")
        (let [{:keys [a b] :as library} (synced-library!)
              cards (grouped-cards! b)
              _ (sync!)
              before (grouped-cards cards)]
          (delete! a)
          (when sync-between? (sync!))
          (web-move! b nil)
          (sync!)
          (purge!)
          (sync!)
          (is-kept! library nil)
          (is (= 4 (count (:cards before))))
          (is (= (moved-to before b) (grouped-cards cards)))
          (is (= [] (take-conflicts!))))))))
