(ns freememo.sync-web-moves-test
  "The web deletes a document, and a topic of another place stays on both peers
   (plans/sync-correctness tickets 02 and 05, plans/electron-local-db-sync.md 2.3).

   The opposite direction of `freememo.sync-moves-test`. Each test deletes on a real
   server, as the web does, while this desktop is offline. The first tests move a
   topic out of the document on the web, and the next ones move a topic into it on
   this desktop. In the last tests, this desktop moves a topic out of the document
   before the purge (ticket 10). Opt-in: see `freememo.sync-e2e`."
  (:require [clojure.test :refer [deftest is testing]]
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

(defn- move-out-and-delete!
  "On the web, move topic `b` to `place` (nil: the top level), and delete document
   `a` for good."
  ([library] (move-out-and-delete! library nil))
  ([{:keys [a b]} place]
   (on-the-web #(topic-move/move-topic! @desktop-user b place))
   (one @server-ds "DELETE FROM topics WHERE id = ? RETURNING id" a)))

(defn- web-topic! [title]
  (:id (one @server-ds "INSERT INTO topics (user_id, title) VALUES (?, ?) RETURNING id" @desktop-user title)))

(defn- edit-card!
  "Save a new question, as the card page does. The old one goes to the history."
  [card question]
  (db/update-flashcard-versioned! @desktop-user card {:question question}))

(defn- question [card]
  (on-both #(:question (one % "SELECT question FROM flashcards WHERE id = ?" card))))

(defn- content [topic]
  (on-both #(:content (one % "SELECT content FROM topics WHERE id = ?" topic))))

(defn- old-questions [card]
  (on-both #(set (map :question (all % "SELECT question FROM card_versions
                                        WHERE scope_type = 'card' AND scope_id = ?" card)))))

(defn- edit-topic! [ds topic text]
  (one ds "UPDATE topics SET content = ? WHERE id = ? RETURNING id" text topic))

(deftest a-topic-that-the-web-moved-out-of-a-deleted-document-stays-on-both-peers
  (when (e2e?)
    (doseq [moment ["before this sync" "between the graves step and the download"]]
      (testing moment
        (let [{:keys [a b g in-a in-b in-g] :as library} (synced-library!)
              upload! @#'client/upload-step!
              before? (= moment "before this sync")]
          (when before? (move-out-and-delete! library))
          (with-redefs-fn {#'client/upload-step! (fn [& args]
                                                   (when-not before? (move-out-and-delete! library))
                                                   (apply upload! args))}
            sync!)
          (is (= {b nil g b} (tree a b g)) "B is a document, G is still in it, and A is gone")
          (is (= {in-b b in-g b} (roots in-a in-b in-g)) "the cards of B and G are there")
          (is (= {in-b b in-g b} (version-roots in-a in-b in-g)) "with their history")
          (is (= [] (take-conflicts!)) "and the conflict report is empty"))))))

(deftest a-file-of-the-moved-topic-stays-with-no-second-download
  (when (e2e?)
    (let [{:keys [a b g] :as library} (synced-library!)
          downloads (atom 0)
          download! @#'client/download-blob!
          file #(on-both (fn [ds] (some-> (one ds "SELECT file_data FROM topic_files WHERE topic_id = ?" %)
                                    :file_data String.)))]
      (jdbc/execute! db/ds ["INSERT INTO topic_files (topic_id, mime_type, file_size, file_data)
                             VALUES (?, 'application/pdf', 4, ?)" b (.getBytes "%PDF")])
      (sync!)
      (move-out-and-delete! library)
      (with-redefs-fn {#'client/download-blob! (fn [& args] (swap! downloads inc) (apply download! args))} sync!)
      (is (= {b nil g b} (tree a b g)))
      (is (= "%PDF" (file b)))
      (is (= 0 @downloads)))))

(deftest a-local-edit-in-the-moved-tree-is-not-lost
  (when (e2e?)
    ;; The move writes the cards of B and G on the web, but not the topic G.
    (doseq [newer ["desktop" "web"]]
      (testing (str "the write of the " newer " is newer")
        (let [{:keys [a b g in-b in-g] :as library} (synced-library!)]
          (when (= newer "desktop") (move-out-and-delete! library))
          (edit-topic! db/ds g "desktop, G")
          (edit-card! in-b "desktop, in B")
          (edit-card! in-g "desktop, in G")
          (when (= newer "web") (move-out-and-delete! library))
          (sync!)
          (is (= {b nil g b} (tree a b g)))
          (is (= "desktop, G" (content g)))
          (is (= {in-b b in-g b} (roots in-b in-g)))
          (doseq [[card before after] [[in-b "in B" "desktop, in B"] [in-g "in G" "desktop, in G"]]]
            (is (= (if (= newer "web") before after) (question card)))
            (is (= (cond-> #{(str "old " before) before} (= newer "web") (conj after)) (old-questions card))
              "each other text is in the history"))
          (is (= [] (take-conflicts!))))))))

(deftest a-local-edit-of-the-moved-topic-keeps-its-new-place
  (when (e2e?)
    (doseq [newer ["desktop" "web"]]
      (testing (str "the edit of the " newer " is newer")
        (let [{:keys [a b g in-b in-g] :as library} (synced-library!)
              older (if (= newer "web") "desktop" "web")
              web! #(do (edit-topic! @server-ds b "web") (move-out-and-delete! library))]
          (when (= newer "desktop") (web!))
          (edit-topic! db/ds b "desktop")
          (when (= newer "web") (web!))
          (sync!)
          (is (= {b nil g b} (tree a b g)))
          (is (= {in-b b in-g b} (roots in-b in-g)))
          (is (= newer (content b)))
          (is (= [older] (on-both #(mapv :content (all % "SELECT content FROM topic_versions WHERE topic_id = ?" b))))
            "the older text is in the history")
          (is (= [] (take-conflicts!))))))))

(deftest what-is-new-here-follows-its-topic
  (when (e2e?)
    (let [{:keys [a b g] :as library} (synced-library!)
          card (card! g "new in G")
          section (topic! g "new section")
          in-section (card! section "new in the section")
          in-a (topic! a "new in A")]
      (move-out-and-delete! library)
      (sync!)
      (is (= {b nil g b section g} (tree a b g section in-a)) "a new topic in the moved tree stays")
      (is (= {card b in-section b} (roots card in-section)) "and a new card too")
      (is (= {card b in-section b} (version-roots card in-section)))
      (is (= [["topics" in-a]] (take-conflicts!)) "a new topic in the deleted document is in the conflict report"))))

(deftest a-moved-card-can-have-the-text-of-a-card-that-the-web-deleted
  (when (e2e?)
    (let [{:keys [a b g in-b in-g] :as library} (synced-library!)
          y (card! b "Y")]
      (sync!)
      (one @server-ds "DELETE FROM flashcards WHERE id = ? RETURNING id" in-b)
      (on-the-web #(edit-card! y "in B"))
      (move-out-and-delete! library)
      (sync!)
      (is (= {b nil g b} (tree a b g)))
      (is (= {y b in-g b} (roots in-b y in-g)))
      (is (= "in B" (question y)))
      (is (= {y b in-g b} (version-roots in-b y in-g)))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-that-the-web-moved-into-a-new-document-stays
  (when (e2e?)
    (let [{:keys [a b g in-b in-g] :as library} (synced-library!)
          source (:id (one @server-ds "INSERT INTO sources (user_id, csl_type, title) VALUES (?, 'book', 'new on the web')
                                       RETURNING id" @desktop-user))
          f (web-topic! "F")]
      (one @server-ds "UPDATE topics SET source_id = ? WHERE id = ? RETURNING id" source b)
      (move-out-and-delete! library f)
      (sync!)
      (is (= {f nil b f g b} (tree a f b g)))
      (is (= {in-b f in-g f} (roots in-b in-g)))
      (is (= {in-b f in-g f} (version-roots in-b in-g)))
      (is (= [] (take-conflicts!))))))

(deftest a-new-document-on-a-later-page-is-found
  (when (e2e?)
    (let [{:keys [a b g in-b in-g] :as library} (synced-library!)
          ;; A page has 500 rows in id order, so the new document comes after the moved topic.
          f (+ b 500600)]
      (jdbc/execute! @server-ds ["INSERT INTO topics (id, user_id, title)
                                  SELECT n, ?, 'page filler' FROM generate_series(?::bigint, ?::bigint) n"
                                 @desktop-user (+ b 500000) f])
      (move-out-and-delete! library f)
      (sync!)
      (is (= {f nil b f g b} (tree a f b g)))
      (is (= {in-b f in-g f} (roots in-b in-g)))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-with-no-owner-of-its-own-stays
  (when (e2e?)
    (let [{:keys [a b g in-b in-g] :as library} (synced-library!)
          added (delay (card! b "new in B"))]
      (one db/ds "UPDATE topics SET user_id = NULL WHERE id = ? RETURNING id" b)
      (sync!)
      (edit-topic! db/ds b "desktop")
      @added
      (move-out-and-delete! library)
      (sync!)
      (is (= {b nil g b} (tree a b g)))
      (is (= {in-b b in-g b @added b} (roots in-b in-g @added)))
      (is (= @desktop-user (on-both #(:user_id (one % "SELECT user_id FROM topics WHERE id = ?" b)))))
      (is (= [] (take-conflicts!))))))

(deftest a-long-transaction-that-holds-the-move-back-loses-nothing
  (when (e2e?)
    (let [{:keys [a b g in-b in-g]} (synced-library!)]
      ;; The delete starts first, then the long transaction, and then the move. So the
      ;; server sends the grave of A in this sync, but not the move of B.
      (with-open [deleter (jdbc/get-connection @server-ds)
                  long-one (jdbc/get-connection @server-ds)]
        (jdbc/with-transaction [tx long-one]
          (jdbc/with-transaction [deleting deleter]
            (one deleting "SELECT pg_current_xact_id()::text")
            (one tx "SELECT pg_current_xact_id()::text")
            (on-the-web #(topic-move/move-topic! @desktop-user b nil))
            (one deleting "DELETE FROM topics WHERE id = ? RETURNING id" a))
          (sync!)
          (is (= {b nil g b} (tree a b g)))))
      (sync!)
      (is (= {b nil g b} (tree a b g)))
      (is (= {in-b b in-g b} (roots in-b in-g)))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-that-was-deleted-here-does-not-come-back
  (when (e2e?)
    (let [{:keys [a b g] :as library} (synced-library!)
          other (synced-library!)]
      (edit-topic! @server-ds (:a other) "web")
      (delete-for-good! (:a other))
      (move-out-and-delete! library)
      ;; This sync stops after it got the graves of the server, and before it sent its own.
      (with-redefs-fn {#'client/send-moves! (fn [& _] (throw (ex-info "stopped by the test" {})))}
        client/sync-now!)
      (sync!)
      (is (= {b nil g b} (tree a b g (:a other) (:b other) (:g other))))
      (is (= [] (take-conflicts!))))))

;; ── This desktop moves a topic into a document that the web deletes (ticket 05) ──

(defn- move! [topic parent]
  (is (some? (topic-move/move-topic! @desktop-user topic parent)) "the user can make this move"))

(defn- delete-on-the-web! [topic]
  (one @server-ds "DELETE FROM topics WHERE id = ? RETURNING id" topic))

(deftest a-topic-that-moved-into-a-deleted-document-goes-back
  (when (e2e?)
    (doseq [place ["the document" "a child topic of it" "a topic that is new in it"]]
      (testing (str "into " place)
        (let [{:keys [a b g o c in-b in-g]} (two-documents!)
              part (topic! nil "names G as its source")
              downloads (atom 0)
              download! @#'client/download-blob!]
          (one db/ds "UPDATE topics SET article_split_source_id = ? WHERE id = ? RETURNING id" g part)
          (jdbc/execute! db/ds ["INSERT INTO topic_files (topic_id, mime_type, file_size, file_data)
                                 VALUES (?, 'application/pdf', 4, ?)" g (.getBytes "%PDF")])
          (sync!)
          (let [added (topic! o "new in O")]
            (move! b ({"the document" o "a child topic of it" c} place added))
            (edit-topic! db/ds g "edited here")
            (delete-on-the-web! o)
            (with-redefs-fn {#'client/download-blob! (fn [& args] (swap! downloads inc) (apply download! args))} sync!)
            (is (= {a nil b a g b} (tree a b g o c added)) "B is in A again, and G is still in it")
            (is (= {in-b a in-g a} (roots in-b in-g)))
            (is (= {in-b a in-g a} (version-roots in-b in-g)))
            (is (= "edited here" (content g)))
            (is (= g (on-both #(:id (one % "SELECT article_split_source_id AS id FROM topics WHERE id = ?" part)))))
            (is (= 1 (on-both #(:n (one % "SELECT count(*) AS n FROM topic_files WHERE topic_id = ?" g)))))
            (is (= 0 @downloads) "no file came again")
            (is (= [["topics" added]] (take-conflicts!)) "only the new topic is in the conflict report")))))))

(deftest the-cards-go-back-when-the-deleted-topic-was-in-a-document-that-stays
  (when (e2e?)
    (let [{:keys [a b g o c in-b in-g in-o]} (two-documents!)]
      (move! b c)
      (delete-on-the-web! c)
      (sync!)
      (is (= {a nil b a g b o nil} (tree a b g o c)))
      (is (= {in-b a in-g a in-o o} (roots in-b in-g in-o)))
      (is (= {in-b a in-g a} (version-roots in-b in-g)))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-whose-old-place-is-not-free-goes-to-the-top-level
  (when (e2e?)
    (testing "the user moved the old document into it"
      (let [{:keys [a b g o in-a in-b in-g]} (two-documents!)]
        (move! b o)
        (move! a b)
        (delete-on-the-web! o)
        (sync!)
        (is (= {b nil a b g b} (tree a b g o)))
        (is (= {in-a b in-b b in-g b} (roots in-a in-b in-g)))
        (is (= [] (take-conflicts!)))))
    (testing "the user deleted the old document here"
      (let [{:keys [a b g o in-a in-b in-g]} (two-documents!)]
        (one db/ds "UPDATE topics SET user_id = NULL WHERE id = ? RETURNING id" b)
        (move! b o)
        (delete-for-good! a)
        (delete-on-the-web! o)
        (sync!)
        (is (= {b nil g b} (tree a b g o)))
        (is (= {in-b b in-g b} (roots in-a in-b in-g)))
        (is (= @desktop-user (on-both #(:user_id (one % "SELECT user_id FROM topics WHERE id = ?" b)))))
        (is (= [] (take-conflicts!)))))))

(deftest the-cards-follow-a-topic-that-becomes-a-document
  ;; All the topics are in one document, so the moves here do not change a card.
  (when (e2e?)
    (let [r (topic! nil "R") d (topic! r "D") t (topic! d "T") deleted (topic! r "deleted")
          in-t (card! t "in T") in-d (card! d "in D")]
      (sync!)
      (move! t deleted)
      (move! d t)
      (delete-on-the-web! deleted)
      (sync!)
      (is (= {r nil t nil d t} (tree r d t deleted)))
      (is (= {in-t t in-d t} (roots in-t in-d)))
      (is (= {in-t t in-d t} (version-roots in-t in-d)))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-that-moved-inside-the-kept-tree-keeps-its-new-place
  (when (e2e?)
    (let [{:keys [a b g o]} (two-documents!)
          section (topic! b "new in B")
          in-section (card! section "new in the section")]
      (move! g section)
      (move! b o)
      (delete-on-the-web! o)
      (sync!)
      (is (= {a nil b a section b g section} (tree a b g section o)))
      (is (= {in-section a} (roots in-section)))
      (is (= [] (take-conflicts!))))))

(deftest the-delete-wins-when-the-web-also-deleted-the-old-document
  (when (e2e?)
    (let [{:keys [a b g o in-b]} (two-documents!)]
      (move! b o)
      (delete-on-the-web! o)
      (delete-on-the-web! a)
      (sync!)
      (is (= {} (tree a b g o)))
      (is (= {} (roots in-b)))
      (is (some #{["topics" b]} (take-conflicts!)) "the conflict report has the moved topic (6.2)"))))

(deftest the-places-of-many-topics-come-in-pages
  (when (e2e?)
    (let [{:keys [a b g o]} (two-documents!)
          ;; A page has 500 rows in id order, so the two moved topics are not in one page.
          far (+ b 700600)]
      (jdbc/execute! @server-ds ["INSERT INTO topics (id, user_id, parent_id, title)
                                  SELECT n, ?, CASE WHEN n = ?::bigint THEN ?::bigint END, 'page filler'
                                  FROM generate_series(?::bigint, ?::bigint) n"
                                 @desktop-user far a (+ b 700000) far])
      (sync!)
      (move! b o)
      (move! far o)
      (delete-on-the-web! o)
      (sync!)
      (is (= {a nil b a g b far a} (tree a b g far o)))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-that-moved-in-during-the-undo-window-of-the-web-stays
  (when (e2e?)
    (doseq [end ["the purge" "the undo of the delete"]]
      (testing end
        (let [{:keys [a b g o in-b in-g]} (two-documents!)
              entry (on-the-web #(delete! o))
              added (topic! o "new in O")]
          (move! b o)
          (sync!)
          (is (= {a nil b o g b added o} (tree a b g added)) "the web takes the move")
          (when (= end "the undo of the delete")
            (is (:ok? (on-the-web #(undo/undo-entry! @desktop-user entry)))))
          (on-the-web purge!)
          (sync!)
          (is (= (if (= end "the purge") {a nil b nil g b} {a nil o nil b o g b added o})
                (tree a b g o added)))
          (let [root (if (= end "the purge") b o)]
            (is (= {in-b root in-g root} (roots in-b in-g)))
            (is (= {in-b root in-g root} (version-roots in-b in-g))))
          (is (= [] (take-conflicts!))))))))

(deftest an-edit-before-the-purge-is-not-lost
  (when (e2e?)
    (let [{:keys [b g o in-b]} (two-documents!)]
      (on-the-web #(delete! o))
      (move! b o)
      (sync!)
      (edit-topic! db/ds b "edited here")
      (edit-card! in-b "edited here")
      (on-the-web purge!)
      (sync!)
      (is (= {b nil g b} (tree b g o)))
      (is (= "edited here" (content b)))
      (is (= "edited here" (question in-b)))
      (is (= {in-b b} (roots in-b))))))

;; ── This desktop moves a topic out of a document that the web deleted, before the purge (tickets 10 and 11) ──

(deftest a-topic-that-moves-out-during-the-undo-window-of-the-web-stays
  (when (e2e?)
    (doseq [sync-between? [false true]
            place [:top-level :document :new-document]
            other-deletes [#{} #{:here} #{:web} #{:here :web}]]
      (testing (str (when sync-between? "a sync, then ") "a move to " place ", other documents deleted: " other-deletes)
        (let [{:keys [a b g o in-b in-g] :as library} (two-documents!)
              others (into {} (map (juxt identity (fn [_] (:a (synced-library!))))) other-deletes)]
          (on-the-web #(delete! a))
          (when sync-between? (sync!))
          (let [place (case place :top-level nil :document o :new-document (topic! nil "N"))
                root (or place b)]
            (move! b place)
            (doseq [[peer document] others]
              (one (if (= :web peer) @server-ds db/ds) "DELETE FROM topics WHERE id = ? RETURNING id" document))
            (sync!)
            (is (= #{b g} (shown @server-ds a b g)) "the web shows B again before the purge")
            (is (= {in-b root in-g root} (roots in-b in-g)))
            (is (= [] (take-conflicts!)))
            (on-the-web purge!)
            (sync!)
            (is-kept! library place)
            (is (= [] (take-conflicts!)))))))))

(deftest what-this-desktop-did-before-the-delete-of-the-web-is-not-lost
  ;; Ticket 11, case 1. The mark of the delete is no edit, so the older move and the older edit win.
  (when (e2e?)
    (doseq [end [:purge :undo]]
      (testing (str "the end of the delete: " end)
        (let [{:keys [a b g o in-a in-b in-g] :as library} (two-documents!)]
          (move! b o)
          (edit-topic! db/ds a "edited here")
          (let [entry (on-the-web #(delete! a))]
            (sync!)
            (is (= #{b g} (shown @server-ds a b g)) "the web shows B in its new place")
            (is (= [] (take-conflicts!)))
            (case end
              :purge (do (on-the-web purge!)
                       (sync!)
                       (is-kept! library o))
              :undo (do (is (:ok? (on-the-web #(undo/undo-entry! @desktop-user entry))))
                      (sync!)
                      (is (= {a nil b o g b} (tree a b g)))
                      (is (= #{a b g} (shown @server-ds a b g)))
                      (is (= "edited here" (content a)))
                      (is (= {in-a a in-b o in-g o} (roots in-a in-b in-g)))))
            (is (= [] (take-conflicts!)))))))))

(deftest what-the-web-changed-before-its-delete-comes-with-the-moved-topic
  ;; The mark goes in the transaction of the upload, and the next download leaves that out.
  (when (e2e?)
    (let [{:keys [a b g] :as library} (synced-library!)
          section (:id (one @server-ds "INSERT INTO topics (user_id, parent_id, title) VALUES (?, ?, 'new on the web')
                                        RETURNING id" @desktop-user b))
          in-section (:id (one @server-ds "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                                           VALUES (?, ?, 'in the section', 'a', 'basic') RETURNING id" section a))]
      (edit-topic! @server-ds g "web")
      (on-the-web #(delete! a))
      (move! b nil)
      (sync!)
      (is (= {b nil g b section b} (tree b g section)))
      (is (= {in-section b} (roots in-section)))
      (is (= "web" (content g)))
      (on-the-web purge!)
      (sync!)
      (is-kept! library nil)
      (is (= [] (take-conflicts!))))))

(deftest the-undo-on-the-web-brings-back-the-document-without-the-moved-topic
  (when (e2e?)
    (let [{:keys [a b g in-a in-b in-g]} (synced-library!)
          _ (run! file! [a g])
          _ (sync!)
          used (used-bytes @server-ds)
          entry (on-the-web #(delete! a))]
      (is (= (- used 8) (used-bytes @server-ds)))
      (move! b nil)
      (sync!)
      (is (= (- used 4) (used-bytes @server-ds)) "the file of G counts again")
      (one @server-ds "DELETE FROM flashcards WHERE id = ? RETURNING id" in-g)
      (is (:ok? (on-the-web #(undo/undo-entry! @desktop-user entry))))
      (sync!)
      (is (= {a nil b nil g b} (tree a b g)))
      (is (= #{a b g} (shown @server-ds a b g)))
      (is (= {in-a a in-b b} (roots in-a in-b in-g)) "a card that the user deleted since does not come back")
      (is (= used (used-bytes @server-ds)) "each file counts once")
      (is (= [] (take-conflicts!))))))

(deftest a-topic-that-the-web-deleted-itself-goes-also-after-a-move
  (when (e2e?)
    (let [{:keys [a b g o]} (two-documents!)]
      (on-the-web #(delete! b))
      (move! b o)
      (sync!)
      (is (= #{a o} (shown @server-ds a b g o)))
      (on-the-web purge!)
      (sync!)
      (is (= {a nil o nil} (tree a b g o)))
      (take-conflicts!))))

(deftest a-topic-that-moves-into-another-deleted-document-goes-unless-the-user-undoes-that-delete
  (when (e2e?)
    (doseq [undo? [false true]]
      (testing (if undo? "with the undo" "with no undo")
        (let [{:keys [a b g o in-b in-g]} (two-documents!)
              _ (on-the-web #(delete! a))
              entry (on-the-web #(delete! o))]
          (move! b o)
          (sync!)
          (is (= #{} (shown @server-ds a b g o)))
          (when undo? (is (:ok? (on-the-web #(undo/undo-entry! @desktop-user entry)))))
          (on-the-web purge!)
          (sync!)
          (is (= (if undo? {o nil b o g b} {}) (tree a b g o)))
          (is (= (if undo? {in-b o in-g o} {}) (roots in-b in-g)))
          (is (= (if undo? {in-b o in-g o} {}) (version-roots in-b in-g)))
          (when undo? (is (= [] (take-conflicts!))))
          (take-conflicts!))))))

(deftest a-card-that-the-user-deleted-does-not-come-back-with-the-moved-topic
  (when (e2e?)
    (let [{:keys [a b g in-b in-g]} (synced-library!)
          more (card! b "also in B")]
      (sync!)
      (on-the-web #(delete! a))
      (one db/ds "DELETE FROM flashcards WHERE id = ? RETURNING id" in-b)
      (move! b nil)
      (sync!)
      (is (= {b nil g b} (tree b g)))
      (is (= {more b in-g b} (roots in-b more in-g)))
      (on-the-web purge!)
      (sync!)
      (is (= {more b in-g b} (roots in-b more in-g)))
      (take-conflicts!))))

(deftest an-edited-card-of-the-moved-topic-stays-in-the-report-and-restore-works
  (when (e2e?)
    (let [{:keys [a b g in-b in-g] :as library} (synced-library!)]
      (on-the-web #(delete! a))
      (edit-card! in-b "edited here")
      (move! b nil)
      (sync!)
      (is (= {in-b b in-g b} (roots in-b in-g)))
      (is (= "in B" (question in-b)))
      (let [[{:keys [id]} & more] (client/open-conflicts)]
        (is (nil? more) "the other card is not in the report")
        (is (= {:ok true} (client/restore-conflict! id nil)) "the card has a place, so the user chooses none"))
      (is (= [] (take-conflicts!)))
      (sync!)
      (is (= "edited here" (question in-b)))
      (is (= #{"old in B" "in B"} (old-questions in-b)))
      (on-the-web purge!)
      (sync!)
      (is-kept! library nil)
      (is (= "edited here" (question in-b))))))

(deftest grouped-cards-of-the-moved-topic-come-back-with-their-group
  (when (e2e?)
    (let [{:keys [a b] :as library} (synced-library!)
          cards (grouped-cards! b)
          _ (sync!)
          before (grouped-cards cards)]
      (on-the-web #(delete! a))
      (move! b nil)
      (sync!)
      (is (= [] (take-conflicts!)))
      (on-the-web purge!)
      (sync!)
      (is-kept! library nil)
      (is (= 4 (count (:cards before))))
      (is (= (moved-to before b) (grouped-cards cards))))))
