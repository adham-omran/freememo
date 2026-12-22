(ns freememo.sync-edits-test
  "The newer edit wins, and the older one is in the history
   (plans/sync-correctness ticket 01, plans/electron-local-db-sync.md 2.4, 6.1).

   Each test edits the same row on this desktop and on a real server, and then
   runs one sync. Opt-in: see `freememo.sync-e2e`."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.commands :as commands]
            [freememo.db :as db]
            [freememo.sync-client :as client]
            [freememo.sync-e2e
             :refer [all delete-for-good! desktop-user e2e? on-both one roots server-ds sync!
                     synced-library! take-conflicts! topic! tree]]
            [freememo.topic-move :as topic-move]))

(defn- edit-topic! [ds topic text]
  (one ds "UPDATE topics SET content = ? WHERE id = ? RETURNING id" text topic))

(defn- edit-card! [ds card text]
  (one ds "UPDATE flashcards SET question = ? WHERE id = ? RETURNING id" text card))

(defn- edit!
  "Give the topic and the card the text `text` on one peer."
  [ds topic card text]
  (edit-topic! ds topic text)
  (edit-card! ds card text))

(defn- texts [topic card]
  (on-both (fn [ds] [(:content (one ds "SELECT content FROM topics WHERE id = ?" topic))
                     (:question (one ds "SELECT question FROM flashcards WHERE id = ?" card))])))

(defn- lost-texts
  "The texts in the history of the topic and of the card, without the version that
   `synced-library!` made. They are in the order of the alphabet, because `on-both`
   compares the two peers."
  [topic card]
  (on-both (fn [ds] [(mapv :content (all ds "SELECT content FROM topic_versions WHERE topic_id = ? ORDER BY content" topic))
                     (mapv :question (all ds "SELECT question FROM card_versions WHERE scope_type = 'card'
                                              AND scope_id = ? AND question NOT LIKE 'old %' ORDER BY question" card))])))

(deftest the-newer-edit-wins-and-the-older-one-is-in-the-history
  (when (e2e?)
    (doseq [[older newer] [["desktop" "web"] ["web" "desktop"]]]
      (testing (str "the edit of the " newer " is newer")
        (let [{:keys [b in-b]} (synced-library!)
              peers {"desktop" db/ds "web" @server-ds}
              channels (atom #{})
              bump! commands/bump-channels!]
          (edit! (peers older) b in-b (str older ", older"))
          (edit! (peers newer) b in-b (str newer ", newer"))
          (with-redefs [commands/bump-channels! (fn [user cs] (swap! channels into cs) (bump! user cs))]
            (sync!))
          (is (= [(str newer ", newer") (str newer ", newer")] (texts b in-b)))
          (is (= [[(str older ", older")] [(str older ", older")]] (lost-texts b in-b)))
          (is (= [] (take-conflicts!)))
          (is (every? @channels [:refresh :card-mutations]) "an open window shows the result"))))))

(deftest a-newer-edit-also-wins-in-a-sync-that-deletes-a-topic
  (when (e2e?)
    (let [{:keys [a b g in-a in-b in-g]} (synced-library!)]
      (topic-move/move-topic! @desktop-user b nil)
      (edit! db/ds b in-b "desktop, older")
      (delete-for-good! a)
      (edit! @server-ds b in-b "web, newer")
      (sync!)
      (is (= ["web, newer" "web, newer"] (texts b in-b)))
      (is (= [["desktop, older"] ["desktop, older"]] (lost-texts b in-b)))
      (is (= {b nil g b} (tree a b g)) "the moved topic keeps its new place")
      (is (= {in-b b in-g b} (roots in-a in-b in-g)))
      (is (= [] (take-conflicts!))))))

(deftest a-move-on-the-web-stays-when-only-the-text-changed-here
  (when (e2e?)
    (let [{:keys [a b g in-b in-g]} (synced-library!)
          other (synced-library!)]
      (one db/ds "UPDATE topics SET content = 'desktop, older' WHERE id = ? RETURNING id" b)
      (with-redefs [db/ds @server-ds] (db/reparent-topic! @desktop-user b nil))
      ;; This desktop also deletes a document, so the sync sends its moves first.
      (delete-for-good! (:a other))
      (sync!)
      (is (= {a nil b nil g b} (tree a b g)))
      (is (= {in-b b in-g b} (roots in-b in-g)))
      (is (= [["desktop, older"] []] (lost-texts b in-b)) "the text is in the history")
      (is (= [] (take-conflicts!))))))

(deftest a-topic-whose-older-move-lost-keeps-its-cards
  (when (e2e?)
    (let [{:keys [a b g in-a in-b in-g]} (synced-library!)]
      (topic-move/move-topic! @desktop-user b nil)
      (one @server-ds "UPDATE topics SET content = 'web, newer' WHERE id = ? RETURNING id" b)
      (sync!)
      (is (= {a nil b a g b} (tree a b g)) "the newer row has B in A")
      (is (= {in-a a in-b a in-g a} (roots in-a in-b in-g)) "and the cards agree")
      (is (= [] (take-conflicts!))))))

(deftest a-newer-row-in-a-document-that-is-new-here-arrives
  (when (e2e?)
    (let [{:keys [b in-b]} (synced-library!)
          _ (edit! db/ds b in-b "desktop, older")
          f (:id (one @server-ds "INSERT INTO topics (user_id, title) VALUES (?, 'F') RETURNING id" @desktop-user))]
      (with-redefs [db/ds @server-ds] (db/reparent-topic! @desktop-user b f))
      (edit! @server-ds b in-b "web, newer")
      (sync!)
      (is (= {f nil b f} (tree f b)))
      (is (= {in-b f} (roots in-b)))
      (is (= ["web, newer" "web, newer"] (texts b in-b)))
      (is (= [["desktop, older"] ["desktop, older"]] (lost-texts b in-b)))
      (is (= [] (take-conflicts!))))))

(deftest an-edit-during-the-sync-does-not-lose-the-text-of-the-web
  (when (e2e?)
    (let [{:keys [b in-b]} (synced-library!)
          settle! @#'client/settle-upload!]
      (edit! db/ds b in-b "desktop, older")
      (edit! @server-ds b in-b "web")
      ;; Edit each row after the server has it, and before its answer applies here.
      (with-redefs-fn {#'client/settle-upload!
                       (fn [user sent & more]
                         (let [sent? (into #{} (map (juxt #(get % "t") #(get % "k"))) sent)]
                           (when (sent? ["topics" {"id" b}]) (edit-topic! db/ds b "desktop, newest"))
                           (when (sent? ["flashcards" {"id" in-b}]) (edit-card! db/ds in-b "desktop, newest")))
                         (apply settle! user sent more))}
        sync!)
      (sync!)
      (is (= ["desktop, newest" "desktop, newest"] (texts b in-b)))
      (is (= [#{"desktop, older" "web"} #{"desktop, older" "web"}] (mapv set (lost-texts b in-b)))))))

(deftest a-card-that-comes-back-during-the-sync-stays
  (when (e2e?)
    (let [{:keys [b in-b]} (synced-library!)
          upload! @#'client/upload-step!
          card (one db/ds "DELETE FROM flashcards WHERE id = ? RETURNING topic_id, root_topic_id, question, answer, kind" in-b)]
      ;; As the undo of a card delete does: with the same id.
      (with-redefs-fn {#'client/upload-step!
                       (fn [& args]
                         (one db/ds "INSERT INTO flashcards (id, topic_id, root_topic_id, question, answer, kind)
                                     VALUES (?, ?, ?, ?, ?, ?) RETURNING id"
                           in-b b (:root_topic_id card) (:question card) (:answer card) (:kind card))
                         (apply upload! args))}
        sync!)
      (is (= {in-b (:root_topic_id card)} (roots in-b)))
      (is (= [] (take-conflicts!))))))

(deftest a-card-whose-topic-moved-in-a-later-batch-names-the-new-document
  (when (e2e?)
    (let [{:keys [b in-b]} (synced-library!)
          {p :a} (synced-library!)
          n (topic! p "N")]
      (topic-move/move-topic! @desktop-user b n)
      ;; One row in each batch, and N last. So the server gets the card of B before B can move.
      (with-redefs-fn {#'client/batches (fn [rows] (map vector (sort-by #(= {"id" n} (get % "k")) rows)))}
        sync!)
      (is (= {n p b n} (tree n b)))
      (is (= {in-b p} (roots in-b))))))
