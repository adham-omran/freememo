(ns freememo.sync-deleted-documents-test
  "What a browser of the browser app gets when the user deletes a document in the Electric
   app, and what its own changes do there (ticket 31 of the browser app). The delete, the
   undo and the purge are those of the app. The requests go through the handlers of
   Sync Protocol 1, with Ring request maps.

   Needs PostgreSQL with the server schema on `db/ds`. The tests skip when it is down."
  (:require [clojure.test :refer [deftest is testing]]
            [cheshire.core :as json]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.cards :as cards]
            [freememo.db :as db]
            [freememo.desktop-auth :as auth]
            [freememo.staged-delete :as staged-delete]
            [freememo.sync-server :as server]
            [freememo.undo :as undo])
  (:import [java.io ByteArrayInputStream]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(defn- db-up? []
  (try (= "server" (:p (jdbc/execute-one! db/ds ["SELECT freememo_sync_peer() AS p"] opts))) (catch Exception _ false)))

(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))

;; ── The account ────────────────────────────────────────────────────

(defn- topic! [u parent title]
  (:topics/id (db/create-topic! {:user-id u :parent-id parent :title title})))

(defn- card! [topic question]
  (:id (one "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
             VALUES (?, freememo_root_topic_id(?), ?, 'a', 'basic') RETURNING id" topic topic question)))

(defn- account!
  "An account with a browser that syncs. Document A has topic B, and B has topic G. Document O
   is another one. Each of the four has one card."
  []
  (let [u (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "deleted-" (System/nanoTime))))
        token (str "deleted-token-" u)
        tok (:id (one "INSERT INTO desktop_tokens (user_id, token_hash, kind) VALUES (?, ?, 'web') RETURNING id" u (auth/sha256-hex token)))
        block (auth/allocate-block! db/ds u tok)
        a (topic! u nil "A") b (topic! u a "B") g (topic! u b "G") o (topic! u nil "O")]
    {:u u :token token :new-id (:start block) :a a :b b :g g :o o
     :in-a (card! a "in A") :in-b (card! b "in B") :in-g (card! g "in G") :in-o (card! o "in O")}))

(defn- delete! [{:keys [u]} topic] (:entry-id (staged-delete/stage-deletion! u topic true)))

(defn- undo! [{:keys [u]} entry-id]
  (db/restore-staged-document! u (db/get-undo-entry entry-id)))

(defn- purge! [{:keys [u]}]
  (one "UPDATE undo_log SET occurred_at = now() - interval '25 hours' WHERE user_id = ?" u)
  (db/purge-staged-documents!))

;; ── The browser ────────────────────────────────────────────────────

(defn- ask! [handler {:keys [token]} body]
  (let [{:keys [status body]} (handler {:request-method :post
                                        :headers {"authorization" (str "Bearer " token)}
                                        :body (ByteArrayInputStream. (.getBytes (json/generate-string body) "UTF-8"))})]
    (assert (= 200 status) (str "HTTP " status " " body))
    (json/parse-string body)))

(defn- settle!
  "Wait until a new window holds every row written before this call."
  []
  (let [written (:x (one "SELECT pg_current_xact_id()::text::bigint AS x"))
        deadline (+ (System/currentTimeMillis) 20000)]
    (while (and (<= (server/snapshot-xmin db/ds) written) (< (System/currentTimeMillis) deadline))
      (Thread/sleep 20))))

(defn- download!
  "Every row of the tables that changed since `from`. Post: {:to :topics {id row} :cards #{id} :graves [[table id]]}."
  [account from]
  (settle!)
  (let [{:strs [to rows graves]} (ask! server/download-handler account {:from from})
        of (fn [table] (into {} (comp (filter #(= table (get % "t"))) (map (fn [{r "r"}] [(get r "id") r]))) rows))]
    {:to to :topics (of "topics") :cards (set (keys (of "flashcards")))
     :graves (set (map (fn [{:strs [t k]}] [t (get k "id")]) graves))}))

(defn- upload!
  "Send the topics `rows` of a browser that saw everything before `base`. Post: the answer, with
   the corrected topics as {id row} in :topics."
  [account base rows]
  (let [answer (ask! server/upload-handler account
                 {:base base :graves_to base :keep_place true
                  :rows (mapv (fn [r] {"t" "topics" "k" {"id" (get r "id")} "r" r "b" {}}) rows)})]
    (assoc answer :topics (into {} (comp (filter #(= "topics" (get % "t"))) (map (fn [{r "r"}] [(get r "id") r])))
                            (get answer "corrections")))))

(defn- now [] (:t (one "SELECT to_json(clock_timestamp())#>>'{}' AS t")))

(defn- marks
  "What the browser gets to know of each topic in `rows`: {id [the delete that hides it, the delete that it is new in]}."
  [rows & ids]
  (into {} (for [id ids] [id (mapv (get rows id) ["staged_delete_id" "new_in_delete_id"])])))

;; ── The tests ──────────────────────────────────────────────────────

(deftest a-download-names-the-delete-of-each-hidden-topic
  (when (db-up?)
    (let [{:keys [u a b g o in-a in-b in-g] :as account} (account!)
          before (download! account 0)]
      (is (= {a [nil nil] b [nil nil] g [nil nil] o [nil nil]} (marks (:topics before) a b g o)))
      (let [entry (delete! account a)
            page (topic! u b "New in B")
            deleted (download! account (:to before))]
        (testing "the delete marks everything in the document, and the graves of its cards come at once"
          (is (= {a [entry nil] b [entry nil] g [entry nil] page [nil entry]} (marks (:topics deleted) a b g page)))
          (is (= #{a b g page} (set (keys (:topics deleted)))))
          (is (= #{["flashcards" in-a] ["flashcards" in-b] ["flashcards" in-g]} (:graves deleted))))
        (testing "a new browser gets the marks too"
          (is (= {a [entry nil] page [nil entry] o [nil nil]} (marks (:topics (download! account 0)) a page o))))
        (undo! account entry)
        (let [back (download! account (:to deleted))]
          (testing "the undo takes the marks away and brings the cards back"
            (is (= {a [nil nil] b [nil nil] g [nil nil]} (marks (:topics back) a b g)))
            (is (= [#{in-a in-b in-g} #{}] [(:cards back) (:graves back)])))
          (delete! account a)
          (purge! account)
          (testing "after the purge, there are graves and no rows"
            (let [{:keys [topics graves]} (download! account (:to back))]
              (is (= {} topics))
              (is (= #{["topics" a] ["topics" b] ["topics" g] ["topics" page]} (set (filter #(= "topics" (first %)) graves)))))))))))

(defn- at-the-server [topic]
  (let [{:keys [title parent_id staged_delete_id]} (one "SELECT title, parent_id, staged_delete_id FROM topics WHERE id = ?" topic)]
    [title parent_id staged_delete_id]))

(deftest an-edit-that-the-browser-did-not-send-before-the-delete-comes-back-with-the-undo
  (when (db-up?)
    (doseq [undone-first? [false true]]
      (testing (if undone-first? "the edit arrives after the undo" "the edit arrives before the undo")
        (let [{:keys [a b g] :as account} (account!)
              {:keys [to topics]} (download! account 0)
              edit (assoc (get topics g) "title" "Edited in the browser" "mtime" (now))
              entry (delete! account a)]
          (when undone-first? (undo! account entry))
          (let [answer (upload! account to [edit])]
            (is (= [] (get answer "rejected")))
            (is (= {g [(when-not undone-first? entry) nil]} (marks (:topics answer) g)) "the answer says that the topic is hidden"))
          (when-not undone-first? (undo! account entry))
          (is (= ["Edited in the browser" b nil] (at-the-server g))))))))

(deftest an-edit-of-a-card-comes-back-when-the-browser-sees-the-delete-and-the-undo-in-one-sync
  (when (db-up?)
    (doseq [[deleted later-edit wanted] [[:document false "Edited in the browser"] [:card false "Edited in the browser"] [:document true "Edited on the server"]]]
      (testing (str "the delete of the " (name deleted) ", " (if later-edit "with a later edit on the server" "with no other edit"))
        (let [{:keys [u a in-b] :as account} (account!)
              _ (settle!)
              {:strs [to rows]} (ask! server/download-handler account {:from 0})
              card (some (fn [{t "t" r "r"}] (when (and (= t "flashcards") (= in-b (get r "id"))) r)) rows)
              ;; The snapshot of a delete holds whole seconds, so the two edits are not in the same second.
              at (if later-edit (:t (one "SELECT to_json(clock_timestamp() - interval '5 seconds')#>>'{}' AS t")) (now))
              edit (assoc card "question" "Edited in the browser" "mtime" at)]
          (when later-edit (one "UPDATE flashcards SET question = 'Edited on the server' WHERE id = ? RETURNING id" in-b))
          (if (= deleted :document)
            (undo! account (delete! account a))
            (undo/undo-entry! u (:undo-id (cards/delete-card-row! u [in-b]))))
          (let [answer (ask! server/upload-handler account
                         {:base to :graves_to to :keep_place true
                          :rows [{"t" "flashcards" "k" {"id" in-b} "r" edit "b" {}}]})]
            (is (= [] (get answer "rejected")))
            (is (= wanted (:question (one "SELECT question FROM flashcards WHERE id = ?" in-b))))))))))

(deftest a-topic-that-the-browser-moved-out-stays-whatever-came-first
  (when (db-up?)
    (doseq [moved-first? [true false]]
      (testing (if moved-first? "the move came before the delete" "the delete came before the move")
        (let [{:keys [a b g o in-b in-g] :as account} (account!)
              {:keys [to topics]} (download! account 0)
              move #(assoc (get topics b) "parent_id" o "mtime" (now))
              early (move)
              entry (delete! account a)
              answer (upload! account to [(if moved-first? early (move))])]
          (is (= {b [nil nil] g [nil nil]} (marks (:topics answer) b g)) "the answer says that the topics are not hidden")
          (is (= #{["flashcards" in-b] ["flashcards" in-g]}
                (set (for [{:strs [t k]} (get answer "corrections") :when (= t "flashcards")] [t (get k "id")])))
            "and it brings their cards back")
          (is (= [["B" o nil] ["G" b nil] ["A" nil entry]] (mapv at-the-server [b g a])))
          (purge! account)
          (is (= [["B" o nil] ["G" b nil]] (mapv at-the-server [b g]))))))))

(deftest the-answer-to-an-upload-names-the-deleted-document-that-new-work-is-in
  (when (db-up?)
    (let [{:keys [u a b g o new-id] :as account} (account!)
          {:keys [to topics]} (download! account 0)
          entry (delete! account a)
          hidden (fn [& ids] (zipmap ids (repeat [entry nil])))
          new-topic (fn [id parent] {"id" id "user_id" u "parent_id" parent "title" "New" "kind" "basic" "mtime" (now)})
          new-card (fn [id topic] {"t" "flashcards" "k" {"id" id} "b" {}
                                   "r" {"id" id "topic_id" topic "root_topic_id" topic "kind" "basic" "question" (str "Q" id) "mtime" (now)}})
          send! (fn [& rows] (ask! server/upload-handler account {:base to :graves_to to :keep_place true :rows rows}))
          named (fn [answer] (into {} (for [{:strs [t r]} (get answer "corrections") :when (= t "topics")]
                                        [(get r "id") (mapv r ["staged_delete_id" "new_in_delete_id"])])))
          row (fn [r] {"t" "topics" "k" {"id" (get r "id")} "r" r "b" {}})]
      (testing "a new topic, and the topics that it is in"
        (is (= (assoc (hidden a b g) new-id [nil entry] (inc new-id) [nil entry])
              (named (send! (row (new-topic new-id g)) (row (new-topic (inc new-id) new-id)))))))
      (testing "a new card"
        (is (= (hidden a b) (named (send! (new-card (+ new-id 2) b))))))
      (testing "a new card in a new topic of an earlier request"
        (is (= (assoc (hidden a b g) new-id [nil entry]) (named (send! (new-card (+ new-id 5) new-id))))))
      (testing "a new card in a page that an open import left with no mark"
        (let [page (:id (one "INSERT INTO topics (user_id, parent_id, title, kind) VALUES (?, ?, 'P', 'page') RETURNING id" u b))]
          (one "UPDATE topics SET new_in_delete_id = NULL WHERE id = ?" page)
          (is (= (hidden a b) (named (send! (new-card (+ new-id 6) page)))))))
      (testing "nothing about a document that is not deleted"
        (is (= {} (named (send! (row (new-topic (+ new-id 3) o)) (new-card (+ new-id 4) o))))))
      (testing "the server takes no mark from a browser"
        (send! (row (assoc (get topics o) "staged_delete_id" entry "mtime" (now))))
        (is (= ["O" nil nil] (at-the-server o)))
        (send! (row (assoc (get topics a) "staged_delete_id" nil "mtime" (now))))
        (is (= ["A" nil entry] (at-the-server a)))))))
