(ns freememo.sync-loops-test
  "A sync puts no topic inside itself, and both peers end with the same tree
   (plans/sync-correctness ticket 06, plans/electron-local-db-sync.md 2.4.5).

   Each test moves topics on this desktop and on a real server, and then runs one
   sync. Each statement on both peers has a time limit, because a query on a loop never
   ends. Opt-in: see `freememo.sync-e2e`."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [freememo.db :as db]
            [freememo.statement-limit :refer [with-statement-limit]]
            [freememo.sync-client :as client]
            [freememo.sync-e2e
             :refer [all delete-for-good! desktop-user e2e? on-both on-the-web one roots server-ds
                     sync! synced-library! take-conflicts! tree version-roots]]
            [freememo.topic-move :as topic-move]
            [next.jdbc :as jdbc]))

(defn- with-server-limit
  "Run `(f)` with a limit of 10 s for each statement of the server. The limit is for new
   connections, so the connections that the server has now end first."
  [f]
  (let [server @server-ds
        alter! #(jdbc/execute! server [(str "ALTER DATABASE " (System/getenv "SERVER_DB_NAME") " " %)])]
    (alter! "SET statement_timeout = '10s'")
    (try
      (jdbc/execute! server ["SELECT pg_terminate_backend(pid) FROM pg_stat_activity
                              WHERE datname = current_database() AND pid <> pg_backend_pid()"])
      ;; The pool of the server tests a connection only after 500 ms without use.
      (Thread/sleep 1000)
      (f)
      (finally (alter! "RESET statement_timeout")))))

(use-fixtures :once (fn [f] (if (e2e?) (with-server-limit #(with-statement-limit f)) (f))))

(defn- move! [topic parent]
  (is (some? (topic-move/move-topic! @desktop-user topic parent)) "the user can make this move"))

(defn- web-move! [topic parent]
  (on-the-web #(move! topic parent)))

(defn- rename! [ds topic title]
  (one ds "UPDATE topics SET title = ? WHERE id = ? RETURNING id" title topic))

(defn- titles [& ids]
  (on-both #(mapv :title (all % "SELECT title FROM topics WHERE id = ANY(?) ORDER BY array_position(?, id)"
                           (long-array ids) (long-array ids)))))

(defn- one-row-in-each-batch
  "Run one sync that uploads each row in a request of its own, in the order of the ids."
  []
  (with-redefs-fn {#'client/batches (fn [rows] (map vector (sort-by #(get-in % ["k" "id"]) rows)))}
    sync!))

(defn- in-a-sync-that-deletes
  "Run `(f)` two times: for a normal sync, and for a sync that also deletes a document of
   this desktop. The second one sends its moves first (2.3)."
  [f]
  (doseq [deletes? [false true]]
    (testing (if deletes? "with the early upload" "with no early upload")
      (f #(when deletes? (delete-for-good! (:a (synced-library!))))))))

;; ── A change of places is not a loop ───────────────────────────────

(deftest a-change-of-places-on-the-web-arrives
  (when (e2e?)
    (let [{:keys [a b g in-a in-b in-g]} (synced-library!)]
      (web-move! b nil)
      (web-move! a b)
      (sync!)
      (is (= {b nil a b g b} (tree a b g)))
      (is (= {in-a b in-b b in-g b} (roots in-a in-b in-g) (version-roots in-a in-b in-g)))
      (is (= [] (take-conflicts!))))))

(deftest a-change-of-places-on-two-pages-arrives
  (when (e2e?)
    (let [{:keys [a b g in-a]} (synced-library!)
          ;; A page has 500 rows in id order, so Z comes on the page after A.
          z (+ b 500600)]
      (one @server-ds "INSERT INTO topics (id, user_id, parent_id, title) VALUES (?, ?, ?, 'Z') RETURNING id"
        z @desktop-user a)
      (sync!)
      (jdbc/execute! @server-ds ["INSERT INTO topics (id, user_id, title)
                                  SELECT n, ?, 'page filler' FROM generate_series(?::bigint, ?::bigint) n"
                                 @desktop-user (+ b 500000) (dec z)])
      (web-move! z nil)
      (web-move! a z)
      (sync!)
      (is (= {z nil a z b a g b} (tree a b g z)))
      (is (= {in-a z} (roots in-a)))
      (is (= [] (take-conflicts!))))))

(deftest an-offline-change-of-places-arrives
  (when (e2e?)
    (doseq [[batches sync-it!] {"in one batch" sync! "in a batch for each row" one-row-in-each-batch}]
      (testing batches
        (in-a-sync-that-deletes
          (fn [delete-something!]
            (let [{:keys [a b g in-a in-b in-g]} (synced-library!)]
              (move! b nil)
              (move! a b)
              (delete-something!)
              (sync-it!)
              (is (= {b nil a b g b} (tree a b g)))
              (is (= {in-a b in-b b in-g b} (roots in-a in-b in-g) (version-roots in-a in-b in-g)))
              (is (= [] (take-conflicts!))))))))))

(deftest an-older-edit-here-does-not-stop-a-change-of-places-on-the-web
  ;; The web text wins. So the answer to the upload puts A into B, and B is still in A here.
  (when (e2e?)
    (let [{:keys [a b g]} (synced-library!)]
      (rename! db/ds a "A, older title")
      (web-move! b nil)
      (web-move! a b)
      (sync!)
      (is (= {b nil a b g b} (tree a b g)))
      (is (= ["A"] (titles a)))
      (is (= [] (take-conflicts!))))))

;; ── A real loop: the place on the server wins ──────────────────────

(deftest in-a-real-loop-the-place-on-the-server-wins
  (when (e2e?)
    (doseq [topics [2 3]]
      (testing (str "a loop of " topics " topics")
        (in-a-sync-that-deletes
          (fn [delete-something!]
            (let [x (synced-library!) y (synced-library!) z (synced-library!)
                  ;; X is topic B of the first document. So its old place is not the top level.
                  [x-topic y-topic z-topic] [(:b x) (:a y) (:a z)]]
              (move! x-topic y-topic)
              (rename! db/ds x-topic "X, new title")
              (if (= 2 topics)
                (web-move! y-topic x-topic)
                (do (web-move! y-topic z-topic)
                    (web-move! z-topic x-topic)))
              (rename! @server-ds y-topic "Y, new title")
              (delete-something!)
              (sync!)
              (is (= (merge {(:a x) nil x-topic (:a x) (:g x) x-topic
                             (:b y) y-topic (:g y) (:b y)}
                       (if (= 2 topics)
                         {y-topic x-topic}
                         {y-topic z-topic z-topic x-topic (:b z) z-topic (:g z) (:b z)}))
                     (apply tree (concat (map x [:a :b :g]) (map y [:a :b :g]) (when (= 3 topics) (map z [:a :b :g]))))))
              (is (= ["X, new title" "Y, new title"] (titles x-topic y-topic)))
              (let [cards (concat (map x [:in-a :in-b :in-g]) (map y [:in-a :in-b :in-g])
                            (when (= 3 topics) (map z [:in-a :in-b :in-g])))]
                (is (= (zipmap cards (repeat (:a x))) (apply roots cards)) "each card is there")
                (is (= (zipmap cards (repeat (:a x))) (apply version-roots cards)) "with its history"))
              (is (= [] (take-conflicts!)) "nothing is lost, so the conflict report is empty"))))))))

(deftest a-topic-in-a-real-loop-leaves-the-document-that-this-desktop-deletes
  (when (e2e?)
    (let [{:keys [a b g in-a in-b in-g]} (synced-library!)
          y (synced-library!)]
      (move! b (:a y))
      (rename! db/ds b "B, new title")
      (delete-for-good! a)
      (web-move! (:a y) b)
      (sync!)
      (is (= {b nil g b (:a y) b (:b y) (:a y) (:g y) (:b y)} (tree a b g (:a y) (:b y) (:g y)))
        "the old place of B is gone, so B is a document")
      (is (= ["B, new title"] (titles b)))
      (let [cards [in-b in-g (:in-a y) (:in-b y) (:in-g y)]]
        (is (= (zipmap cards (repeat b)) (apply roots in-a cards) (apply version-roots in-a cards))))
      (is (= [] (take-conflicts!))))))

(deftest a-topic-in-a-real-loop-leaves-the-document-that-the-web-deletes
  (when (e2e?)
    (doseq [edited-here? [false true]]
      (testing (if edited-here? "the topic also has a newer edit here" "the topic did not change here")
        (let [{:keys [a b g in-a in-b in-g]} (synced-library!)
              x (synced-library!)]
          (move! (:a x) b)
          (web-move! b (:a x))
          (one @server-ds "DELETE FROM topics WHERE id = ? RETURNING id" a)
          (when edited-here? (rename! db/ds b "B, new title"))
          (sync!)
          ;; An edit takes the whole row with it, and so its place too (6.1). B then has
          ;; the top level, and the move of the desktop makes no loop.
          (is (= (merge {(:b x) (:a x) (:g x) (:b x) g b}
                   (if edited-here? {b nil (:a x) b} {(:a x) nil b (:a x)}))
                 (tree a b g (:a x) (:b x) (:g x))))
          (is (= [(if edited-here? "B, new title" "B")] (titles b)))
          (let [cards [in-b in-g (:in-a x) (:in-b x) (:in-g x)]]
            (if edited-here?
              ;; B went back to an older place with its edit. That does not correct the
              ;; document of cards that did not change. It is an older bug, with no loop in it.
              (is (= (set cards) (set (keys (apply roots in-a cards))) (set (keys (apply version-roots in-a cards)))))
              (is (= (zipmap cards (repeat (:a x))) (apply roots in-a cards) (apply version-roots in-a cards)))))
          (is (= [] (take-conflicts!))))))))

;; ── The two peers agree in the next sync at the latest ─────────────

(deftest an-older-client-keeps-the-topic-and-loses-nothing
  ;; It sends no `keep_place`, and it does not know the reason of the refusal.
  (when (e2e?)
    (let [{:keys [a b g in-a in-b in-g]} (synced-library!)
          y (synced-library!)
          call! @#'client/call!
          answers (atom [])]
      (move! b (:a y))
      (web-move! (:a y) b)
      (with-redefs-fn {#'client/waiting-keys (fn [_] #{})
                       #'client/call! (fn [method path & {:keys [json-body] :as more}]
                                        (let [answer (apply call! method path
                                                       (mapcat identity
                                                         (cond-> more json-body (update :json-body dissoc :keep_place))))]
                                          (when (= "/api/sync/upload" path) (swap! answers conj (:body answer)))
                                          answer))}
        client/sync-now!)
      (is (= [[b "invalid:parent-inside"]]
             (for [answer @answers {:strs [k reason]} (get answer "rejected")] [(get k "id") reason])))
      (is (= {:parent_id (:a y) :usn -1} (one db/ds "SELECT parent_id, usn FROM topics WHERE id = ?" b))
        "the topic stays here, and it is pending")
      (is (= #{in-a in-b in-g} (set (map :id (all db/ds "SELECT id FROM flashcards WHERE id = ANY(?)"
                                                (long-array [in-a in-b in-g]))))))
      (is (= [["topics" b]] (take-conflicts!)))
      (testing "after the update of the client, both peers have the same tree"
        (sync!)
        (is (= {a nil b a g b (:a y) b} (tree a b g (:a y))))
        (is (= (zipmap [in-a in-b in-g (:in-a y)] (repeat a)) (roots in-a in-b in-g (:in-a y))))
        (is (= [] (take-conflicts!)))))))

(deftest a-move-of-the-user-during-the-sync-does-not-hide-the-move-of-the-web
  (when (e2e?)
    (doseq [back? [false true]]
      (testing (if back? "the user takes the topic back out before the next sync" "the user leaves it there")
        (let [{:keys [a b g]} (synced-library!)
              {y :a} (synced-library!)
              upload! @#'client/upload-step!]
          (web-move! y b)
          (with-redefs-fn {#'client/upload-step! (fn [& args]
                                                   (let [xids (apply upload! args)]
                                                     (move! b y)
                                                     xids))}
            sync!)
          (is (= {b y y nil} (into {} (map (juxt :id :parent_id))
                               (all db/ds "SELECT id, parent_id FROM topics WHERE id = ANY(?)" (long-array [b y]))))
            "this desktop waits with the move of the web")
          (when back? (move! b nil))
          (sync!)
          (is (= {a nil b (when-not back? a) g b y b} (tree a b g y)))
          (is (= [] (take-conflicts!))))))))

(deftest a-change-of-places-that-a-long-transaction-holds-back-arrives-later
  (when (e2e?)
    (let [{:keys [a b g]} (synced-library!)]
      (web-move! b nil)
      (web-move! a b)
      ;; The new edit gives B a later place in the download, after the long transaction.
      (with-open [long-one (jdbc/get-connection @server-ds)]
        (jdbc/with-transaction [tx long-one]
          (one tx "SELECT pg_current_xact_id()::text")
          (rename! @server-ds b "B, new title")
          (sync!)
          (is (= {a nil b a} (into {} (map (juxt :id :parent_id))
                               (all db/ds "SELECT id, parent_id FROM topics WHERE id = ANY(?)" (long-array [a b]))))
            "only the move of A is here, and it cannot apply yet")))
      (sync!)
      (is (= {b nil a b g b} (tree a b g)))
      (is (= [] (take-conflicts!))))))
