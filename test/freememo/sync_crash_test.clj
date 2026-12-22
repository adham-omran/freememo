(ns freememo.sync-crash-test
  "plans/electron-local-db-sync.md 2.3, 6.3: a client stopped at each step of a
   sync resumes with no lost and no duplicated row.

   Opt-in, because it needs two things the suite does not start:
   - a freememo server JVM on SYNC_E2E_ORIGIN (e.g. http://127.0.0.1:8091),
     on the database SERVER_DB_NAME, and
   - this JVM started as a desktop: FREEMEMO_PEER=desktop, with DB_NAME naming
     a fresh, empty database it may set up.

   A stop is an exception thrown at the step boundary. Like a killed process,
   it ends the sync where it stands, and the open transaction rolls back. The
   server keeps whatever it already committed."
  (:require [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.db :as db]
            [freememo.desktop-auth :as auth]
            [freememo.desktop-link :as link]
            [freememo.peer :as peer]
            [freememo.sync-apply :as apply]
            [freememo.sync-client :as client]
            [freememo.sync-schema :as schema]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})
(def ^:private origin (System/getenv "SYNC_E2E_ORIGIN"))

(def ^:private server-ds
  (delay (jdbc/get-datasource {:dbtype "postgresql" :host (or (System/getenv "DB_HOST") "localhost")
                               :port (parse-long (or (System/getenv "DB_PORT") "5432"))
                               :dbname (System/getenv "SERVER_DB_NAME")
                               :user "cardmaker" :password (or (System/getenv "DB_PASSWORD") "dev")})))

(defn- one [ds sql & ps] (jdbc/execute-one! ds (into [sql] ps) opts))
(defn- all [ds sql & ps] (jdbc/execute! ds (into [sql] ps) opts))

(defn- bind-desktop!
  "A server account with a token and a block, and this desktop bound to it,
   as sign-in and `desktop/start!` leave it."
  []
  (let [s @server-ds
        u (:id (one s "INSERT INTO users (username) VALUES (?) RETURNING id" (str "crash-" (System/nanoTime))))
        token (str "crash-token-" u)
        tok (:id (one s "INSERT INTO desktop_tokens (user_id, token_hash) VALUES (?, ?) RETURNING id"
                   u (auth/sha256-hex token)))
        block (auth/allocate-block! s u tok)]
    (one s "INSERT INTO desktop_accounts (user_id, scm) VALUES (?, md5(random()::text)) RETURNING user_id" u)
    (db/setup-schema)
    (one db/ds "INSERT INTO users (id, username) VALUES (?, 'crash') RETURNING id" u)
    (one db/ds "INSERT INTO sync_state (singleton, user_id, server_origin) VALUES (true, ?, ?) RETURNING user_id" u origin)
    (one db/ds "INSERT INTO local_id_blocks VALUES (?, ?, ?) RETURNING block_start" (:start block) (:end block) (:start block))
    (link/configure! {:origin origin :token token :user-id u})
    u))

(defn- snapshot
  "The account's content on one peer: id → title and parent, and id → question."
  [ds u]
  {:topics (into {} (map (juxt :id (juxt :title :parent_id)))
             (all ds "SELECT id, title, parent_id FROM topics WHERE user_id = ?" u))
   :cards (into {} (map (juxt :id :question))
            (all ds "SELECT f.id, f.question FROM flashcards f JOIN topics t ON t.id = f.root_topic_id
                     WHERE t.user_id = ?" u))})

(defn- library!
  "A document on this desktop with a topic in it, and one in that. Each has a card."
  [u round]
  (reduce (fn [path title]
            (let [t (:id (one db/ds "INSERT INTO topics (user_id, parent_id, title) VALUES (?, ?, ?) RETURNING id"
                           u (peek path) (str title " " round)))]
              (one db/ds "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                          VALUES (?, ?, ?, 'a', 'basic') RETURNING id" t (or (first path) t) (str "card in " title " " round))
              (conj path t)))
    [] ["document" "moved" "child"]))

(defn- move-out!
  "Move the topic out of its document, and delete the document for good."
  [u [document moved _]]
  (db/reparent-topic! u moved nil)
  (one db/ds "DELETE FROM topics WHERE id = ? RETURNING id" document))

(defn- edit-both!
  "Edit one topic on this desktop, and then on the web."
  [topic]
  (one db/ds "UPDATE topics SET content = 'desktop, older' WHERE id = ? RETURNING id" topic)
  (one @server-ds "UPDATE topics SET content = 'web, newer' WHERE id = ? RETURNING id" topic))

(defn- work!
  "Changes on both peers, so every step of the next sync has something to do.
   It leaves the topics `library` as they are."
  [u round library]
  (let [d db/ds s @server-ds
        mine (fn [ds] (into [] (comp (map :id) (remove (set library)))
                        (all ds "SELECT id FROM topics WHERE user_id = ? ORDER BY id" u)))]
    (dotimes [i 3]
      (let [t (:id (one d "INSERT INTO topics (user_id, title) VALUES (?, ?) RETURNING id" u (str "desk " round "/" i)))]
        (one d "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                VALUES (?, ?, ?, 'a', 'basic') RETURNING id" t t (str "desk card " round "/" i))))
    (dotimes [i 2]
      (one s "INSERT INTO topics (user_id, title) VALUES (?, ?) RETURNING id" u (str "web " round "/" i)))
    (let [synced (filter #(< % schema/client-id-floor) (mine d))]
      (when-let [t (first synced)] (one d "UPDATE topics SET title = ? WHERE id = ? RETURNING id" (str "desk edit " round) t))
      (when-let [t (second synced)] (one d "DELETE FROM topics WHERE id = ? RETURNING id" t)))
    (let [desk-made (filter #(>= % schema/client-id-floor) (mine s))]
      (when-let [t (first desk-made)] (one s "UPDATE topics SET title = ? WHERE id = ? RETURNING id" (str "web edit " round) t))
      (when-let [t (second desk-made)] (one s "DELETE FROM topics WHERE id = ? RETURNING id" t)))))

(defn- stop-on-call
  "A replacement for `f` that throws on call number `n`, and runs `f` on
   every other call."
  [f n]
  (let [calls (atom 0)]
    (fn [& args]
      (if (= n (swap! calls inc))
        (throw (ex-info "stopped by the test" {:type ::stopped}))
        (apply f args)))))

(def ^:private stops
  "Each step boundary of `sync-client/run-sync!`, as the var to break."
  [[:after-meta #'client/graves-step! 1]
   [:before-moves #'client/send-moves! 1]
   [:inside-moves #'client/changed-places 1]
   [:after-moves #'client/exchange-graves! 2]
   ;; The first exchange takes the moves of the web, and then it applies the graves.
   [:inside-early-download #'apply/apply-rows! 1]
   [:before-put-back #'client/server-places 1]
   [:inside-put-back #'db/set-topic-parent! 1]
   [:after-early-download #'apply/apply-graves! 1]
   [:inside-topic-graves-apply #'apply/apply-graves! 2]
   [:after-topic-upload-commit #'client/settle-upload! 1]
   [:after-card-upload-commit #'client/settle-upload! 2]
   [:inside-settle #'apply/apply-rows! 2]
   [:inside-download #'apply/apply-rows! 4]
   [:before-checkpoint #'client/record! 2]
   [:inside-sanity #'client/sane? 1]])

(deftest a-sync-stopped-at-each-step-resumes-with-no-lost-or-duplicated-row
  (when (and origin (peer/desktop?))
    (let [u (bind-desktop!)]
      (is (= :idle (:state (client/sync-now!))) "the first sync")
      (doseq [[[step v n] round] (map vector stops (range))]
        (testing (name step)
          (let [[_ moved child :as library] (library! u round)
                [_ web-moved web-child :as web-library] (library! u (str round " web"))
                ;; The topic of each `guest` moves into its `host` on one peer, and the
                ;; other peer deletes the host.
                [guest host web-guest web-host] (mapv #(library! u (str round " " %))
                                                  ["guest" "host" "web guest" "web host"])
                _ (is (= :idle (:state (client/sync-now!))) "both peers have the documents")
                _ (work! u round (concat library web-library guest host web-guest web-host))
                _ (move-out! u library)
                _ (with-redefs [db/ds @server-ds] (move-out! u web-library))
                _ (db/reparent-topic! u (second guest) (first host))
                _ (one @server-ds "DELETE FROM topics WHERE id = ? RETURNING id" (first host))
                _ (with-redefs [db/ds @server-ds] (db/reparent-topic! u (second web-guest) (first web-host)))
                _ (one db/ds "DELETE FROM topics WHERE id = ? RETURNING id" (first web-host))
                _ (edit-both! child)
                _ (one db/ds "UPDATE topics SET content = 'edited here' WHERE id = ? RETURNING id" web-moved)
                stopped (with-redefs-fn {v (stop-on-call @v n)} client/sync-now!)
                _ (one db/ds "UPDATE flashcards SET answer = 'edited after the stop' WHERE topic_id = ? RETURNING id" moved)
                resumed (client/sync-now!)
                desk (snapshot db/ds u)
                serv (snapshot @server-ds u)]
            (is (= :error (:state stopped)) "the stop ended that sync")
            (is (= :idle (:state resumed)) (str "the next sync completes: " (:error resumed)))
            (is (= (:topics serv) (:topics desk)) "same topics on both peers")
            (is (= (:cards serv) (:cards desk)) "same cards on both peers")
            (is (= [nil moved] (map #(second (get (:topics serv) %)) [moved child])) "the moved topic kept its child")
            (is (= [nil web-moved] (map #(second (get (:topics serv) %)) [web-moved web-child]))
              "and so did the topic that the web moved")
            (doseq [[document moved child] [guest web-guest]]
              (is (= [nil document moved] (map #(second (get (:topics serv) %)) [document moved child]))
                "a topic that moved into a deleted document is in its old one"))
            (is (= [] (keep (:topics serv) (concat host web-host))) "and the deleted documents are gone")
            (is (every? (set (vals (:cards serv))) (for [r (map #(str round %) ["" " web" " guest" " web guest"]) t ["moved" "child"]]
                                                     (str "card in " t " " r)))
              "and their cards")
            (is (zero? (:n (one db/ds "SELECT count(*) AS n FROM topics WHERE usn = -1"))) "nothing left pending")
            (is (zero? (:n (one db/ds "SELECT count(*) AS n FROM sync_conflicts"))) "no row was refused")
            (is (= (count (:cards serv)) (count (set (vals (:cards serv))))) "no card duplicated")
            (doseq [[peer ds] [["desktop" db/ds] ["web" @server-ds]]]
              (is (= "web, newer" (:content (one ds "SELECT content FROM topics WHERE id = ?" child))) peer)
              (is (= "edited here" (:content (one ds "SELECT content FROM topics WHERE id = ?" web-moved))) peer)
              (is (= ["desktop, older"] (mapv :content (all ds "SELECT content FROM topic_versions WHERE topic_id = ?" child)))
                (str peer ": the older edit is in the history once"))
              ;; The server cannot tell an upload of the stopped sync from an edit
              ;; elsewhere. So the text of before the stop can be in the history.
              (is (contains? #{[] ["a"]}
                    (mapv :answer (all ds "SELECT answer FROM card_versions WHERE scope_id IN
                                           (SELECT id FROM flashcards WHERE topic_id = ?)" moved)))
                (str peer ": the card has no other lost text")))))))))
