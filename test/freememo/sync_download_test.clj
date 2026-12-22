(ns freememo.sync-download-test
  "One download through `sync-server/download-handler`, with Ring request maps
   as the Local Install and the browser app send them (Sync Protocol 1).

   Needs PostgreSQL with the server schema on `db/ds`. The tests skip when it
   is down."
  (:require [clojure.test :refer [deftest is testing]]
            [cheshire.core :as json]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [freememo.db :as db]
            [freememo.desktop-auth :as auth]
            [freememo.sync-server :as server])
  (:import [java.io ByteArrayInputStream]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(defn- db-up? []
  (try (jdbc/execute-one! db/ds ["SELECT freememo_sync_peer()"]) true (catch Exception _ false)))

(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))

(defn- account!
  "A user in its trial, with a token. Returns {:user :token}."
  []
  (let [u (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "download-" (System/nanoTime))))
        token (str "download-token-" u "-" (System/nanoTime))]
    (one "INSERT INTO desktop_tokens (user_id, token_hash) VALUES (?, ?)" u (auth/sha256-hex token))
    (one "INSERT INTO desktop_accounts (user_id, scm) VALUES (?, 'download')" u)
    {:user u :token token}))

(defn- topic! [u title]
  (:id (one "INSERT INTO topics (user_id, title) VALUES (?, ?) RETURNING id" u title)))

(defn- card! [topic question]
  (:id (one "INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
             VALUES (?, ?, ?, 'a', 'basic') RETURNING id" topic topic question)))

(defn- setting! [u k]
  (one "INSERT INTO settings (user_id, key, value) VALUES (?, ?, 'v')" u k))

(defn- request [token body]
  (server/download-handler
    {:request-method :post
     :headers {"authorization" (str "Bearer " token)}
     :body (ByteArrayInputStream. (.getBytes (json/generate-string body) "UTF-8"))}))

(defn- settle!
  "Wait until a new window holds every row written before this call. The window
   ends at the oldest open transaction of the whole PostgreSQL server, so
   another session can hold it back."
  []
  (let [written (:x (one "SELECT pg_current_xact_id()::text::bigint AS x"))
        deadline (+ (System/currentTimeMillis) 20000)]
    (while (and (<= (server/snapshot-xmin db/ds) written) (< (System/currentTimeMillis) deadline))
      (Thread/sleep 20))))

(defn- page! [token body]
  (when-not (:to body) (settle!))
  (let [response (request token body)]
    (assert (= 200 (:status response)) (str "HTTP " (:status response) " " (:body response)))
    (json/parse-string (:body response))))

(defn- pages!
  "Every page of one download, in order. `body` goes with each request."
  [token body]
  (loop [cursor nil to nil pages []]
    (let [page (page! token (cond-> (assoc body :cursor cursor) to (assoc :to to)))
          pages (conj pages page)]
      (if-let [cursor (get page "cursor")]
        (recur cursor (get page "to") pages)
        pages))))

(defn- rows [pages] (mapcat #(get % "rows") pages))

(defn- tables-of [pages] (set (map #(get % "t") (rows pages))))

;; ── The tables list ────────────────────────────────────────────────

(deftest a-request-with-a-tables-list-gets-only-those-tables
  (when (db-up?)
    (let [{:keys [user token]} (account!)
          t (topic! user "T")]
      (card! t "q")
      (setting! user "download.k")
      (is (= #{"topics" "settings"} (tables-of (pages! token {:from 0 :tables ["settings" "topics"]}))))
      (testing "with no list, every synced table comes"
        (is (= #{"topics" "flashcards" "settings"} (tables-of (pages! token {:from 0}))))))))

(deftest a-list-with-an-unknown-table-is-refused
  ;; A silent answer with no rows would look like an empty table.
  (when (db-up?)
    (let [{:keys [token]} (account!)]
      (doseq [tables [["topics" "users"] ["topics" 7] "topics" {"topics" true}]]
        (is (= 400 (:status (request token {:from 0 :tables tables}))) (pr-str tables)))
      (testing "an empty list names no table"
        (is (= [[]] (map #(get % "rows") (pages! token {:from 0 :tables []}))))))))

;; ── The page query ─────────────────────────────────────────────────

(deftest a-download-of-many-pages-sends-each-row-once-in-key-order
  ;; 700 cards put one page end inside `flashcards`. 700 schedules on 350 cards
  ;; put another inside `card_schedules`, whose key has two columns.
  (when (db-up?)
    (let [{:keys [user token]} (account!)
          t (topic! user "T")
          _ (jdbc/execute! db/ds ["INSERT INTO flashcards (topic_id, root_topic_id, question, answer, kind)
                                   SELECT ?, ?, 'q' || g, 'a', 'basic' FROM generate_series(1, 700) g" t t])
          _ (jdbc/execute! db/ds ["INSERT INTO card_schedules (flashcard_id, ord)
                                   SELECT c.id, o FROM (SELECT id FROM flashcards WHERE topic_id = ? ORDER BY id LIMIT 350) c,
                                                       generate_series(0, 1) o" t])
          pages (pages! token {:from 0 :tables ["topics" "flashcards" "card_schedules"]})
          keys-of (fn [table] (for [{:strs [t k]} (rows pages) :when (= table t)] (mapv k (sort (keys k)))))
          stored (fn [sql] (mapv (comp vec vals) (jdbc/execute! db/ds [sql t] opts)))]
      (is (= [500 500 401] (map #(count (get % "rows")) pages)))
      (is (= (stored "SELECT id FROM flashcards WHERE topic_id = ? ORDER BY id") (keys-of "flashcards")))
      (is (= (stored "SELECT s.flashcard_id, s.ord FROM card_schedules s JOIN flashcards f ON f.id = s.flashcard_id
                      WHERE f.topic_id = ? ORDER BY 1, 2")
             (keys-of "card_schedules"))))))

(deftest a-page-builds-the-json-of-its-own-rows-only
  ;; A jsonb string holds at most 268435455 bytes, so the JSON of the last topic
  ;; cannot be built. A page query that builds the JSON of every row that is left
  ;; fails on the first page.
  (when (db-up?)
    (let [{:keys [user token]} (account!)
          _ (jdbc/execute! db/ds ["INSERT INTO topics (user_id, title) SELECT ?, 'T' FROM generate_series(1, 500)" user])
          last-topic (topic! user "last")]
      (try
        (one "UPDATE topics SET content = repeat('x', 268435456) WHERE id = ?" last-topic)
        (let [page (page! token {:from 0 :tables ["topics"]})]
          (is (= 500 (count (get page "rows"))))
          (is (some? (get page "cursor")) "the last topic is on the next page"))
        (finally (one "DELETE FROM topics WHERE id = ?" last-topic))))))

;; ── The row count of the window ────────────────────────────────────

(defn- topics! [u n]
  (jdbc/execute! db/ds ["INSERT INTO topics (user_id, title) SELECT ?, 'T' FROM generate_series(1, ?)" u n]))

(deftest the-first-page-returns-the-row-count-of-the-window
  (when (db-up?)
    (let [{:keys [user token]} (account!)]
      (topics! user 1100)
      (doseq [k ["a" "b" "c"]] (setting! user k))
      (testing "for every synced table"
        (is (= [1103 nil nil] (map #(get % "total_rows") (pages! token {:from 0})))))
      (testing "for the tables of the list"
        (is (= [1100 nil nil] (map #(get % "total_rows") (pages! token {:from 0 :tables ["topics"]}))))
        (is (= [3] (map #(get % "total_rows") (pages! token {:from 0 :tables ["settings"]})))))
      (testing "a window with no row counts 0"
        (is (= [0] (map #(get % "total_rows") (pages! token {:from 0 :tables ["media"]}))))))))

(deftest the-row-count-covers-the-window-and-not-the-account
  (when (db-up?)
    (let [{:keys [user token]} (account!)
          _ (topics! user 10)
          from (get (peek (pages! token {:from 0})) "to")
          _ (topics! user 600)
          upload (:usn (one "SELECT max(usn) AS usn FROM topics WHERE user_id = ?" user))
          _ (topics! user 501)]
      (is (= 1101 (get (first (pages! token {:from from})) "total_rows")))
      (testing "without the rows that the client just uploaded"
        (is (= 501 (get (first (pages! token {:from from :exclude [upload]})) "total_rows")))))))
