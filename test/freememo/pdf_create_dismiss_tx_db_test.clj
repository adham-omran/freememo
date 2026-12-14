(ns freememo.pdf-create-dismiss-tx-db-test
  "The PDF-topic create and the dismiss take a caller's transaction, so that
   one operation can create several PDFs and dismiss the original together.
   Needs PostgreSQL; skips when it is not reachable."
  (:require [clojure.test :refer [deftest is]]
            [freememo.db :as db]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- one [sql & args]
  (jdbc/execute-one! db/ds (into [sql] args) {:builder-fn rs/as-unqualified-maps}))

(defn- all [sql & args]
  (jdbc/execute! db/ds (into [sql] args) {:builder-fn rs/as-unqualified-maps}))

(defn- with-user [test!]
  (when (try (one "SELECT 1") (catch Exception _ nil))
    (db/setup-schema)
    (let [user (:id (one "INSERT INTO users(username) VALUES (?) RETURNING id" (str (random-uuid))))]
      (try (test! user)
           (finally
             (one "DELETE FROM topics WHERE user_id=?" user)
             (one "DELETE FROM sources WHERE user_id=?" user)
             (one "DELETE FROM users WHERE id=?" user))))))

(defn- counts [user]
  {:topics (:n (one "SELECT count(*) n FROM topics WHERE user_id=?" user))
   :files (:n (one "SELECT count(*) n FROM topic_files f JOIN topics t ON t.id=f.topic_id WHERE t.user_id=?" user))
   :sources (:n (one "SELECT count(*) n FROM sources WHERE user_id=?" user))
   :usage (:usage_bytes (one "SELECT usage_bytes FROM users WHERE id=?" user))})

(deftest create-in-callers-transaction-commits-with-it
  (with-user
    (fn [user]
      (let [bytes (.getBytes "%PDF-x")
            made (jdbc/with-transaction [tx db/ds]
                   (db/create-pdf-topic-tx! tx user "Tx Book.pdf" bytes (count bytes) 3))
            id (:topics/id made)]
        (is (= 4 (:topics (counts user))))
        (is (= 3 (:n (one "SELECT count(*) n FROM topics WHERE parent_id=? AND kind='page'" id))))
        (is (= (count bytes) (:usage (counts user))))))))

(deftest create-rollback-leaves-nothing
  (with-user
    (fn [user]
      (let [before (counts user)
            bytes (.getBytes "%PDF-x")]
        (is (thrown? Exception
              (jdbc/with-transaction [tx db/ds]
                (db/create-pdf-topic-tx! tx user "Gone.pdf" bytes (count bytes) 2)
                (throw (ex-info "abort" {})))))
        (is (= before (counts user)))))))

(deftest wrapper-still-creates
  (with-user
    (fn [user]
      (let [bytes (.getBytes "%PDF-x")
            made (db/create-pdf-topic! user "Wrapped.pdf" bytes (count bytes) 2)]
        (is (:topics/id made))
        (is (= 3 (:topics (counts user))))))))

(deftest one-topic-dismiss-marks-only-that-topic
  (with-user
    (fn [user]
      (let [root (:id (one "INSERT INTO topics(user_id,kind,title) VALUES (?,'pdf','B') RETURNING id" user))
            page (:id (one "INSERT INTO topics(user_id,parent_id,kind,title,page_number) VALUES (?,?,'page','P',1) RETURNING id" user root))
            ext (:id (one "INSERT INTO topics(user_id,parent_id,kind,title,is_extract) VALUES (?,?,'extract','E',true) RETURNING id" user page))
            res (jdbc/with-transaction [tx db/ds]
                  (db/dismiss-topic-only-tx! tx user root))]
        (is (= {:count 1} res))
        (is (db/topic-dismissed? root))
        (is (not (db/topic-dismissed? page)))
        (is (not (db/topic-dismissed? ext)))
        (is (= 1 (:n (one "SELECT count(*) n FROM topic_repetitions WHERE topic_id=? AND event_type='dismiss'" root))))
        (is (nil? (jdbc/with-transaction [tx db/ds]
                    (db/dismiss-topic-only-tx! tx (inc user) root))))))))

(deftest dismiss-in-callers-transaction-rolls-back
  (with-user
    (fn [user]
      (let [root (:id (one "INSERT INTO topics(user_id,kind,title) VALUES (?,'pdf','B') RETURNING id" user))
            page (:id (one "INSERT INTO topics(user_id,parent_id,kind,title,page_number) VALUES (?,?,'page','P',1) RETURNING id" user root))]
        (is (thrown? Exception
              (jdbc/with-transaction [tx db/ds]
                (db/dismiss-topic-tx! tx user root)
                (throw (ex-info "abort" {})))))
        (is (not (db/topic-dismissed? root)))
        (is (empty? (all "SELECT 1 FROM topic_repetitions WHERE topic_id=?" root)))
        (jdbc/with-transaction [tx db/ds]
          (is (= {:count 2} (db/dismiss-topic-tx! tx user root))))
        (is (db/topic-dismissed? page))
        (is (= {:count 2} (db/undismiss-topic! user root)))
        (is (not (db/topic-dismissed? root)))))))
