(ns freememo.pdf-version-db-test
  "The version of a stored PDF, which the viewer puts in the name of its browser copy.
   Two files with one version show the pages of the wrong one."
  (:require [clojure.test :refer [deftest is]]
            [freememo.db :as db]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(defn- one [& sql] (jdbc/execute-one! db/ds (vec sql) {:builder-fn rs/as-unqualified-lower-maps}))
(defn- db-up? [] (try (one "SELECT 1 FROM topic_files LIMIT 0") true (catch Exception _ false)))

(deftest each-stored-file-has-its-own-version
  (if-not (db-up?)
    (println "SKIP freememo.pdf-version-db-test: no reachable freememo.db/ds")
    (let [user (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "pdf-version-" (System/nanoTime))))
          topic (:id (one "INSERT INTO topics (user_id, title, kind, is_live) VALUES (?, 'Live', 'pdf', true) RETURNING id" user))
          version #(db/topic-file-version topic)
          store! (fn [text] (let [data (.getBytes ^String text)]
                              (db/commit-live-append! user topic data (count data) 0 0 0)
                              (version)))]
      (try
        (is (nil? (version)) "no file has no version")
        (let [first-one (store! "12345678")]
          (is (re-matches #"\d+-8" first-one) "it goes into a URL as it is")
          (is (= first-one (version)) "a second read has the same version")
          (is (= 0 (db/count-pages topic)))
          (is (not= first-one (store! "abcdefgh")) "other bytes with the same size and the same number of pages")
          (one "UPDATE topics SET title = 'Renamed' WHERE id = ?" topic)
          (let [now (version)]
            (one "INSERT INTO topic_files (topic_id, role, file_data, file_size, mime_type) VALUES (?, 'audio', 'x', 1, 'audio/mpeg')" topic)
            (is (= now (version)) "a change of the topic, or of its sound, keeps the browser copy"))
          ;; What another database behind the same address does: the same topic id, and another file.
          (one "DELETE FROM topic_files WHERE topic_id = ?" topic)
          (is (not= first-one (store! "12345678"))))
        (finally (one "DELETE FROM users WHERE id = ?" user))))))
