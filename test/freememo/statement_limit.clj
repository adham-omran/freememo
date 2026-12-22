(ns freememo.statement-limit
  "A time limit for each statement of a test that can put a topic inside itself
   (plans/sync-correctness ticket 06). A query on such a loop never ends, and it stays
   on the PostgreSQL server after the JVM of the test ends.

   To remove a loop by hand, first run `SET session_replication_role = replica`. The
   summary trigger also walks up from the old parent, so without it the repair hangs."
  (:require [freememo.db :as db]
            [next.jdbc :as jdbc]))

(defn limited
  "A data source for the database `dbname`, with a limit of 5 s for each statement."
  [dbname]
  (jdbc/get-datasource (assoc db/db-config :dbname dbname :user (:username db/db-config)
                         :options "-c statement_timeout=5000")))

(defn with-statement-limit
  "Run `(f)` with the limit on each statement of `db/ds`."
  [f]
  (with-redefs [db/ds (limited (:dbname db/db-config))]
    (f)))
