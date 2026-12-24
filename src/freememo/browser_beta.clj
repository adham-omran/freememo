(ns freememo.browser-beta
  "The evidence of the beta of the browser app, which decides if the browser app can take the
   place of the Electric app. Nothing here changes the data of an account.

   **\"No lost row.\"** Each of these log lines has `:user-id` and `:token-id`, the
   row of the browser in `desktop_tokens`:

   | Id                 | Level      | Says                                            |
   |--------------------|------------|-------------------------------------------------|
   | `::rejected-rows`  | warn, info | rows that the server refused. info: they go again |
   | `::rejected-file`  | warn       | a file with no room. Its row stays in the browser |
   | `::conflict-rows`  | warn       | changes that a browser put in its conflict list |
   | `::deleted-copy`   | warn       | a browser deleted its copy of the data. Changes can be lost |
   | `::counts-differ`  | warn       | tables whose number of rows is not the same     |
   | `::counts-agree`   | info       | a daily comparison that found no difference     |

   A line names a row with its key only. It never holds the text of a person.

   **The clock.** The beta runs for 4 weeks from the day when the first account follows the
   link in Settings. `followed!` records that day."
  (:require [clojure.string :as str]
            [freememo.db :as db]
            [freememo.sync-apply :as apply]
            [taoensso.telemere :as tel])
  (:import (java.time Instant)))

(defn- reason-code
  "`reason` without the message of PostgreSQL, which can quote the row:
   `invalid:23514:ERROR: ... Failing row contains (...)` gives `invalid:23514`."
  [reason]
  (str/join ":" (take 2 (str/split (str reason) #":"))))

(defn- log-rows!
  "Write one line for each table and reason of `rows`, wire rows with a \"reason\".
   `more` gives the other data of a line from its reason, as a map or nil."
  [id {:keys [user-id token-id]} rows text more]
  (doseq [[[table reason] same] (group-by (juxt #(get % "t") #(reason-code (get % "reason"))) rows)
          :let [more (more reason)]]
    (tel/log! {:level (if (:goes-again more) :info :warn) :id id
               :data (merge {:user-id user-id :token-id token-id :table table :reason reason
                             :keys (mapv #(get % "k") same) :count (count same)}
                       more)}
      (format "%s: %d of %s (%s)" text (count same) table reason))))

(defn log-rejected!
  "Write the rows that an upload of the browser `holder` could not store.
   `:early?` and `:last-round?` say which part of an upload this was. A row goes again
   when a later part can store it (`sync-apply/waiting-reasons`), and then it is no loss."
  [holder rejected {:keys [early? last-round?]}]
  (log-rows! ::rejected-rows holder rejected "The server refused rows of a browser app sync"
    (fn [reason]
      {:goes-again (boolean (or early? (and (not last-round?) (apply/waiting-reasons reason))))})))

(defn log-rejected-file!
  "Write that a file of `bytes` bytes from the browser `holder` had no room. A browser sends
   the file before its row, so an upload never names this row, and `log-rejected!` cannot."
  [{:keys [user-id token-id]} sha256 bytes]
  (tel/log! {:level :warn :id ::rejected-file
             :data {:user-id user-id :token-id token-id :reason "storage-quota" :sha256 sha256 :bytes bytes}}
    "The server refused a file of a browser app sync (storage-quota)"))

(defn log-conflicts!
  "Write the rows that the browser `holder` put in its conflict list, its
   table `sync_conflicts`. That table is only in the browser, so it reports each row once."
  [holder rows]
  (log-rows! ::conflict-rows holder rows "A browser app sync put changes in the conflict list" (constantly nil)))

(defn log-deleted-copy!
  "Write that a browser deleted its copy of the data. `holder` is the older sign-in, which the
   browser had with that copy, and `used-ms` is its last use. The server cannot know if the copy
   had changes that were not sent, so the line says only that a loss is possible."
  [{:keys [user-id token-id]} used-ms]
  (tel/log! {:level :warn :id ::deleted-copy
             :data {:user-id user-id :token-id token-id :last-used (Instant/ofEpochMilli used-ms)}}
    "A browser deleted its copy of the data. Changes that were not sent can be lost"))

(defn log-counts!
  "Write the result of a daily comparison. `different` is {table [browser server]}, and
   `rows` is the number of the rows that the browser has."
  [{:keys [user-id token-id]} rows different]
  (if (empty? different)
    (tel/log! {:level :info :id ::counts-agree :data {:user-id user-id :token-id token-id :rows rows}}
      "A browser and the server have the same number of rows")
    (tel/log! {:level :warn :id ::counts-differ :data {:user-id user-id :token-id token-id :tables different}}
      "A browser and the server have different numbers of rows")))

(defn followed!
  "Record that `user-id` followed the link to the browser app.
   Post: one `browser_app_followed` row in `user_events`, with the time of the first click. The
         oldest one of all accounts is the start of the beta. It never throws: the page is
         open already, and nobody can act on a failure there."
  [user-id]
  (try
    (when (db/insert-first-user-event! user-id "browser_app_followed")
      (tel/log! {:level :info :id ::first-follow :data {:user-id user-id}} "An account followed the link to the browser app"))
    (catch Exception e
      (tel/error! {:id ::followed} e)))
  nil)
