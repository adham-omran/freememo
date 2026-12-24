(ns freememo.undo-window-test
  "A person can undo a delete for 24 hours (ticket 36 of the browser app).

   `freememo.undo-window` has the one definition. The first tests read the sources and
   need no database. The last ones move the time of an entry to each side of the
   deadline. Then they look at the log, at the check of the deadline and at each purge.
   They skip when PostgreSQL is down."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.assistant :as assistant]
            [freememo.command-targets :as targets]
            [freememo.commands :as commands]
            [freememo.curriculum :as curriculum]
            [freememo.db :as db]
            [freememo.landing-copy :as landing]
            [freememo.legal-copy :as legal]
            [freememo.staged-delete :as staged-delete]
            [freememo.undo :as undo]
            [freememo.undo-window :as window]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]))

(def ^:private opts {:builder-fn rs/as-unqualified-lower-maps})

(defn- one [sql & params] (jdbc/execute-one! db/ds (into [sql] params) opts))

(defn- db-up? []
  (try (some? (one "SELECT 1 AS x FROM undo_log LIMIT 1")) true (catch Exception _ false)))

;; ── The definition and the texts ───────────────────────────────────

(deftest the-window-is-24-hours
  (is (= 24 window/hours))
  (is (= "24 hours" window/label))
  (is (= "The 24-hour recovery window has ended." window/ended)))

(deftest no-source-has-a-window-of-its-own
  (let [length #"(?i)\b(12|24|twelve|twenty-four)[- ]?h(ours?)?\b"
        about-undo #"(?i)undo|delet|recover|staged|occurred_at|hidden|purge"
        ;; These two have no requires. The next test compares their text.
        allowed #{"src/freememo/undo_window.cljc" "src/freememo/legal_copy.cljc" "src/freememo/landing_copy.cljc"}
        found (for [^java.io.File file (file-seq (io/file "src"))
                    :let [path (str/replace (.getPath file) "\\" "/")]
                    :when (and (re-find #"\.clj[cs]?$" path) (not (allowed path)))
                    [i line] (map-indexed vector (str/split-lines (slurp file)))
                    :when (and (re-find length line) (re-find about-undo line))]
                (str path ":" (inc i) ": " (str/trim line)))]
    (is (empty? found) (str "Read freememo.undo-window instead:\n" (str/join "\n" found)))))

(deftest the-texts-with-no-requires-name-the-window
  (is (str/includes? (pr-str legal/privacy-sections)
        (str "FreeMemo holds it for " window/label " so that you can undo the deletion.")))
  (is (str/includes? (pr-str landing/features)
        (str "Topic deletion has a " window/hours "-hour undo window"))))

(deftest the-questions-name-the-window
  (is (str/includes? (targets/delete-prompt 1 0) (str "You can undo for " window/label ".")))
  (is (str/includes? (get-in commands/registry [:delete-topic :menu-input :prompt])
        (str "You can undo for " window/label "."))))

;; ── The deadline ───────────────────────────────────────────────────

(defn- with-user [f]
  (let [user-id (:id (one "INSERT INTO users (username) VALUES (?) RETURNING id" (str "window-" (System/nanoTime))))]
    (try (f user-id)
      (finally (one "DELETE FROM topics WHERE user_id = ?" user-id)
        (one "DELETE FROM users WHERE id = ?" user-id)))))

(defn- age!
  "Give the entry the age `age`, for example \"23 hours 59 minutes\"."
  [entry-id age]
  (one "UPDATE undo_log SET occurred_at = now() - ?::interval WHERE id = ?" age entry-id))

(def ^:private deletes
  "Each kind of delete that a purge ends: how to make one, its purge, and the table of its root."
  {"a document"
   {:make! (fn [user-id]
             (let [id (:topics/id (db/create-topic! {:user-id user-id :title "Deleted"}))]
               {:id id :entry-id (:entry-id (staged-delete/stage-deletion! user-id id false))}))
    :purge! db/purge-staged-documents! :table "topics"}
   "a curriculum"
   {:make! (fn [user-id]
             (let [id (curriculum/create-curriculum! user-id {:title "Deleted" :daily-minutes 30 :study-weekdays []})]
               {:id id :entry-id (:entry-id (curriculum/stage-curriculum-for-deletion! user-id id))}))
    :purge! db/purge-staged-curricula! :table "curricula"}
   "a chat"
   {:make! (fn [user-id]
             (let [topic-id (:topics/id (db/create-topic! {:user-id user-id :title "Has a chat"}))
                   id (:id (one "INSERT INTO assistant_chats (user_id, root_topic_id, title, provider_session_id)
                                    VALUES (?, ?, 'Deleted', ?) RETURNING id"
                             user-id topic-id (str (random-uuid))))]
               (assistant/stage-chat-deletion! user-id id)
               {:id id :entry-id (:staged_delete_id (one "SELECT staged_delete_id FROM assistant_chats WHERE id = ?" id))}))
    :purge! db/purge-staged-assistant-chats! :table "assistant_chats"}})

(deftest a-delete-ends-after-24-hours
  (when (db-up?)
    (doseq [[what {:keys [make! purge! table]}] deletes]
      (with-user
        (fn [user-id]
          (testing what
            (let [{:keys [id entry-id]} (make! user-id)
                  here? #(some? (one (str "SELECT id FROM " table " WHERE id = ?") id))
                  listed? #(boolean (some (comp #{entry-id} :id) (db/get-undo-entries user-id)))]
              (age! entry-id "23 hours 59 minutes")
              (purge!)
              (is (here?) "the purge keeps it before the deadline")
              (is (listed?) "Action history lists it")
              (is (db/undo-entry-within-window? entry-id))
              (age! entry-id "24 hours 1 minute")
              (is (not (listed?)))
              (is (not (db/undo-entry-within-window? entry-id)))
              (is (= {:ok? false :error window/ended} (select-keys (undo/undo-entry! user-id entry-id) [:ok? :error])))
              (purge!)
              (is (not (here?)) "the purge takes it after the deadline")
              (is (nil? (db/get-undo-entry entry-id))))))))))

(deftest the-log-keeps-an-ordinary-entry-for-24-hours
  (when (db-up?)
    (with-user
      (fn [user-id]
        (let [add! #(db/insert-undo-entry! user-id "remove-pin" "pin" [0] [])
              young (add!) old (add!)]
          (age! young "23 hours 59 minutes")
          (age! old "24 hours 1 minute")
          (add!)
          (is (some? (db/get-undo-entry young)))
          (is (nil? (db/get-undo-entry old))))))))

(deftest a-pdf-split-can-be-undone-for-24-hours
  (when (db-up?)
    (with-user
      (fn [user-id]
        (let [entry-id (db/insert-undo-entry! user-id "split-pdf" "document" [0] [])
              live? #(jdbc/with-transaction [tx db/ds] (:live (db/lock-split-pdf-undo tx user-id entry-id)))]
          (age! entry-id "23 hours 59 minutes")
          (is (true? (live?)))
          (age! entry-id "24 hours 1 minute")
          (is (false? (live?))))))))
