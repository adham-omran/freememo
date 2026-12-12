(ns freememo.announcements
  "Release notes for one account. Each entry has independent display and read markers."
  (:require [cheshire.core :as json]
            [clj-http.client :as http]
            [freememo.db :as db]
            [freememo.desktop-link :as link]
            [freememo.desktop-version :as version]
            [freememo.markdown :as md]
            [freememo.peer :as peer]
            [freememo.release-notes :as notes]
            [freememo.sync-client :as sync]
            [freememo.sync-server :as server]
            [freememo.commands :as commands]
            [next.jdbc :as jdbc]
            [taoensso.telemere :as tel]))

(def catalog (delay (notes/entries)))

(defn- known? [ids]
  (and (vector? ids) (seq ids)
       (= (count ids) (count (set ids)))
       (every? (set (map :id @catalog)) ids)))

(defn content [ids]
  (when (known? ids)
    (let [selected (set ids)]
      (mapv (fn [{:keys [id markdown]}]
              {:id id :date (str (subs id 1 5) "-" (subs id 5 7) "-" (subs id 7 9))
               :html (md/parse-markdown markdown)})
        (filter #(selected (:id %)) @catalog)))))

(def ^:private start "whats-new:since")
(defn- shown [id] (str "whats-new:shown:" id))
(defn- read-key [id] (str "whats-new:read:" id))

(defn summary
  "The starting entry is unread but never opens automatically. A rollback can
   hide that entry. In that case, keep all older entries in history."
  [ids settings]
  (let [since (get settings start)
        before (take-while #(not= % since) ids)
        eligible (cond
                   (= "empty" since) ids
                   (some #{since} ids) (concat before [since])
                   :else [])
        unread (filterv #(not (get settings (read-key %))) eligible)]
    {:unread unread
     :pending (filterv #(and (not= since %) (not (get settings (shown %)))) unread)
     :history ids}))

(defn- settings [conn user-id]
  (into {} (map (juxt :settings/key :settings/value))
    (jdbc/execute! conn ["SELECT key, value FROM settings
                          WHERE user_id = ? AND starts_with(key, 'whats-new:')" user-id])))

(defn- synced? [user-id]
  (or (not (peer/desktop?))
      (and (= user-id (link/user-id))
           (let [{:keys [online library-ready state last-sync-at error full-sync-required]} (sync/status)]
             (and online library-ready (= :idle state) last-sync-at (not error) (not full-sync-required))))))

(defn status [user-id]
  (let [ids (mapv :id @catalog)
        existing (settings db/ds user-id)
        latest (or (first ids) "empty")]
    (summary ids
      (cond
        (get existing start) existing
        (not (synced? user-id)) (assoc existing start latest)
        :else
        (do
          (jdbc/execute! db/ds ["INSERT INTO settings (user_id, key, value) VALUES (?, ?, ?)
                                 ON CONFLICT (user_id, key) DO NOTHING" user-id start latest])
          (settings db/ds user-id))))))

(defn- release! [conn user-id ticket]
  (jdbc/execute! conn ["UPDATE users SET announcement_claim = NULL, announcement_until = NULL
                         WHERE id = ? AND announcement_claim = ?" user-id ticket]))

(defn- acquire! [user-id ids]
  ;; Recheck markers after winning the row. Another tab can confirm display
  ;; between this tab's last refresh and the start of the transaction.
  (let [ticket (str (random-uuid))]
    (status user-id)
    (jdbc/with-transaction [tx db/ds]
      (when (jdbc/execute-one! tx ["UPDATE users SET announcement_claim = ?,
                                        announcement_until = now() + interval '30 seconds'
                                     WHERE id = ? AND (announcement_until IS NULL OR announcement_until < now())
                                     RETURNING id" ticket user-id])
        (let [state (summary (mapv :id @catalog) (settings tx user-id))
              pending (filterv (set ids) (:pending state))]
          (if (seq pending)
            {:ticket ticket :ids pending}
            (do (release! tx user-id ticket) nil)))))))

(defn- mark! [user-id ids marker]
  (when (known? ids)
    (db/set-settings! user-id (into {} (map #(vector (marker %) "1")) ids))
    (commands/bump-channels! user-id #{:settings-refresh})
    true))

(defn- confirm! [user-id ids ticket]
  (when (mark! user-id ids shown)
    (when ticket (release! db/ds user-id ticket))
    true))

(defn handler [request]
  (server/with-access request :upload
    (fn [{:keys [user-id]} {:strs [action ids ticket]} _]
      (let [valid? (and (not (peer/desktop?)) (known? ids)
                        (or (= "claim" action) (and (= "shown" action) (string? ticket))))]
        {:status (if valid? 200 400)
         :headers {"Content-Type" "application/json" "Cache-Control" "no-store"}
         :body (json/generate-string
                 (when valid?
                   (case action
                     "claim" (acquire! user-id ids)
                     "shown" (confirm! user-id ids ticket))))}))))

(defn- remote! [user-id action ids ticket]
  (when (and (= user-id (link/user-id)) (link/online?))
    (let [response (http/post (str (link/origin) "/api/announcements")
                     {:headers (assoc (version/request-headers) "Authorization" (str "Bearer " (link/token)))
                      :content-type :json :connection-timeout 3000 :socket-timeout 5000
                      :body (json/generate-string {:action action :ids ids :ticket ticket})})]
      (json/parse-string (:body response) true))))

(defn claim! [user-id ids]
  (when (and (known? ids) (synced? user-id))
    (if (peer/desktop?)
      (remote! user-id "claim" ids nil)
      (acquire! user-id ids))))

(defn record-display! [user-id {:keys [ids ticket]}]
  (if (peer/desktop?)
    (when (mark! user-id ids shown)
      (if ticket (remote! user-id "shown" ids ticket) true))
    (confirm! user-id ids ticket)))

(defn acknowledge! [user-id ids]
  (mark! user-id ids read-key))

(defn perform
  "A failed request must leave the page and its unread markers intact."
  [operation user-id arg]
  (try
    (case operation
      :status (status user-id)
      :content (content arg)
      :claim (when-let [claim (claim! user-id arg)]
               (assoc claim :content (content (:ids claim))))
      :display (record-display! user-id arg)
      :acknowledge (acknowledge! user-id arg))
    (catch Exception ex
      (tel/log! {:level :warn :id ::request-failed :data {:operation operation} :error ex}
        "Could not update release notes.")
      nil)))
