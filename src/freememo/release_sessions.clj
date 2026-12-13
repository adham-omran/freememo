(ns freememo.release-sessions
  "Count authenticated sockets from admission until close or an irreversible idle handoff.
   The Local Install asks all tabs to pause before it can restart."
  (:require [cheshire.core :as json]
            [freememo.activity-registry :as registry]
            [freememo.anki-lease :as anki]
            [freememo.config :as config]
            [freememo.user-state :as users]
            [ring.websocket :as ws]))

(defonce ^:private !tabs (atom {}))
(defonce !restart (atom nil))
(defonce ^:private !interrupted (atom nil))
(defonce !notice (atom nil))
(defonce ^:private !worker-busy? (atom (constantly false)))

(defn set-worker-check! [busy?] (reset! !worker-busy? busy?))

(defn working? [uid]
  (boolean
    (or (anki/busy? uid)
        (some (fn [type]
                (when-not (= "anki-reconcile" type)
                  (some (fn [{:keys [work-key]}] (registry/read-state type uid work-key))
                    (registry/live-work type uid))))
          (registry/server-tier-types)))))

(defn- jobs? []
  (or (@!worker-busy?) (some working? (users/users-with-state))))

(defn- response [data]
  {:status 200 :headers {"Content-Type" "application/json" "Cache-Control" "no-store"}
   :body (json/generate-string data)})

(defn release-handler [_]
  (response {:release (config/release-version) :commit (config/git-commit)
             :electric config/electric-version}))

(defn drain-handler [_]
  (response {:ready (and (empty? @!tabs) (not (jobs?)))}))

(defn- disconnected! [id]
  (locking !tabs
    (when (and (string? @!restart) (contains? @!tabs id))
      (reset! !interrupted @!restart))
    (swap! !tabs dissoc id)))

(defn wrap-tabs [handler]
  (fn [req]
    (if-not (and (ws/upgrade-request? req) (get-in req [:session :user-id]))
      (handler req)
      (let [id (str (random-uuid))
            reply (handler (assoc req ::id id))]
        (if-not (::ws/listener reply)
          reply
          (-> reply
            (update-in [::ws/listener :on-open]
              (fn [open]
                (fn [socket]
                  (locking !tabs
                    (if (= :exiting @!restart)
                      (ws/close socket 1013 "Restarting")
                      (do
                        (swap! !tabs assoc id :connected)
                        (try (open socket)
                          (catch Throwable e
                            (swap! !tabs dissoc id)
                            (throw e)))))))))
            (update-in [::ws/listener :on-close]
              (fn [close]
                (fn [& args]
                  (try (apply close args)
                    (finally (disconnected! id))))))))))))

(defn handoff! [id]
  (swap! !tabs dissoc id)
  true)

(defn confirm! [id request ready?]
  (when (and request (= request @!restart))
    (swap! !tabs #(if (contains? % id) (assoc % id [request ready?]) %)))
  nil)

(defn- result [request]
  (locking !tabs
    (let [answers (vals @!tabs)]
      (cond
        (= request @!interrupted) :busy
        (some #{[request false]} answers) :busy
        (every? #{[request true]} answers)
        (if (jobs?) :busy (do (reset! !restart :exiting) :ready))
        :else :waiting))))

(defn request-restart!
  "A request needs a fresh vote from every connected tab. Stale votes never authorize a restart."
  [exit!]
  (let [request (str (random-uuid))]
    (when (compare-and-set! !restart nil request)
      (reset! !notice nil)
      (future
        (try
          (loop [n 50]
            (let [state (result request)]
              (cond
                (= state :ready) (exit!)
                (and (= state :waiting) (pos? n)) (do (Thread/sleep 100) (recur (dec n)))
                :else (reset! !notice "Finish work in all tabs before restarting FreeMemo."))))
          (catch Exception _
            (reset! !notice "FreeMemo could not confirm that all tabs are ready. Try again."))
          (finally (reset! !restart nil))))
      true)))
