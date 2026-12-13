(ns freememo.update-notice
  (:require [hyperfiddle.electric3 :as e]
            [hyperfiddle.electric-dom3 :as dom]
            [freememo.anki-lease-client :as lease]
            [freememo.inline-error :refer [InlineError]]
            [freememo.update-guard :as guard]
            #?(:cljs [freememo.update-client :as client])
            #?(:clj [freememo.config :as config])
            #?(:clj [freememo.peer :as peer])
            #?(:clj [freememo.release-sessions :as sessions])))

(defn- restart-atom [] #?(:clj sessions/!restart))
(defn- notice-atom [] #?(:clj sessions/!notice))
(defn- confirm!* [id request ready?] #?(:clj (sessions/confirm! id request ready?)))
(defn- handoff!* [id] #?(:clj (sessions/handoff! id)))
(defn- desktop? [] #?(:clj (peer/desktop?)))
(defn- running-version [] #?(:clj (config/release-version)))

(defn- working? [uid _tick]
  #?(:clj (sessions/working? uid) :cljs false))

(e/defn HostedUpdate [!state running settings?]
  (e/client
    (let [{:keys [available dismissed message]} (e/watch !state)]
      (when (and available (or settings? (not= dismissed available)))
        (dom/div
          (dom/props {:class "banner banner--update" :role "status"})
          (dom/div
            (dom/props {:class "banner__message"})
            (dom/strong (dom/text "Update available"))
            (dom/text (str " (" available "). Reload this tab when you are ready."))
            (InlineError message))
          (dom/div
            (dom/props {:class "banner__actions"})
            (dom/button
              (dom/props {:type "button" :class "btn btn-sm btn-primary"})
              (dom/text "Reload")
              (dom/On "click" (fn [_] (client/check! !state running :reload) nil) nil))
            (when (not= dismissed available)
              (dom/button
                (dom/props {:type "button" :class "btn btn-sm btn-secondary"})
                (dom/text "Later")
                (dom/On "click" (fn [_] (swap! !state assoc :dismissed available :message nil) nil) nil)))))))))

(e/defn LocalRestart [id]
  (e/client
    (let [request (e/server (e/watch (restart-atom)))
          notice (e/server (e/watch (notice-atom)))]
      ;; A tab that votes yes must become usable again if another tab votes no.
      (when request
        (e/on-unmount client/end-pause!)
        (when (string? request)
          (let [ready? (client/vote! request)]
            (e/server (confirm!* id request ready?)))))
      (when notice
        (dom/div
          (dom/props {:class "banner banner--warning" :role "status"})
          (dom/text notice))))))

(e/defn UpdateNotice [user-id id settings?]
  (e/client
    (let [!state (atom {})
          local? (e/server (desktop?))
          running (when-not local? (e/server (running-version)))
          stop! (client/monitor! !state running)
          busy? (e/server (working? user-id (e/input (lease/ticks 5000))))]
      (e/on-unmount stop!)
      (reset! guard/!server-busy? busy?)
      (if local?
        (LocalRestart id)
        (do
          (HostedUpdate !state running settings?)
          (when (e/watch client/!released?)
            (e/server (handoff!* id))))))))
