(ns freememo.browser-app-setting
  "Settings → Account → Try the beta version: the link to `/app/` for the beta.

   The browser app and this app are both open to the account at all times, so the setting
   only shows the link. A server with no page at `/app/` shows no setting.

   Command palette decision: no entry. The setting is a one-time choice, as each other
   setting is, and the link opens a second app and no page of this one.
   Activity monitor, tab title and context menu decisions: none is owed. The write is one
   row, and the setting is no page and no list."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [hyperfiddle.electric-forms5 :as forms]
   [freememo.commands :as commands]
   #?(:clj [freememo.browser-app :as browser-app])
   #?(:clj [freememo.browser-beta :as browser-beta])
   #?(:clj [freememo.settings :as settings])
   #?(:clj [freememo.user-state :as us])))

(defn served?* []
  #?(:clj (browser-app/served? (browser-app/configured-dir)) :cljs false))

(defn on?* [_refresh user-id]
  #?(:clj (settings/get-try-browser-app user-id) :cljs false))

(defn followed!* [user-id]
  #?(:clj (browser-beta/followed! user-id) :cljs nil))

(e/defn RecordFollow
  "Record a click on the link around this, which `event-type` names. A middle click opens
   a tab too, and it is an `auxclick`. A right click only opens the menu of the browser."
  [user-id event-type]
  (e/client
    (let [[t _] (e/Token (dom/On event-type #(when (< (.-button %) 2) %) nil))]
      (when t
        (case (e/server (e/Offload #(followed!* user-id))) (t))))))

(e/defn BrowserAppField
  "The checkbox \"Try the beta version\", and the link while it is on. Saves on each change."
  [user-id]
  (e/client
    (let [refresh (e/server (e/watch (us/get-atom user-id :settings-refresh)))
          on? (e/server (on?* refresh user-id))]
      (when (e/server (served?*))
        (dom/div
          (dom/props {:class "field" :style {:margin-top "12px"}})
          (dom/label
            (dom/props {:style {:display "flex" :align-items "center" :gap "10px" :cursor "pointer"}})
            ;; e/amb, not implicit do. See settings-page/ZoteroSection's Enable toggle.
            (e/amb
              (e/for [[t {:keys [try-browser-app]}]
                      (forms/Checkbox! :try-browser-app on?
                        :style {:width "18px" :height "18px" :accent-color "var(--color-primary)"})]
                (let [r (e/server (e/Offload #(settings/save-try-browser-app user-id try-browser-app)))]
                  (case r
                    (if (:success r)
                      (case (e/server (commands/bump! user-id :set-setting)) (t))
                      (t (:error r))))))
              (do
                (dom/span
                  (dom/props {:style {:font-size "14px" :font-weight "500" :color "var(--color-text-primary)"}})
                  (dom/text "Try the beta version"))
                (e/amb))))
          (dom/div
            (dom/props {:class "hint"})
            (dom/text "The beta version is a new FreeMemo that also works with no connection. It keeps a copy of your library in this browser and syncs it with your account. Some pages are not there yet. You can use both versions."))
          (dom/div
            (dom/props {:hidden (not on?) :style {:margin-top "8px"}})
            (dom/a
              (dom/props {:href "/app/" :target "_blank" :rel "noopener" :class "btn btn-secondary" :style {:font-size "13px" :text-decoration "none"}})
              (dom/text "Open the beta version")
              (RecordFollow user-id "click")
              (RecordFollow user-id "auxclick"))))))))
