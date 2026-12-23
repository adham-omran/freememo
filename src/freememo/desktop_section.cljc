(ns freememo.desktop-section
  "Settings → Desktop App (plans/electron-local-db-sync.md 3.2, 5.2, 13.7).

   One tab, two bodies, chosen by the peer:
   - On the desktop: sync state, Sync now, the full-sync choice (2.8), the
     cached license (13.6), and the conflict report with Restore (5.2).
   - On freememo.net: the license and how to buy it (13.1), and the
     account's Computer Sign-ins (3.2). The signed-in ones fill the
     \"Signed-in computers\" table, each with Sign out. The signed-out ones sit
     in a `Signed out (N)` drawer under it, newest sign-out first
     (plans/signed-out-should-appear-under-a-drawer-or-a-separ.md). The live
     Browser Sign-ins follow in \"Signed-in browsers\", each with Revoke. An
     account with no Browser Sign-in does not see that group.

   Command palette decision (8.2, 13.8.2): no entries. Sync runs by itself
   (2.11), and buying is a one-time action. Both live here only. Check for
   updates has no entry either: the app reads the feed every 2 minutes, so the
   button is for a person who wants an answer now.
   Activity monitor decision (8.3): no entry. A sync reports its state on
   this tab and in no other place.
   Tab title decision (8.4): the conflict report is a Settings group, not a
   route, so `Main` titles it as Settings.
   Context menu decision: none. The Computer Sign-in and Browser Sign-in rows
   carry one button and no other action."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.settings-group :as group]
   [freememo.document-picker :as picker]
   [freememo.measured-list :as measured]
   [freememo.window-ranges :as ranges]
   [freememo.inline-error :refer [InlineError]]
   #?(:clj [freememo.commands :as commands])
   #?(:clj [freememo.desktop-auth :as desktop-auth])
   #?(:clj [freememo.desktop-license :as license])
   #?(:clj [freememo.desktop-link :as link])
   #?(:clj [freememo.local-license :as local-license])
   #?(:clj [freememo.db :as db])
   #?(:clj [freememo.peer :as peer])
   #?(:clj [freememo.sync-client :as sync-client])
   #?(:clj [freememo.update-feed :as update-feed])
   #?(:clj [freememo.user-state :as us])
   #?(:clj [next.jdbc :as jdbc])
   #?(:clj [next.jdbc.result-set :as rs])))

#?(:cljs (defn navigate-external! [url] (when url (set! (.. js/window -location -href) url)))
   :clj (defn navigate-external! [_url] nil))

;; ── Server wrappers ────────────────────────────────────────────────
;; Each takes `_refresh` so it re-queries on :desktop-mutations, and each is
;; defined on both peers because reactive bodies name it (docs/electric-patterns.md).

(defn desktop?* [_refresh]
  #?(:clj (peer/desktop?) :cljs false))

(defn sync-status*
  "The sync status, plus `:local-install?` and, on a Local Install,
   `:update-check` (the last Check for updates) and, with a newer version in
   the feed, `:update-url`."
  [_refresh]
  #?(:clj (let [local? (peer/local-install?)]
            (cond-> (assoc (sync-client/status) :local-install? local?)
              local? (assoc :update-url (:url (:update-available (update-feed/banner-state)))
                            :update-check (update-feed/last-check))))
     :cljs nil))

(defn sync-now!* []
  #?(:clj (sync-client/sync-now!) :cljs nil))

(defn check-updates!*
  "Read the update feed now, then make the open tabs re-read the result."
  [user-id]
  #?(:clj (do (update-feed/check-now!) (update-feed/bump-banners! user-id) nil)
     :cljs nil))

(defn choose-full-sync!* [direction]
  #?(:clj (sync-client/choose-full-sync! (keyword direction)) :cljs nil))

(defn conflict-count* [_refresh]
  #?(:clj (sync-client/open-conflict-count) :cljs 0))

(defn conflict-rows* [_refresh indices]
  #?(:clj (into [] (mapcat (fn [[offset limit]]
                            (mapv vector (range offset (+ offset limit))
                              (sync-client/open-conflict-window offset limit))))
            (ranges/index-ranges indices))
     :cljs []))

(defn restore-conflict!* [user-id conflict-id parent-id]
  #?(:clj (sync-client/restore-conflict! conflict-id parent-id)
     :cljs nil))

(defn discard-conflict!* [user-id conflict-id]
  #?(:clj (sync-client/discard-conflict! conflict-id)
     :cljs nil))

(defn refresh-conflicts!* [user-id restored?]
  #?(:clj (commands/bump-channels! user-id
            (if restored? #{:desktop-mutations :refresh :tree-mutations :card-mutations}
              #{:desktop-mutations}))
     :cljs nil))

(defn root-topics* [_refresh user-id]
  #?(:clj (jdbc/execute! db/ds ["SELECT id, title FROM topics
                                 WHERE parent_id IS NULL AND user_id = ? AND staged_delete_id IS NULL
                                 ORDER BY title" user-id]
            {:builder-fn rs/as-unqualified-lower-maps})
     :cljs []))

(defn license-summary* [_refresh user-id]
  #?(:clj (license/access db/ds user-id) :cljs nil))

(defn price-label*
  "The license price for the session's country, or nil while no license is for
   sale: the trial is open, or the price is unconfigured."
  [_refresh country]
  #?(:clj (when-not license/trial-open?
            (license/price-label country))
     :cljs nil))

(defn buy-url*
  "Where a student buys a Sync License: the checkout in Settings on freememo.net.
   nil while the license is not for sale (the trial is open), when it covers this
   version, or before the first sync has cached a license."
  [_refresh]
  #?(:clj (let [state (get (:license (sync-client/status)) "state")]
            (when (and (not license/trial-open?)
                    (or (= "trial" state) (contains? local-license/nag-states state)))
              (some-> (link/origin) local-license/purchase-url)))
     :cljs nil))

(defn signed-out?
  "Whether a Computer Sign-in has a sign-out time. nil and \"\" both mean no."
  [sign-in]
  (not= "" (str (:revoked_at sign-in))))

(defn- newest-first [k rows]
  (vec (sort-by k #(compare %2 %1) rows)))

(defn split-sign-ins
  "The account's sign-ins, as `desktop-auth/list-tokens` returns them, split for
   the license body. The Computer Sign-ins are `:signed-in`, newest sign-in
   first, for the table, and `:signed-out`, newest sign-out first, for the
   `Signed out (N)` drawer. `:browsers` has the live Browser Sign-ins, newest
   first. Each list is sorted on its time, never on the id: ids of a synced
   table are not time order (.claude/rules/synced-ids.md). The times must be
   comparable values of one type, so split before they become strings."
  [sign-ins]
  (let [{browsers true computers false} (group-by #(= "web" (:kind %)) sign-ins)
        {out true in false} (group-by signed-out? computers)]
    {:signed-in (newest-first :created_at in)
     :signed-out (newest-first :revoked_at out)
     :browsers (newest-first :created_at (remove signed-out? browsers))}))

(defn sign-ins*
  "The account's sign-ins as `split-sign-ins` splits them, with each time as a
   string."
  [_refresh user-id]
  #?(:clj (let [stringify (fn [rows]
                            (mapv #(-> % (update :created_at str) (update :last_used_at str)
                                     (update :revoked_at str))
                              rows))]
            (-> (split-sign-ins (desktop-auth/list-tokens user-id))
                (update :signed-in stringify)
                (update :signed-out stringify)
                (update :browsers stringify)))
     :cljs {:signed-in [] :signed-out [] :browsers []}))

(defn revoke-device!* [user-id token-id]
  #?(:clj (let [r (desktop-auth/revoke-token! user-id token-id)]
            (commands/bump-channels! user-id #{:desktop-mutations})
            r)
     :cljs nil))

(defn buy-with-credits!* [user-id]
  #?(:clj (let [r (license/buy-with-credits! user-id)]
            (when (:ok r) (commands/bump-channels! user-id #{:desktop-mutations :credits-refresh}))
            r)
     :cljs nil))

(defn start-license-checkout!* [user-id base-url country]
  #?(:clj (license/start-checkout! user-id base-url country) :cljs nil))

;; ── Text ───────────────────────────────────────────────────────────

(defn short-time
  "A timestamp string cut to the minute, or \"never\"."
  [t]
  (let [t (str t)] (if (= "" t) "never" (subs t 0 (min 16 (count t))))))

(defn signed-out-label
  "The summary of the drawer that holds the signed-out Computer Sign-ins (D4)."
  [n]
  (str "Signed out (" n ")"))

(defn signed-out-text
  "The cell of a signed-out Computer Sign-in: its sign-out time to the minute."
  [revoked-at]
  (str "Signed out " (short-time revoked-at)))

(defn license-text
  "13.7 — one line per license state."
  [{:strs [state trial-open? trial-days-left trial-ends]}]
  (case state
    "licensed" "Licensed. Sync and AI work on every release."
    "trial" (if trial-open?
              "Trial. Sync and AI are on, with no end date for now."
              (str "Trial: " trial-days-left " days left (ends " (subs (str trial-ends) 0 10) ")."))
    "unlicensed" "The trial has ended. Sync is off. Local use continues."
    "Not checked yet."))

(defn refusal-text
  "Why the server refuses sync, from the cached license (string keys)."
  [license]
  (case (get license "state")
    "unlicensed" "Sync is off because the trial has ended. Buy a Sync License to sync again."
    "Sync is off for this account."))

(defn sync-text
  "The sync line. `status` comes from `sync-status*`. On a Local Install
   (`:local-install?`), the signed-out and update-required lines differ from
   the Electron lines."
  [{:keys [state error last-sync-at progress license local-install?]}]
  (case state
    :syncing (let [{:keys [downloaded downloaded-bytes total-rows total-bytes]} progress
                   mb #(str (quot (or % 0) 1048576) " MB")]
               (cond
                 total-rows
                 (str "Downloading your library: " (or downloaded 0) " of " total-rows " items, "
                   (mb downloaded-bytes) " of " (mb total-bytes) ".")
                 (pos? (or (:uploaded progress) 0))
                 (str "Uploading your library: " (:uploaded progress) " items so far.")
                 :else "Syncing now."))
    :offline "Offline. FreeMemo syncs when the connection returns."
    :update-required (if local-install?
                       "This version can no longer sync. Install the new version to sync again."
                       "This version can no longer sync. Download the new version from freememo.net.")
    :license-refused (refusal-text license)
    :full-sync-choice "This device and freememo.net need a full sync. Choose which copy to keep."
    :signed-out (if local-install?
                  "freememo.net signed this computer out. Open the start page to sign in again."
                  "This device was signed out. Quit FreeMemo and open it again to sign in.")
    :error (str "The last sync failed: " error)
    (if last-sync-at
      (str "Synced at " (subs (str last-sync-at) 0 16) ".")
      "Not synced yet.")))

(defn update-check-text
  "The line under Check for updates, for a `update-feed/check-now!` result."
  [{:keys [status version error]}]
  (case status
    :current (str "This is the latest version (" version ").")
    :ready (str "Version " version " is ready. Choose Restart in the banner to use it.")
    :pending (str "Version " version " is out, but it is not ready yet. FreeMemo tries again in 2 minutes.")
    :error (str "FreeMemo could not check for updates. " error)
    nil))

(defn update-check-class [{:keys [status]}]
  (if (= :error status) "hint curriculum-inline-error" "hint"))

(defn check-updates-label [busy?]
  (if busy? "Checking for updates…" "Check for updates"))

;; ── Desktop body ───────────────────────────────────────────────────

(e/defn SyncNowButton [label Run]
  (e/client
    (dom/button
      (dom/props {:type "button" :class "btn btn-secondary" :style {:margin-right "8px"}})
      (dom/text label)
      (let [[t _] (e/Token (dom/On "click" identity nil))]
        (when t
          (case (Run) (t)))))))

(e/defn CheckUpdatesButton [user-id]
  (e/client
    (dom/button
      (dom/props {:type "button" :class "btn btn-secondary" :style {:margin-right "8px"}
                  :id "check-for-updates"})
      (let [[t _] (e/Token (dom/On "click" identity nil))]
        (dom/props {:disabled (some? t) :aria-busy (some? t)})
        (dom/text (check-updates-label (some? t)))
        (when t
          (case (e/server (e/Offload #(check-updates!* user-id))) (t)))))))

(e/defn ConflictRow [user-id conflict parent-id]
  (e/client
    (dom/div
      (dom/props {:class "sync-conflict-row" :role "row"})
      (dom/div (dom/props {:role "cell"}) (dom/text (:label conflict)))
      (dom/div (dom/props {:role "cell"}) (dom/text (:reason conflict)))
      (dom/div
        (dom/props {:role "cell"})
        (dom/button
          (dom/props {:type "button" :class "btn btn-secondary"})
          (dom/text "Restore")
          (let [[t ?error] (e/Token (dom/On "click" identity nil))]
            (dom/props {:disabled (some? t) :aria-busy (some? t) :aria-invalid (some? ?error)})
            (when t
              (let [r (e/server (e/Offload #(restore-conflict!* user-id (:id conflict) parent-id)))]
                (case r
                  (if (:ok r)
                    (case (e/server (e/on-unmount #(refresh-conflicts!* user-id true))) (t))
                    (t (:error r))))))
            (when ?error
              (dom/span (dom/props {:role "alert" :class "curriculum-inline-error"})
                (dom/text ?error)))))
        (dom/button
          (dom/props {:type "button" :class "btn btn-secondary" :style {:margin-left "6px"}})
          (dom/text "Discard")
          (let [[t _] (e/Token (dom/On "click" identity nil))]
            (dom/props {:disabled (some? t) :aria-busy (some? t)})
            (when t
              (case (e/server (e/Offload #(discard-conflict!* user-id (:id conflict))))
                (case (e/server (e/on-unmount #(refresh-conflicts!* user-id false))) (t))))))))))

(e/defn DesktopSyncBody [user-id]
  (e/client
   (let [refresh (e/server (e/watch (us/get-atom user-id :desktop-mutations)))
         status (e/server (e/Offload #(sync-status* refresh)))
         conflict-count (e/server (e/Offload #(conflict-count* refresh)))
         !parent (atom nil)
         parent (e/watch !parent)]
     (dom/section
      (dom/props {:class "settings-group"})
      (group/GroupHeading "Sync")
      (dom/p (dom/props {:class "hint"}) (dom/text (sync-text status)))
      (dom/p (dom/props {:class "hint"}) (dom/text (license-text (:license status))))
      (when-let [url (and (= :update-required (:state status)) (:update-url status))]
        (dom/p (dom/props {:class "hint"})
          (dom/a (dom/props {:href url :target "_blank" :rel "noopener" :id "download-update"})
            (dom/text "Download the new version"))))
      (let [url (e/server (buy-url* refresh))]
        (when url
          (dom/p (dom/props {:class "hint"})
            (dom/a (dom/props {:href url :target "_blank" :rel "noopener" :id "buy-sync-license"})
              (dom/text "Buy a Sync License")))))
      (dom/div
       (SyncNowButton "Sync now" (e/fn [] (e/server (e/Offload #(sync-now!*)))))
       (when (:local-install? status)
         (CheckUpdatesButton user-id))
       (when (= :full-sync-choice (:state status))
         (dom/div
          (dom/props {:style {:display "contents"}})
          (SyncNowButton "Keep freememo.net's copy"
                         (e/fn [] (e/server (e/Offload #(choose-full-sync!* "download")))))
          (SyncNowButton "Keep this device's copy"
                         (e/fn [] (e/server (e/Offload #(choose-full-sync!* "upload"))))))))
      ;; Beside the button, so a failure has a place (docs/feature-obligations.md).
      (when-let [check (:update-check status)]
        (dom/p (dom/props {:class (update-check-class check) :role "status" :id "update-check-result"})
          (dom/text (update-check-text check)))))
     (dom/section
      (dom/props {:class "settings-group"})
      (group/GroupHeading "Sync conflicts")
      (dom/p (dom/props {:class "hint"})
             (dom/text (if (zero? conflict-count)
                         "Nothing was left out of a sync."
                         "These items could not sync, usually because their document was deleted on another device. Restore puts an item back under the document you choose.")))
      (dom/div
       (dom/props {:class "field"})
       (dom/label (dom/props {:class "label"}) (dom/text "Restore into"))
          ;; An empty field is no selection, which restores at the top level.
       (picker/DocumentPicker !parent refresh user-id :source nil
                              "Top level. Type to choose a document."))
      (dom/div
        (dom/props {:class "measured-list-scroll sync-conflict-scroll" :role "table"
                    :aria-label "Sync conflicts" :aria-rowcount conflict-count :tabindex "0"})
        (let [scroller dom/node
              window (measured/Window scroller conflict-count
                       {:estimate-height 80 :reset-key [:sync-conflicts user-id]})
              indices (mapv :index (:rows window))
              rows (e/server (e/Offload #(conflict-rows* refresh indices)))
              tops (into {} (map (juxt :index :top)) (:rows window))]
          (dom/div
            (dom/props {:class "measured-list-space" :role "rowgroup"
                        :style {:height (str (:height window) "px")}})
            (e/for [[index conflict]
                    (e/server (e/diff-by (comp :id second) (filterv some? rows)))]
              (when (contains? tops index)
                (dom/div
                (dom/props {:class "measured-list-row" :role "presentation" :data-row-key (str (:id conflict))
                            :style {:position "absolute" :top 0 :transform (str "translateY(" (get tops index 0) "px)") :left 0 :right 0}})
                (measured/Observe scroller index dom/node)
                (ConflictRow user-id conflict parent)))))))))))

;; ── Server body ────────────────────────────────────────────────────

(e/defn SignInRow
  "One live sign-in: its name, its last use, and the button that ends it."
  [user-id sign-in fallback-name button-label]
  (e/client
    (dom/tr
      (dom/td (dom/text (or (:device_name sign-in) fallback-name)))
      (dom/td (dom/text (str "Last used " (short-time (:last_used_at sign-in)))))
      (dom/td
        (dom/button
          (dom/props {:type "button" :class "btn btn-danger"})
          (dom/text button-label)
          (let [[t _] (e/Token (dom/On "click" identity nil))]
            (when t
              (case (e/server (e/Offload #(revoke-device!* user-id (:id sign-in)))) (t)))))))))

(e/defn LicenseBody [user-id base-url client-country]
  (e/client
    (let [refresh (+ (e/server (e/watch (us/get-atom user-id :desktop-mutations)))
                    (e/server (e/watch (us/get-atom user-id :credits-refresh))))
          summary (e/server (e/Offload #(license-summary* refresh user-id)))
          price (e/server (price-label* refresh client-country))
          ;; nil until the first answer. Latched, so a refresh after Sign out
          ;; keeps the rows mounted while it re-reads.
          sign-ins (peek (e/as-vec (e/server (e/Offload #(sign-ins* refresh user-id)))))
          !error (atom nil)
          error (e/watch !error)]
      (dom/section
        (dom/props {:class "settings-group"})
        (group/GroupHeading "License")
        (dom/p (dom/props {:class "hint"})
          (dom/text (license-text (into {} (map (fn [[k v]] [(name k) (if (keyword? v) (name v) v)])) summary))))
        (when price
          (dom/p (dom/props {:class "hint"})
            (dom/text (str "A license costs " price ". It covers the desktop version it is bought for and the next one, on all your computers. Purchases are final.")))
          (dom/button
            (dom/props {:type "button" :class "btn btn-secondary" :style {:margin-right "8px"}})
            (dom/text "Buy with credits")
            (let [[t _] (e/Token (dom/On "click" identity nil))]
              (when t
                (let [r (e/server (e/Offload #(buy-with-credits!* user-id)))]
                  (case r (if (:ok r) (t) (do (reset! !error (:error r)) (t (:error r)))))))))
          (dom/button
            (dom/props {:type "button" :class "btn btn-secondary"})
            (dom/text "Buy by card")
            (let [[t _] (e/Token (dom/On "click" identity nil))]
              (when t
                (let [r (e/server (e/Offload #(start-license-checkout!* user-id base-url client-country)))]
                  (case r (if (:ok r)
                            (do (navigate-external! (:url r)) (t))
                            (do (reset! !error (:error r)) (t (:error r)))))))))
          (InlineError error)))
      (dom/section
        (dom/props {:class "settings-group"})
        (group/GroupHeading "Signed-in computers")
        (dom/p
          (dom/props {:class "hint" :hidden (not= [] (:signed-in sign-ins))})
          (dom/text "No computer is signed in."))
        (dom/table
          (dom/props {:style {:width "100%" :font-size "13px"}})
          (dom/tbody
            (e/for [d (e/diff-by :id (:signed-in sign-ins))]
              (SignInRow user-id d "Desktop" "Sign out"))))
        ;; D2, D5, D10: always mounted, hidden when empty. The server never sets
        ;; `open`, so a refresh keeps the drawer as the student left it.
        (dom/details
          (dom/props {:class "settings-accordion" :hidden (empty? (:signed-out sign-ins))})
          (dom/summary
            (dom/props {:class "settings-accordion__summary"})
            (dom/text (signed-out-label (count (:signed-out sign-ins)))))
          (dom/div
            (dom/props {:class "settings-accordion__body"})
            (dom/table
              (dom/props {:style {:width "100%" :font-size "13px"}})
              (dom/tbody
                (e/for [d (e/diff-by :id (:signed-out sign-ins))]
                  (dom/tr
                    (dom/td (dom/text (or (:device_name d) "Desktop")))
                    (dom/td (dom/text (signed-out-text (:revoked_at d)))))))))))
      ;; Always mounted, hidden when empty, as the drawer above.
      (dom/section
        (dom/props {:class "settings-group" :hidden (empty? (:browsers sign-ins))})
        (group/GroupHeading "Signed-in browsers")
        (dom/p (dom/props {:class "hint"})
          (dom/text "Each of these browsers keeps a copy of your data and syncs it. Revoke stops the sync. It does not delete the copy."))
        (dom/table
          (dom/props {:style {:width "100%" :font-size "13px"}})
          (dom/tbody
            (e/for [d (e/diff-by :id (:browsers sign-ins))]
              (SignInRow user-id d "Browser" "Revoke"))))))))

(e/defn DesktopAppSection [user-id base-url client-country]
  (e/client
    (let [refresh (e/server (e/watch (us/get-atom user-id :desktop-mutations)))]
      (if (e/server (desktop?* refresh))
        (DesktopSyncBody user-id)
        (LicenseBody user-id base-url client-country)))))
