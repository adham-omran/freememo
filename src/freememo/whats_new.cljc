(ns freememo.whats-new
  "A signed-in tab can offer release notes independently of the update banner."
  (:require [hyperfiddle.electric3 :as e]
            [hyperfiddle.electric-dom3 :as dom]
            [freememo.icons :as icons]
            [freememo.inline-error :refer [InlineError]]
            [freememo.modal-shell :as modal]
            [freememo.update-guard :as guard]
            #?(:clj [freememo.announcements :as notes])))

(defn- perform* [operation user-id arg]
  #?(:clj (notes/perform operation user-id arg) :cljs nil))

(defn- dialog [state ids]
  {:ids ids :history (filterv (complement (set ids)) (:history state))})

(defn open! [!state]
  (let [{:keys [unread history] :as state} @!state]
    (if history
      (swap! !state assoc :dialog (dialog state unread))
      (swap! !state assoc :open-requested? true))))

(defn- install-status! [!state status]
  (when status
    (swap! !state merge status)
    (when (:open-requested? @!state)
      (swap! !state dissoc :open-requested?)
      (open! !state)))
  nil)

(defn- install-check! [!state !refresh !request]
  #?(:cljs
     (let [refresh! #(swap! !refresh inc)
           !next-claim (atom 0)
           check! (fn []
                    (let [{:keys [dialog pending receipt]} @!state
                          now (.now js/Date)]
                      (when (and (seq pending) (not dialog) (not receipt) (not @!request)
                                 (>= now @!next-claim) (guard/safe-to-announce?))
                        (reset! !next-claim (+ now 30000))
                        (reset! !request {:ids pending :at now}))))
           interval (js/setInterval check! 1000)
           poll (js/setInterval #(when-not (.-hidden js/document) (refresh!)) 30000)]
       (.addEventListener js/window "focus" refresh!)
       (fn []
         (.removeEventListener js/window "focus" refresh!)
         (js/clearInterval interval)
         (js/clearInterval poll)))
     :clj (fn [])))

(defn- show-claim! [!state request {:keys [ids ticket content]}]
  #?(:cljs
     (let [state @!state]
       (when (and ticket (seq content) (not (:dialog state))
                  (< (- (.now js/Date) (:at request)) 25000)
                  (every? (set (:pending state)) ids)
                  (guard/safe-to-announce?))
         (swap! !state assoc :dialog (assoc (dialog state ids) :ticket ticket :content content)))))
  nil)

(e/defn Automatic [user-id !state !refresh]
  (e/client
    (let [!request (atom nil)
          stop! (install-check! !state !refresh !request)
          request (e/watch !request)
          [t ?error] (e/Token request)]
      (e/on-unmount stop!)
      (when t
        (e/on-unmount #(reset! !request nil))
        (let [result (e/server (e/Offload #(perform* :claim user-id (:ids request))))]
          (case (show-claim! !state request result) (t)))))))

(defn- receipt-key [user-id] (str "freememo.shown." user-id))

(defn- pending-receipt [user-id]
  #?(:cljs
     (try
       (when-let [data (.getItem js/localStorage (receipt-key user-id))]
         (js->clj (js/JSON.parse data) :keywordize-keys true))
       (catch :default _ nil))))

(defn- remember! [user-id !state receipt]
  (swap! !state assoc :receipt receipt)
  #?(:cljs
     (try
       (.setItem js/localStorage (receipt-key user-id) (js/JSON.stringify (clj->js receipt)))
       (catch :default _ nil))))

(defn- record-render! [user-id !state snapshot node]
  #?(:cljs
     (js/requestAnimationFrame
       (fn []
         (when (and (.-isConnected node) (= snapshot (:dialog @!state)))
           (remember! user-id !state (select-keys snapshot [:ids :ticket]))))))
  nil)

(defn- delivered! [user-id !state receipt]
  #?(:cljs
     (when (= receipt (pending-receipt user-id))
       (try (.removeItem js/localStorage (receipt-key user-id))
            (catch :default _ nil))))
  (swap! !state #(if (= receipt (:receipt %)) (dissoc % :receipt) %)))

(e/defn DisplayReceipt
  "Retry on refresh until the account records the display, even after Escape."
  [user-id !state tick]
  (e/client
    (let [receipt (:receipt (e/watch !state))
          [t ?error] (e/Token (when receipt [receipt tick]))]
      (when t
        (if (e/server (e/Offload #(perform* :display user-id receipt)))
          (do (e/on-unmount #(delivered! user-id !state receipt)) (t))
          (t "Could not record the display."))))))

(defn- install-html! [node html]
  #?(:cljs (set! (.-innerHTML node) html))
  nil)

(e/defn Entries [entries]
  (e/client
    (if (seq entries)
      (e/for [{:keys [id date html]} (e/diff-by :id entries)]
        (dom/div
          (dom/props {:class "whats-new__entry"})
          (dom/h2 (dom/props {:class "whats-new__date"}) (dom/text date))
          (dom/div (case (install-html! dom/node html) nil))))
      (dom/p (dom/text "Could not load these notes. Close this dialog and try again.")))))

(e/defn Announcement [user-id !state snapshot close!]
  (e/client
    (let [ids (:ids snapshot)
          entries (or (:content snapshot) (e/server (e/Offload #(perform* :content user-id ids))))
          !click (atom nil)
          [t ?error] (e/Token (e/watch !click))]
      (dom/div
        (dom/props {:class "whats-new__body" :tabindex "0"})
        (Entries entries)
        (when (seq entries)
          (case (record-render! user-id !state snapshot dom/node) nil)))
      (dom/div
        (dom/props {:class "whats-new__actions"})
        (dom/button
          (dom/props {:class "btn" :type "button"})
          (dom/text "Later")
          (dom/On "click" (fn [_] (close!)) nil))
        (when (seq entries)
          (dom/button
            (dom/props {:class "btn btn-primary" :type "button"})
            (dom/text "Got it")
            (dom/props {:disabled (boolean t)})
            (dom/On "click" (fn [_] (reset! !click (random-uuid)) nil) nil))
          (InlineError ?error)
          (when t
            (if (e/server (e/Offload #(perform* :acknowledge user-id ids)))
              (do (e/on-unmount close!) (t))
              (t "Could not save your choice. Try again."))))))))

(e/defn History [user-id ids]
  (e/client
    (if (seq ids)
      (let [!page (atom 0)
            page (e/watch !page)
            id (nth ids page)
            entries (e/server (e/Offload #(perform* :content user-id [id])))]
        (dom/div
          (dom/props {:class "whats-new__body" :tabindex "0"})
          (Entries entries))
        (dom/div
          (dom/props {:class "whats-new__actions"})
          (dom/button
            (dom/props {:class "btn" :disabled (zero? page)})
            (dom/text "Newer")
            (dom/On "click" (fn [_] (swap! !page dec)) nil))
          (dom/span (dom/text (str (inc page) " of " (count ids))))
          (dom/button
            (dom/props {:class "btn" :disabled (= (inc page) (count ids))})
            (dom/text "Older")
            (dom/On "click" (fn [_] (swap! !page inc)) nil))))
      (dom/p (dom/props {:class "whats-new__body"}) (dom/text "No release notes yet.")))))

(e/defn Dialog [user-id !state snapshot]
  (e/client
    (let [close! (fn [] (swap! !state dissoc :dialog))
          !history? (atom (empty? (:ids snapshot)))
          history? (e/watch !history?)]
      (dom/div
        (dom/props {:class "modal-backdrop"})
        (modal/ModalEscape close! "What’s new")
        (dom/On "click" (fn [_] (close!)) nil)
        (dom/div
          (dom/props {:class "modal-content whats-new"})
          (dom/On "click" (fn [event] (.stopPropagation event)) nil)
          (dom/div
            (dom/props {:class "whats-new__header"})
            (icons/Icon :sparkles :size 18)
            (dom/h1 (dom/text (if history? "Release history" "What’s new")))
            (when (and (seq (:ids snapshot)) (seq (:history snapshot)))
              (dom/button
                (dom/props {:class "help-clear" :type "button"})
                (dom/text (if history? "Back to new" "History"))
                (dom/On "click" (fn [_] (swap! !history? not)) nil)))
            (dom/button
              (dom/props {:class "page-help-modal__close" :type "button" :aria-label "Close"})
              (icons/Icon :x :size 14)
              (dom/On "click" (fn [_] (close!)) nil)))
          (if history?
            (History user-id (:history snapshot))
            (Announcement user-id !state snapshot close!)))))))

(e/defn WhatsNew [user-id !state settings-refresh]
  (e/client
    (let [!refresh (atom 0)
          tick (e/watch !refresh)
          status (e/server (e/Offload #(perform* :status user-id [tick settings-refresh])))]
      (case (install-status! !state status) nil)
      (Automatic user-id !state !refresh)
      (when-let [previous (e/snapshot (pending-receipt user-id))]
        (swap! !state assoc :receipt previous))
      (DisplayReceipt user-id !state tick)
      (when-let [snapshot (:dialog (e/watch !state))]
        (Dialog user-id !state snapshot)))))
