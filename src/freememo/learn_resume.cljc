(ns freememo.learn-resume
  "The server keeps the frozen queue. The browser keeps its key, cursor and
   reading position. An update passes the key to the same tab only."
  (:require [freememo.navigation :as nav]
            #?(:cljs [cljs.reader :as reader])))

(defonce !active (atom nil))
(defonce !revision (atom 0))
(defonce ^:private !requested (atom nil))

(defn active? [] (some? @!active))

(defn- recent-key [user-id] (str "freememo.learn." user-id))
(defn- session-key [user-id id] (str (recent-key user-id) "." id))

(defn- saved [user-id session-id]
  #?(:cljs
     (try
       (when-let [s (.getItem js/localStorage (session-key user-id session-id))]
         (let [checkpoint (reader/read-string s)]
           (when (and (= user-id (:user-id checkpoint)) (= session-id (:session-id checkpoint))
                      (nat-int? (:index checkpoint)) (pos-int? (:total checkpoint))
                      (< (:index checkpoint) (:total checkpoint)) (pos-int? (:topic-id checkpoint)))
             checkpoint)))
       (catch :default _ nil))))

(defn offer [user-id _revision]
  #?(:cljs
     (try
       (when-let [id (.getItem js/localStorage (recent-key user-id))]
         (saved user-id id))
       (catch :default _ nil))))

(defn label [{:keys [index total]}]
  (str "Resume session (" (inc index) "/" total ")"))

(defn resume! [checkpoint navigate!]
  (reset! !requested checkpoint)
  (navigate! :viewer (nav/nav-learn-session)))

(defn start! [navigate!]
  (reset! !requested :start)
  (navigate! :viewer (nav/nav-learn-session)))

(defn- persist! [{:keys [user-id session-id] :as checkpoint}]
  (reset! !active checkpoint)
  #?(:cljs
     (try
       (.setItem js/localStorage (session-key user-id session-id) (pr-str checkpoint))
       (.setItem js/localStorage (recent-key user-id) session-id)
       (.setItem js/sessionStorage (recent-key user-id) session-id)
       (catch :default _ nil))))

(defn releasable? []
  (if-let [{:keys [user-id session-id] :as checkpoint} @!active]
    (and (some? session-id) (= checkpoint (saved user-id session-id)))
    true))

(defn prepare-reload! []
  (if-let [{:keys [user-id session-id]} @!active]
    (and (releasable?)
         #?(:cljs
            (try
              (.setItem js/sessionStorage (recent-key user-id) session-id)
              (= session-id (.getItem js/sessionStorage (recent-key user-id)))
              (catch :default _ false))))
    true))

(defn- handoff [user-id]
  #?(:cljs
     (try
       (when-let [id (.getItem js/sessionStorage (recent-key user-id))]
         (.removeItem js/sessionStorage (recent-key user-id))
         (saved user-id id))
       (catch :default _ nil))))

(defn request! [user-id]
  ;; A restored URL can arrive without a tab key. Only an explicit Start
  ;; should replace the most recent unfinished session on this browser.
  (let [from-tab (handoff user-id)
        checkpoint (or @!requested from-tab (offer user-id nil))]
    (reset! !requested nil)
    (reset! !active {:user-id user-id})
    (when (= user-id (:user-id checkpoint)) checkpoint)))

(defn unmount! []
  (reset! !active nil))

(defn checkpoint! [user-id request session-id index total topic-id]
  (let [checkpoint {:user-id user-id :session-id session-id
            :index index :total total :topic-id topic-id}]
    (persist! (if (= topic-id (:topic-id request))
                (merge checkpoint (select-keys request [:positions :page]))
                checkpoint))
    (swap! !revision inc))
  nil)

(defn remember-page! [topic-id page]
  (when (and (= topic-id (:topic-id @!active)) (pos-int? page)
             (not= page (:page @!active)))
    (persist! (assoc @!active :page page))))

(defn initial-page [request topic-id]
  (when (and (= topic-id (:topic-id request)) (pos-int? (:page request)))
    (:page request)))

(defn remember-position! [topic-id surface pos]
  (when (= topic-id (:topic-id @!active))
    ;; The fingerprint contains text from the document. Keep only the offset.
    (persist! (assoc-in @!active [:positions surface] (update pos :anchor dissoc :fp)))))

(defn position [topic-id surface]
  (when (= topic-id (:topic-id @!active))
    (get-in @!active [:positions surface])))

(defn finished! [user-id session-id]
  (unmount!)
  #?(:cljs
     (try
       (.removeItem js/sessionStorage (recent-key user-id))
       (.removeItem js/localStorage (session-key user-id session-id))
       (when (= session-id (.getItem js/localStorage (recent-key user-id)))
         (.removeItem js/localStorage (recent-key user-id)))
       (catch :default _ nil)))
  (swap! !revision inc)
  nil)
