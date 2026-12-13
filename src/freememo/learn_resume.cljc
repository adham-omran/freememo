(ns freememo.learn-resume
  "The server keeps the frozen queue. The browser keeps its key, cursor and
   reading position. An update passes the key to the same tab only."
  (:require [freememo.navigation :as nav]
            #?(:clj [clojure.edn :as reader]
               :cljs [cljs.reader :as reader])))

(defonce !active (atom nil))
(defonce !revision (atom 0))
(defonce ^:private !requested (atom nil))

(defn active? [] (some? @!active))

(defn- recent-key [user-id] (str "freememo.learn." user-id))
(defn- session-key [user-id id] (str (recent-key user-id) "." id))

(defn read-checkpoint
  "Read browser-local progress for this account and queue, including legacy topics."
  [user-id session-id s]
  (let [{:keys [index total topic-id] :as checkpoint} (reader/read-string s)
        item (get checkpoint :item [:topic topic-id])]
    (when (and (= user-id (:user-id checkpoint)) (= session-id (:session-id checkpoint))
               (nat-int? index) (pos-int? total) (< index total) (pos-int? topic-id)
               (vector? item) (= 2 (count item))
               (or (= item [:topic topic-id])
                   (and (= :chapter (first item)) (pos-int? (second item)))))
      checkpoint)))

(defn- saved [user-id session-id]
  #?(:cljs
     (try
       (when-let [s (.getItem js/localStorage (session-key user-id session-id))]
         (read-checkpoint user-id session-id s))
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

(defn- checkpoint-item [checkpoint]
  ;; Checkpoints written before chapter support only named the viewed topic.
  (get checkpoint :item [:topic (:topic-id checkpoint)]))

(defn checkpoint! [user-id request session-id index total item topic-id]
  (let [checkpoint {:user-id user-id :session-id session-id
                    :index index :total total :item item :topic-id topic-id}]
    (persist! (if (= item (checkpoint-item request))
                (merge checkpoint (select-keys request [:positions :page]))
                checkpoint))
    (swap! !revision inc))
  nil)

(defn remember-page! [item page]
  (when (and item (= item (:item @!active)) (pos-int? page)
             (not= page (:page @!active)))
    (persist! (assoc @!active :page page))))

(defn initial-page [request item]
  (when (and (= item (checkpoint-item request)) (pos-int? (:page request)))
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
