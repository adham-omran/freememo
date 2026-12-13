(ns freememo.update-guard
  "The shell and What’s new share the same checks for work in this tab."
  (:require [clojure.string :as str]
            [freememo.client-state :as client]
            [freememo.activity-client :as activity]
            [freememo.card-page-save :as cards]
            [freememo.rich-text-editor :as editor]
            [freememo.math-notice :as math-notice]
            [freememo.learn-resume :as resume]))

(def idle-ms (* 15 60 1000))

(defn idle? [hidden-at now]
  (and (some? hidden-at) (>= (- now hidden-at) idle-ms)))

(defonce !server-busy? (atom true))

(defn- pending-commands? []
  (or (some #(seq @(client/get-atom %)) [:pending-commands :pending-cards :pending-deletions])
      (some-> @(client/get-atom :manual-note-deletion-owner) :cancellers deref seq)))

(defn blocker
  "Return a reason to keep this page alive. Only a hidden tab can release a saved Learn Session."
  [idle?]
  (cond
    (or (math-notice/unsaved-edit? @editor/!dirty-html @editor/!saved-edit-id)
        (some #(or (:edit %) (seq (:edited %))) (vals @cards/!cards))
        (pending-commands?))
    "Wait for your changes to finish saving."

    (or @!server-busy? (seq @activity/!tab-drivers))
    "Wait for the current task to finish."

    (and (resume/active?) (not (and idle? (resume/releasable?))))
    "Finish or leave the Learn Session first."

    #?(:cljs (.querySelector js/document "[data-active-session], .curriculum-sitting") :clj false)
    "Finish or leave the current session first."

    #?(:cljs (.querySelector js/document "[role=dialog], [role=alertdialog], dialog[open], .modal-overlay, .modal-backdrop") :clj false)
    "Close the open dialog first."

    #?(:cljs (or (.querySelector js/document ".assistant-panel__attachment, [aria-busy=true]")
                 (some #(not (str/blank? (.-value %)))
                   (array-seq (.querySelectorAll js/document ".assistant-panel__input, .assistant-panel textarea"))))
       :clj false)
    "Finish your current work first."))

(defn safe-to-announce? []
  #?(:cljs (and (= "visible" (.-visibilityState js/document))
                (not (.-inert (.-body js/document)))
                (not (some-> js/document.activeElement
                       (.matches "input, textarea, [contenteditable=true]")))
                (nil? (blocker false)))
     :clj false))
