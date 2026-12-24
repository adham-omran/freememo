(ns freememo.staged-delete
  "Forward side of staged document deletion. Stages a topic subtree + binary for
   deletion (hidden, reversible for the time in freememo.undo-window), hard-deletes its cards (snapshotted).
   Reverse logic lives in freememo.undo; the background
   hard-delete lives in freememo.db/purge-staged-documents!.

   Two callers differ only in which reactive channel they may bump:
   the library tree refreshes via :tree-mutations; the topic toolbar must NOT
   bump :refresh mid-tick (it would unmount the toolbar before the client can
   navigate away), so it passes refresh? false."
  (:require
   [freememo.db :as db]
   [freememo.commands :as commands]
   [freememo.logging :as log]
   [taoensso.telemere :as tel]))

(defn stage-deletion!
  "Stage topic-id (and its subtree) for deletion.
   Returns {:note-ids [...] :parent-id _ :entry-id _} for the client's Anki
   cleanup + navigation, or nil when the topic isn't owned by user-id.
   When refresh? is true also bumps :refresh (library path)."
  [user-id topic-id refresh?]
  (try
    (when-let [r (db/stage-topic-for-deletion! user-id topic-id)]
      ;; Runtime-conditional channel set (see refresh? note above) — uses
      ;; bump-channels! like freememo.undo; :delete-document declares :views #{}.
      (commands/bump-channels! user-id
        (cond-> #{:tree-mutations :queue-mutations :schedule-mutations} refresh? (conj :refresh)))
      (tel/log! :info (str "Staged document delete topic-id=" topic-id
                        " cards=" (:card-count r)))
      (select-keys r [:note-ids :parent-id :entry-id]))
    (catch Exception e
      (tel/error! {:id ::stage-deletion} e)
      nil)))

(defn stage-deletions!
  "Stage every topic of `topic-ids` (and their subtrees) for deletion in one
   transaction under one undo entry, so one undo brings all of them back
   (plans/in-documents-view-we-need-a-select-box-to-act-on-m.md D3). Writes
   one audit line per document and bumps the library's channels once.
   Pre : the caller has reduced `topic-ids` to the topmost ones.
   Returns {:note-ids [...] :topic-ids [...] :entry-id _}, or nil when nothing
   was staged (a topic not owned by user-id, or a failed write)."
  [user-id topic-ids]
  (try
    (when-let [r (db/stage-topics-for-deletion! user-id topic-ids)]
      (commands/bump-channels! user-id #{:tree-mutations :refresh})
      (doseq [id topic-ids]
        (log/audit! {:id ::document-staged :user-id user-id :action :delete
                     :entity :document :entity-id id}))
      (tel/log! :info (str "Staged document delete topic-ids=" (vec topic-ids)
                        " cards=" (:card-count r) " entry-id=" (:entry-id r)))
      {:note-ids (:note-ids r) :topic-ids (vec topic-ids) :entry-id (:entry-id r)})
    (catch Exception e
      (tel/error! {:id ::stage-deletions} e)
      nil)))
