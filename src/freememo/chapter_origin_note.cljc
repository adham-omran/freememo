(ns freememo.chapter-origin-note
  "The note on a chapter PDF: the extracts and cards that stayed on the
   original PDF for this chapter's pages, with a link to the original at the
   chapter's first page. It shows nothing when the PDF is no chapter, the
   range has no work, or the original is gone. See
   plans/pdf-chapter-split-wizard.md (W6)."
  (:require [hyperfiddle.electric3 :as e]
            [hyperfiddle.electric-dom3 :as dom]
            [freememo.logging :as log]
            #?(:clj [freememo.pdf-split :as split])
            #?(:clj [freememo.user-state :as us])))

(defn note*
  "Server only. {:original-id :from :to :extracts :cards}, or nil."
  [_rev user-id topic-id]
  #?(:clj (try (split/chapter-note user-id topic-id)
               (catch Exception e
                 (log/log-error (str "Chapter origin note failed for topic " topic-id ": " (.getMessage e)))
                 nil))
     :cljs nil))

(defn- plural [n word] (str n " " word (when (not= 1 n) "s")))

(defn note-text
  "\"N extracts and M cards on the original, pages A-B\"."
  [{:keys [extracts cards from to]}]
  (str (plural extracts "extract") " and " (plural cards "card")
    " on the original, pages " from "-" to))

(e/defn ChapterOriginNote
  "Mounted above a PDF's content. `pdf-root-id` is the PDF root topic."
  [user-id pdf-root-id]
  (e/client
    (let [note (peek (e/as-vec
                       (when pdf-root-id
                         (e/server
                           (let [rev (+ (e/watch (us/get-atom user-id :card-mutations))
                                       (e/watch (us/get-atom user-id :tree-mutations)))]
                             (e/Offload #(note* rev user-id pdf-root-id)))))))]
      (when note
        (dom/p
          (dom/props {:class "wz-muted chapter-origin-note" :role "note"})
          (dom/text (str (note-text note) " "))
          (dom/a (dom/props {:href (str "/viewer/topic/" (:original-id note) "/" (:from note))})
            (dom/text "Open the original")))))))
