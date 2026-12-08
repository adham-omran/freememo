(ns freememo.card-page-groups
  "What the Card Page of an Occlusion group and of a Score card shows besides
   text fields (plans/supermemo-like-view-of-cards.md D11, D20; ticket 07 of
   that spec).

   Occlusion: the image with its masks, read only, drawn by
   card-history-modal/occlusion-rendition-html (the read-only rendering of a
   whole group that History shows), and Edit masks, which opens today's
   occlusion modal through freememo.target-modals. When the modal saves, the
   card channel moves (:update-occlusion), the route reads the group again and
   the page shows the new masks. Its six text fields are the Card Page's
   QuillFields (card-page-fields), saved by freememo.card-page-save.

   Score: the clip, the crops of its notation rectangles and its directions,
   and Edit score card. A score card is edited in its score document's
   in-view editor, not in a modal of its own, so the button opens that
   document and asks its score toolbar to load the group
   (score-toolbar/request-score-edit!). A score card has no text field, so
   this page saves nothing itself.

   Editing masks or score rectangles on the page itself is ticket 15.

   A namespace of its own beside card-page-fields, so neither grows past the
   JVM method-size limit (docs/electric-patterns.md, § State Maps for Split
   Namespaces).

   Context menu: the image, the clip and the crops are read only and carry no
   card text, and each button names its own action, so no target is built
   here (docs/feature-obligations.md, A new surface owes the context menu a
   decision). The fields below them build their own field targets."
  (:require
   [clojure.string :as str]
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.card-components :as cc]
   [freememo.card-history-modal :as history]
   [freememo.navigation :as nav]
   [freememo.score-toolbar :as score-toolbar]
   [freememo.target-modals :as target-modals]))

(defn- direction-words [d]
  (if (= d "audio-front") "audio to sheet" "sheet to audio"))

(defn score-directions-text
  "A Score card's directions in words, as its row label says them:
   \"Audio to sheet\", or \"Audio to sheet and sheet to audio\" for a pair."
  [directions]
  (let [s (str/join " and " (map direction-words (distinct directions)))]
    (if (str/blank? s) s (str (str/upper-case (subs s 0 1)) (subs s 1)))))

(defn- clock [ms]
  (let [s (quot (or ms 0) 1000)
        r (rem s 60)]
    (str (quot s 60) ":" (when (< r 10) "0") r)))

(defn score-segment-text
  "The audio segment of a Score card, as \"0:01 to 0:05\"."
  [start-ms end-ms]
  (str (clock start-ms) " to " (clock end-ms)))

(defn mask-text
  "The masks line above an occlusion image: its mode and mask count."
  [{:keys [mode geometry]}]
  (let [n (count (:rects geometry))]
    (str (if (= mode "hide-one") "Hide One" "Hide All") " (" n " mask" (when (not= 1 n) "s") ")")))

(defn open-occlusion-modal!
  "Open today's occlusion modal on group `group-id`, in edit mode."
  [group-id]
  (reset! target-modals/!occlusion-request {:kind "occlusion" :mode :edit :group-id group-id})
  nil)

(e/defn OcclusionImage
  "The read-only image and masks of the Occlusion group in `view`
   (card-page-fields/card-view), with Edit masks."
  [view]
  (e/client
    (let [occ (:occlusion view)]
      (dom/div
        (dom/props {:class "card-page__field card-page__occlusion"})
        (dom/div
          (dom/props {:class "card-page__media-head"})
          (dom/span
            (dom/props {:class "card-page__label"})
            (dom/text "Masks: " (mask-text occ)))
          (dom/button
            (dom/props {:class "btn btn-secondary btn-sm card-page__edit-masks" :type "button"})
            (dom/text "Edit masks")
            (dom/On "click" (fn [_] (open-occlusion-modal! (:group-id occ))) nil)))
        (dom/div
          (dom/props {:class "card-page__occlusion-image"})
          (cc/set-inner-html! dom/node
            (history/occlusion-rendition-html (:image-media-id occ) (:geometry occ))))))))

(e/defn ScoreMedia
  "The clip, the notation crops and the directions of the Score card in
   `view` (card-page-fields/card-view), with Edit score card, which opens the
   card's score document with the group loaded in its editor."
  [view navigate!]
  (e/client
    (let [score (:score view)
          edit-score! (fn [_]
                        (score-toolbar/request-score-edit! (:group-id score) (:root-id view))
                        (when navigate!
                          (navigate! :viewer (nav/nav-topic (:root-id view) nil))))]
      (dom/div
        (dom/props {:class "card-page__field card-page__score"})
        (dom/div
          (dom/props {:class "card-page__media-head"})
          (dom/span
            (dom/props {:class "card-page__label"})
            (dom/text (score-directions-text (:directions score))))
          (dom/button
            (dom/props {:class "btn btn-secondary btn-sm card-page__edit-score" :type "button"})
            (dom/text "Edit score card")
            (dom/On "click" edit-score! nil)))
        (dom/div
          (dom/props {:class "card-page__score-clip"})
          (dom/span
            (dom/props {:class "card-page__score-segment"})
            (dom/text "Audio " (score-segment-text (:start-ms score) (:end-ms score))))
          (dom/audio
            (dom/props {:controls true :preload "none"
                        :src (str "/api/media/" (:clip-media-id score))})))
        ;; An element of its own, mounted always (docs/electric-patterns.md).
        (dom/div
          (dom/props {:class "card-page__score-crops"})
          (e/for [media-id (e/diff-by identity (distinct (:crop-media-ids score)))]
            (dom/img
              (dom/props {:class "card-page__score-crop" :alt "Notation"
                          :src (str "/api/media/" media-id)}))))))))
