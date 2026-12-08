(ns freememo.card-row-label
  "The one-line label of a card row in the Hierarchy Panel
   (plans/supermemo-like-view-of-cards.md D21).

   The panel's read gives each card a short label source, :label_src, and never
   its whole body: the question of a Basic card, the cloze text of a Cloze
   card, the question of an Overlapping card, the Header of an Occlusion card.
   A Score card has no text, so its label is its direction.

   Pure and platform-free, so the JVM tests reach it with no database."
  (:require [clojure.string :as str]
            [freememo.cloze :as cloze]))

(def max-chars
  "The visible characters a label keeps before its ellipsis. The row's CSS
   clips it to the panel's width with its own ellipsis as well."
  120)

(def ^:private entities
  {"&amp;" "&" "&lt;" "<" "&gt;" ">" "&quot;" "\"" "&#39;" "'" "&nbsp;" " "})

(defn plain-text
  "`html` as one line of plain text.
   Post: no tag, the common entities decoded, each run of whitespace one
         space, trimmed. nil gives \"\"."
  [html]
  (if (string? html)
    (-> html
        (str/replace #"<[^>]*>" " ")
        (str/replace #"&(?:amp|lt|gt|quot|nbsp|#39);" #(get entities % " "))
        (str/replace #"&#?\w+;" " ")
        (str/replace #"\s+" " ")
        str/trim)
    ""))

(defn- one-line
  "`text` cut to max-chars, with an ellipsis when cut. Blank gives (empty)."
  [text]
  (cond
    (str/blank? text) "(empty)"
    (> (count text) max-chars) (str (subs text 0 max-chars) "…")
    :else text))

(defn- direction [d]
  (if (= d "audio-front") "audio to sheet" "sheet to audio"))

(defn- capitalize-first [s]
  (if (str/blank? s) s (str (str/upper-case (subs s 0 1)) (subs s 1))))

(defn- score-label [row]
  (let [dirs (distinct (map :flashcards/score_direction (or (seq (:members row)) [row])))]
    (capitalize-first (str/join " and " (map direction dirs)))))

(defn- occlusion-label [row]
  (let [header (plain-text (:label_src row))
        n (or (:occlusion_mask_count row) 0)]
    (if (str/blank? header)
      (str "Image occlusion (" n " mask" (when (not= 1 n) "s") ")")
      (one-line header))))

(defn label
  "The one-line label of a card row.
   Pre : `row` is a card row of the panel's read, or a display row of
         card-rows/collapse-groups over them. It carries :flashcards/kind and
         :label_src. An occlusion row also carries :occlusion_mask_count, and a
         score row :flashcards/score_direction (or :members that do).
   Post: a non-blank string of at most max-chars characters and an ellipsis."
  [row]
  (case (:flashcards/kind row)
    "occlusion" (occlusion-label row)
    "score"     (score-label row)
    "cloze"     (one-line (plain-text (cloze/back-for-ord (:label_src row) 1 identity)))
    (one-line (plain-text (:label_src row)))))
