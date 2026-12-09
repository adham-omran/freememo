(ns freememo.assistant-images
  "The rules for the Attached Images of one Reading Assistant message
   (plans/assistant-enable-attaching-images.md D1, D2, D12, D14, D15).

   A send carries an ordered list of media ids. The images themselves are
   rows of `media`, kind `image`, uploaded before the send. This namespace
   is plain data and pure functions, so the composer and the server state one
   limit and one type list."
  (:require [clojure.string :as str]))

(def max-per-message
  "How many images one message can hold (D14)."
  4)

(def accepted-mime-types
  "The image types OpenRouter accepts (D12). The media upload endpoint takes
   any `image/*`, SVG included, so a send checks this list again."
  #{"image/png" "image/jpeg" "image/webp" "image/gif"})

(def image-only-title
  "The title of a chat whose first message has images and no text (D15)."
  "Image")

(def too-many-error
  (str "A message can hold at most " max-per-message " images."))

(def unavailable-error
  "An attached image is not in your media. Remove it and attach it again.")

(def unsupported-type-error
  "An attached image has an unsupported type. Attach a PNG, JPEG, WebP or GIF image.")

(def compact-error
  "/compact takes no images. Remove the images, or send them as a message.")

(defn normalize
  "The media ids of a send as a vector of longs, in the order given.
   Nil and an empty list are both []."
  [ids]
  (mapv long (or ids [])))

(defn refusal
  "Why the send of `ids` must be refused, or nil when it may go.
   `owned-rows` are the media rows of the sender among `ids`, each
   {:id :kind :mime_type}. An id with no row is not the sender's.
   Post: an error string for more than `max-per-message` ids, an id the
         sender does not own, a row that is not kind `image`, or a MIME type
         outside `accepted-mime-types`. Nil for no ids. One id may repeat:
         media is deduplicated, so the same image attached twice is one id."
  [ids owned-rows]
  (let [by-id (into {} (map (juxt :id identity)) owned-rows)]
    (cond
      (empty? ids) nil
      (> (count ids) max-per-message) too-many-error
      (not-every? by-id ids) unavailable-error
      (not-every? #(= "image" (:kind (by-id %))) ids) unsupported-type-error
      (not-every? #(accepted-mime-types (some-> (:mime_type (by-id %)) str/lower-case)) ids)
      unsupported-type-error
      :else nil)))

;; ── Image parts of a provider request (D3, D4) ──────────────────────────────

(def media-url-prefix
  "The path of a media row's bytes. A stored request names an image by this
   URL plus its id. The reader's session guards it, so a provider cannot fetch
   it: the outgoing copy holds a data URL instead."
  "/api/media/")

(def omitted-image-text
  "The text that takes the place of an image the outgoing copy cannot send."
  "[image omitted]")

(def body-image-not-sent-text
  "The text that takes the place of a Body Image in a source turn when the
   image itself is not sent
   (plans/fix-images-uploaded-being-omitted-from-the-context.md D4, D7)."
  "[image not sent]")

(def body-image-not-sent-label
  "The end of the evidence label of a Body Image that was not sent (D7)."
  " (not sent)")

(defn body-image-marker
  "What the model reads in place of a Body Image that is not sent:
   `body-image-not-sent-text`, then a space and `alt` when it is not blank."
  [alt]
  (if (str/blank? alt)
    body-image-not-sent-text
    (str body-image-not-sent-text " " (str/trim alt))))

(defn media-part
  "The `image_url` part that names media row `media-id`."
  [media-id]
  {:type "image_url" :image_url {:url (str media-url-prefix media-id)}})

(defn url-media-id
  "The media id that the URL `/api/media/<id>` names, or nil for any other
   URL, nil included."
  [url]
  (let [url (str url)]
    (when (str/starts-with? url media-url-prefix)
      (let [tail (subs url (count media-url-prefix))]
        (when (re-matches #"\d+" tail)
          #?(:clj (Long/parseLong tail) :cljs (js/parseInt tail 10)))))))

(defn part-media-id
  "The media id that `part` names, or nil when it is not an `image_url` part
   with a `media-url-prefix` URL."
  [part]
  (when (= "image_url" (:type part))
    (url-media-id (get-in part [:image_url :url]))))

(defn user-content
  "The content of a user turn with `text` and the Attached Images
   `media-ids`, in position order.
   Post: `text` itself when there are no images, so a chat with no images
         sends the request it sent before. Else a vector of parts: a text part
         when `text` is not blank, then one `media-part` per image."
  [text media-ids]
  (if (empty? media-ids)
    text
    (into (if (str/blank? text) [] [{:type "text" :text text}])
      (map media-part)
      media-ids)))
