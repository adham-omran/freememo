(ns freememo.assistant-attachments
  "The Attached Images of the main Reading Assistant composer
   (plans/assistant-enable-attaching-images.md D9, D10, D11, D15, D16, D20).

   The composer holds a vector of items, one per attached image, in the order
   the reader attached them:

     {:client-id \"uuid\" :url \"blob:…\" :media-id nil-or-long}

   `:url` is a local object URL of the chosen file, so the thumbnail shows at
   once. `:media-id` is nil while the image uploads through
   `editor-actions/upload-media-blob!`, and the media row's id after. A send
   carries `media-ids`, and waits while any item uploads.

   An object URL is released when neither the strip nor the optimistic echo
   shows it (`ObjectUrlRelease`).

   The side-question panel has no attachments (D20): it stores nothing, so an
   image there would have no message to belong to.

   Context menu (docs/feature-obligations.md): a thumbnail, in the strip or in
   the transcript, gets no context-menu target. It keeps the browser's own
   image menu (D11)."
  (:require
   [clojure.string :as str]
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.assistant-images :as images]
   [freememo.tooltip :as tooltip]
   #?(:cljs [freememo.editor-actions :as editor-actions])))

;; ── The strip as data ───────────────────────────────────────────────────────

(def accept
  "The file input's `accept` list. AVIF is stored as uploaded until ticket 08
   converts it, and the server's checks refuse it at the send."
  "image/png,image/jpeg,image/webp,image/gif,image/avif")

(defn add-uploading
  "`items` with a new image at the end, still uploading."
  [items client-id url]
  (conj (vec items) {:client-id client-id :url url :media-id nil}))

(defn mark-uploaded
  "`items` with the image `client-id` holding `media-id`.
   Post: unchanged when the reader removed that image while it uploaded."
  [items client-id media-id]
  (mapv #(if (= client-id (:client-id %)) (assoc % :media-id media-id) %) items))

(defn remove-attachment
  "`items` without the image `client-id`."
  [items client-id]
  (into [] (remove #(= client-id (:client-id %))) items))

(defn uploading?
  "True while any image of `items` has no media id yet."
  [items]
  (boolean (some (comp nil? :media-id) items)))

(defn media-ids
  "The media ids of the uploaded images of `items`, in strip order."
  [items]
  (into [] (keep :media-id) items))

(defn url-media-id
  "The media id that the upload URL `/api/media/<id>` names, or nil."
  [url]
  (when url
    (images/part-media-id {:type "image_url" :image_url {:url url}})))

(defn sendable?
  "True when a send of `text`, `annotation-items` and `items` may go.
   Post: false while an image uploads. Otherwise true for text, for an
         annotation, or for at least one image with a blank text (D15)."
  [text annotation-items items]
  (and (not (uploading? items))
    (or (not (str/blank? text))
      (boolean (seq annotation-items))
      (boolean (seq items)))))

(defn restore
  "The strip after a failed send of `sent`: the sent images first, then any
   image attached since that is not one of them (D16)."
  [current sent]
  (let [sent-ids (set (map :client-id sent))]
    (into (vec sent) (remove #(sent-ids (:client-id %))) current)))

(defn echo-images
  "What the optimistic echo shows of `items`: each local thumbnail."
  [items]
  (mapv #(select-keys % [:client-id :url]) items))

(defn shown-urls
  "Every object URL that the strip `items` or the echo `echo` shows."
  [items echo]
  (into #{} (keep :url) (concat items (:images echo))))

(defn urls-to-release
  "The URLs of `previous` that `now` no longer shows."
  [previous now]
  (into [] (remove (set now)) previous))

(defn thumbnail-name [index] (str "Attached image " (inc index)))

(defn remove-name [index] (str "Remove attached image " (inc index)))

(defn upload-error
  "The composer's inline error for an upload that failed with `message`."
  [message]
  (str "The image did not upload: " message))

;; ── Browser effects ─────────────────────────────────────────────────────────

(def ^:private input-class "assistant-panel__attach-input")

(defn open-picker!
  "Open the file picker of the open assistant composer.
   Post: true when a composer is open, so its picker opened. False otherwise.
   Ticket 09's command-palette entry calls this."
  []
  #?(:cljs (if-let [input (.querySelector js/document (str "." input-class))]
             (do (.click input) true)
             false)
     :clj false))

(defn attach-files!
  "Attach each of `files` to the strip in `!attachments`, and upload it.
   Post: each file shows at once, from an object URL. An upload that succeeds
         fills in its media id. One that fails leaves no thumbnail, and puts
         its reason in `!error`."
  [files !attachments !error]
  #?(:cljs
     (doseq [file files]
       (let [client-id (str (random-uuid))
             url (js/URL.createObjectURL file)]
         (swap! !attachments add-uploading client-id url)
         (-> (editor-actions/upload-media-blob! file)
           (.then (fn [media-url]
                    (if-let [media-id (url-media-id media-url)]
                      (swap! !attachments mark-uploaded client-id media-id)
                      (throw (js/Error. "the server named no image.")))))
           (.catch (fn [error]
                     (swap! !attachments remove-attachment client-id)
                     (reset! !error (upload-error (.-message error))))))))
     :clj nil))

(defn release-unshown!
  "Revoke each object URL in `@!shown` that `now` no longer shows, and keep
   `now` in `!shown`."
  [!shown now]
  #?(:cljs (doseq [url (urls-to-release @!shown now)]
             (js/URL.revokeObjectURL url))
     :clj nil)
  (reset! !shown now)
  nil)

(e/defn ObjectUrlRelease
  "Revoke each object URL when nothing shows it any more: not the strip
   `attachments`, and not the optimistic echo `echo`. All of them go when the
   panel unmounts."
  [attachments echo]
  (e/client
    (let [!shown (atom #{})]
      (e/on-unmount #(release-unshown! !shown #{}))
      (release-unshown! !shown (shown-urls attachments echo)))))

;; ── Components ──────────────────────────────────────────────────────────────

(e/defn AttachButton
  "The attach button beside Send, and the hidden image file input it opens.
   Always mounted, with constant props, so it can sit in the composer footer
   inside the text field's `e/amb`. The upload runs from the change event."
  [!attachments !error]
  (e/client
    (dom/span
      (dom/props {:class "assistant-panel__attach"})
      (dom/input
        (dom/props {:type "file" :accept accept :multiple true :tabindex "-1"
                    :aria-hidden "true" :class input-class
                    :style {:display "none"}})
        (dom/On "change"
          (fn [event]
            (let [input (.-target event)]
              (attach-files! (vec (array-seq (.-files input))) !attachments !error)
              (set! (.-value input) "")))
          nil))
      (dom/button
        (dom/props {:type "button" :class "btn btn-secondary assistant-panel__attach-button"})
        (tooltip/Tooltip! "Attach image" :aria? true)
        (dom/text "+")
        (dom/On "click" (fn [_] (open-picker!)) nil)))))

(e/defn AttachmentStrip
  "The thumbnails of the Attached Images above the text field (D10). It
   mounts always, in an element of its own, and sits outside the text
   field's `e/amb`. Each thumbnail is keyed by its client id."
  [attachments !attachments]
  (e/client
    (dom/div
      (dom/props {:class (str "assistant-panel__attachments"
                           (when (empty? attachments) " assistant-panel__attachments--empty"))})
      (e/for [[index item] (e/diff-by (comp :client-id second)
                             (map-indexed vector attachments))]
        (dom/div
          (dom/props {:class (str "assistant-panel__attachment"
                               (when (nil? (:media-id item))
                                 " assistant-panel__attachment--uploading"))
                      :aria-busy (str (nil? (:media-id item)))})
          (dom/img
            (dom/props {:src (:url item) :alt (thumbnail-name index)
                        :class "assistant-panel__attachment-image"}))
          (dom/span
            (dom/props {:class "assistant-panel__attachment-status" :aria-live "polite"})
            (dom/text (if (nil? (:media-id item)) "Uploading" "")))
          (dom/button
            (dom/props {:class "assistant-panel__attachment-remove" :type "button"})
            (tooltip/Tooltip! (remove-name index) :aria? true)
            (dom/text "×")
            (dom/On "click"
              (fn [_] (swap! !attachments remove-attachment (:client-id item)))
              nil)))))))

(e/defn EchoImages
  "The local thumbnails of the optimistic echo, under its text (D11)."
  [images]
  (e/client
    (dom/div
      (dom/props {:class "assistant-msg__images"})
      (e/for [[index image] (e/diff-by (comp :client-id second)
                              (map-indexed vector images))]
        (dom/img
          (dom/props {:src (:url image) :alt (thumbnail-name index)
                      :class "assistant-msg__image"}))))))

(e/defn MessageImages
  "A stored user turn's images, under its text (D11). Each links to the full
   image in a new tab. The ids come with the transcript row, so no row reads
   the server again. One media id can repeat, so a thumbnail is keyed by its
   position."
  [media-ids]
  (e/client
    (dom/div
      (dom/props {:class "assistant-msg__images"})
      (e/for [[index media-id] (e/diff-by first (map-indexed vector media-ids))]
        (dom/a
          (dom/props {:href (str images/media-url-prefix media-id) :target "_blank"
                      :rel "noopener" :class "assistant-msg__image-link"})
          (dom/img
            (dom/props {:src (str images/media-url-prefix media-id)
                        :alt (thumbnail-name index) :loading "lazy"
                        :class "assistant-msg__image"})))))))
