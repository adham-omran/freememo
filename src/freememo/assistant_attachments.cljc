(ns freememo.assistant-attachments
  "The Attached Images of the main Reading Assistant composer
   (plans/assistant-enable-attaching-images.md D9, D10, D11, D15, D16, D20).

   The composer holds a vector of items, one per attached image, in the order
   the reader attached them:

     {:client-id \"uuid\" :url \"blob:…\" :media-id nil-or-long}

   `:url` is a local object URL of the checked image, so the thumbnail shows at
   once. `:media-id` is nil while the image uploads through
   `editor-actions/upload-media-blob!`, and the media row's id after. A send
   carries `media-ids`, and waits while any item uploads.

   A file reaches the strip from the attach button, a paste or a drop
   (`PasteAndDrop`), through `attach-files!`. That checks it first, in order:
   its type, a conversion of AVIF to WebP, a scale to a 2048 px long edge,
   10 MiB, then 4 images to a message (D12, D13, D14). The decisions are pure
   fns. Each refusal, and a refused upload, shows in the composer's inline
   error (D16).

   An object URL is released when neither the strip nor the optimistic echo
   shows it (`ObjectUrlRelease`).

   The side-question panel has no attachments (D20): it stores nothing, so an
   image there would have no message to belong to.

   Command palette (docs/feature-obligations.md): \"Attach image\" opens the
   same picker as the button. `PalettePicker` publishes it while the composer
   is mounted, which is while the pane is open, so the palette lists the entry
   only then.

   Context menu (docs/feature-obligations.md): a thumbnail, in the strip or in
   the transcript, gets no context-menu target. It keeps the browser's own
   image menu (D11)."
  (:require
   [clojure.string :as str]
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.assistant-images :as images]
   [freememo.command-bus :as bus]
   [freememo.tooltip :as tooltip]
   #?(:cljs [freememo.editor-actions :as editor-actions])))

;; ── The strip as data ───────────────────────────────────────────────────────

(def ^:private as-is-types
  "The types uploaded as they are: the ones the server accepts on a send."
  images/accepted-mime-types)

(def ^:private converted-types
  "The types the browser converts to WebP before upload."
  #{"image/avif"})

(def accept
  "The file input's `accept` list: the types `type-decision` lets on, AVIF
   among them, because the browser converts it to WebP."
  (str/join "," (sort (concat as-is-types converted-types))))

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
  (images/url-media-id url))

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

;; ── Checks before the upload (D12, D13, D14) ────────────────────────────────
;;
;; A file goes through them in this order: its type, a conversion, a scale,
;; its size, then the count of the message. Each refusal is a map
;; `{:reason …}` that `refusal-message` words for the composer's inline error
;; (D16).

(def max-images
  "How many Attached Images one message holds (D14)."
  4)

(def max-image-bytes
  "The largest image the composer uploads, after any conversion or scale
   (D13): 10 MiB, the limit image import uses."
  (* 10 1024 1024))

(def max-edge
  "The long edge, in pixels, that a larger image is scaled to (D13)."
  2048)

(def encoded-type
  "The type a converted or scaled image is encoded as."
  "image/webp")

(defn type-decision
  "What happens to a file of type `mime` (D12).
   Post: :as-is for PNG, JPEG, WebP and GIF, which the providers take.
         :convert for AVIF, which the browser encodes as WebP.
         :refuse for any other type: SVG (the media route would serve it as a
         same-origin script), BMP, TIFF and the rest."
  [mime]
  (cond
    (as-is-types mime) :as-is
    (converted-types mime) :convert
    :else :refuse))

(defn scaled-size
  "The [width height] an image of `width` x `height` is scaled to, or nil
   when its long edge is at most `max-edge` (D13).
   Post: the long edge is `max-edge`, the ratio is kept, and neither side is
         under 1 pixel."
  [width height]
  (let [long-edge (max width height)]
    (when (> long-edge max-edge)
      (let [ratio (/ max-edge long-edge)
            side (fn [n] (max 1 (long (Math/round (double (* n ratio))))))]
        [(side width) (side height)]))))

(defn reencode?
  "True when the browser must encode the image again, as `encoded-type`:
   for a conversion, or for a scale to `size`."
  [decision size]
  (boolean (or (= :convert decision) size)))

(defn too-large?
  "True when an image of `byte-count` bytes is over `max-image-bytes`."
  [byte-count]
  (> byte-count max-image-bytes))

(defn too-many?
  "True when the strip `items` has no room for another image (D14)."
  [items]
  (>= (count items) max-images))

(defn admit
  "`items` with a new image at the end, still uploading, or nil when the
   message holds `max-images` already."
  [items client-id url]
  (when-not (too-many? items)
    (add-uploading items client-id url)))

(defn- mib
  "`byte-count` in MiB, for a reader: whole when it is whole, else one decimal."
  [byte-count]
  (let [tenths (Math/round (double (/ (* 10 byte-count) (* 1024 1024))))]
    (if (zero? (mod tenths 10))
      (str (quot tenths 10))
      (str (quot tenths 10) "." (mod tenths 10)))))

(defn refusal-message
  "The composer's inline error for the refusal `{:reason :limit}` (D16).
   `:limit` is the byte limit of a :too-large refusal, `max-image-bytes`
   when absent."
  [{:keys [reason limit]}]
  (case reason
    :unsupported-type "Attach a PNG, JPEG, WebP, GIF or AVIF image"
    :too-large (str "This image is over " (mib (or limit max-image-bytes)) " MiB")
    :too-many (str "A message can hold at most " max-images " images")
    :over-quota "Your storage is full"
    "The image did not upload, try again"))

(defn upload-refusal
  "The refusal for an upload that `/api/upload-media` refused with `code`
   and, for \"file-too-large\", the byte `limit`."
  [code limit]
  (case code
    "over-quota" {:reason :over-quota}
    "file-too-large" (cond-> {:reason :too-large} limit (assoc :limit limit))
    {:reason :upload-failed}))

(defn pasted-files
  "The clipboard items, as maps with `:kind`, that attach: each file. A paste
   of text alone attaches nothing and stays a text paste (D9)."
  [items]
  (filterv #(= "file" (:kind %)) items))

(defn file-drag?
  "True when a drag's `types` carry files, so the composer takes the drop."
  [types]
  (boolean (some #{"Files"} types)))

;; ── Browser effects ─────────────────────────────────────────────────────────

(def ^:private input-class "assistant-panel__attach-input")

(defn open-picker!
  "Open the file picker of the open assistant composer.
   Post: true when a composer is open, so its picker opened. False otherwise.
   The attach button and the \"Attach image\" palette command both call this."
  []
  #?(:cljs (if-let [input (.querySelector js/document (str "." input-class))]
             (do (.click input) true)
             false)
     :clj false))

#?(:cljs
   (defn- refused [reason] (js/Promise.resolve {:refusal {:reason reason}})))

#?(:cljs
   (defn- encode!
     "A Promise of `bitmap` drawn at `size` and encoded as `encoded-type`."
     [bitmap [width height]]
     (js/Promise.
       (fn [resolve reject]
         (let [canvas (.createElement js/document "canvas")]
           (set! (.-width canvas) width)
           (set! (.-height canvas) height)
           (.drawImage (.getContext canvas "2d") bitmap 0 0 width height)
           (.toBlob canvas
             (fn [blob]
               (if blob (resolve blob) (reject (js/Error. "no encoder"))))
             encoded-type 0.9))))))

#?(:cljs
   (defn- prepare!
     "A Promise of `{:blob b}`, the image to upload for `file`, or of
      `{:refusal r}`. Runs the type, conversion, scale and size checks in
      that order (D12, D13). A file the browser cannot decode is refused as
      an unsupported type."
     [^js file]
     (let [decision (type-decision (.-type file))]
       (if (= :refuse decision)
         (refused :unsupported-type)
         (-> (js/createImageBitmap file)
           (.then (fn [^js bitmap]
                    (let [width (.-width bitmap)
                          height (.-height bitmap)
                          size (scaled-size width height)]
                      (if (reencode? decision size)
                        (.finally (encode! bitmap (or size [width height]))
                          #(.close bitmap))
                        (do (.close bitmap) file)))))
           (.then (fn [^js blob]
                    (if (too-large? (.-size blob))
                      {:refusal {:reason :too-large}}
                      {:blob blob}))
             (fn [_] {:refusal {:reason :unsupported-type}})))))))

#?(:cljs
   (defn- attach-one!
     "A Promise that checks `file`, then attaches and uploads it."
     [file !attachments !error]
     (-> (prepare! file)
       (.then
         (fn [{:keys [blob refusal]}]
           (if refusal
             (reset! !error (refusal-message refusal))
             (let [client-id (str (random-uuid))
                   url (js/URL.createObjectURL blob)
                   [before after] (swap-vals! !attachments
                                    #(or (admit % client-id url) %))]
               (if (= before after)
                 (do (js/URL.revokeObjectURL url)
                   (reset! !error (refusal-message {:reason :too-many})))
                 ;; Not awaited: the next file is checked while this uploads.
                 (-> (editor-actions/upload-media-blob! blob)
                   (.then (fn [media-url]
                            (if-let [media-id (url-media-id media-url)]
                              (swap! !attachments mark-uploaded client-id media-id)
                              (throw (js/Error. "the server named no image.")))))
                   (.catch (fn [^js error]
                             (swap! !attachments remove-attachment client-id)
                             (reset! !error
                               (refusal-message
                                 (upload-refusal (.-code error) (.-limit error)))))))))))))))

(defn attach-files!
  "Check each of `files`, in order, and attach and upload each that passes:
   its type, a conversion of AVIF to WebP, a scale to a `max-edge` long edge,
   its size, then the count of the message (D12, D13, D14). The button, a
   paste and a drop all come here.
   Post: each attached image shows at once, from an object URL. An upload
         that succeeds fills in its media id. A refused file, or an upload
         that fails, leaves no thumbnail and puts its reason in `!error`
         (D16)."
  [files !attachments !error]
  #?(:cljs
     (reduce (fn [chain file]
               (.then chain #(attach-one! file !attachments !error)))
       (js/Promise.resolve nil) files)
     :clj nil))

(defn paste-files!
  "Attach each file a paste into the composer carries (D9).
   Post: a paste with a file attaches it, and puts no text in the field. A
         paste of text alone is left to the browser, as a text paste."
  [event !attachments !error]
  #?(:cljs
     (let [^js data (.-clipboardData event)
           files (->> (pasted-files
                        (map (fn [^js item] {:kind (.-kind item) :item item})
                          (some-> data .-items js/Array.from array-seq)))
                   (keep #(.getAsFile ^js (:item %)))
                   vec)]
       (when (seq files)
         (.preventDefault event)
         (attach-files! files !attachments !error)))
     :clj nil))

(defn drag-over!
  "Let the composer take a drag that carries files. A drag of text alone is
   left to the browser."
  [event]
  #?(:cljs
     (let [^js data (.-dataTransfer event)]
       (when (and data (file-drag? (array-seq (js/Array.from (.-types data)))))
         (.preventDefault event)
         (set! (.-dropEffect data) "copy")))
     :clj nil))

(defn drop-files!
  "Attach each file dropped on the composer (D9). A drop of something that
   is not a file is left to the browser."
  [event !attachments !error]
  #?(:cljs
     (let [^js data (.-dataTransfer event)
           files (when data (vec (array-seq (js/Array.from (.-files data)))))]
       (when (seq files)
         (.preventDefault event)
         (attach-files! files !attachments !error)))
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

(e/defn PalettePicker
  "Publish the picker for the palette's \"Attach image\" while mounted (D9),
   and retract it on unmount. Mount it once, in the main composer. No DOM."
  []
  (e/client
    ;; A fn of this mount's own, so a remount's late unmount cannot retract
    ;; the next mount's picker.
    (let [open! (fn [] (open-picker!))]
      (e/on-unmount #(bus/retract-ctx-value! :open-assistant-image-picker! open!))
      (bus/publish-ctx! {:open-assistant-image-picker! open!}))))

(e/defn PasteAndDrop
  "Paste and drop for the element it is called in, the composer (D9). Each
   effect runs from its event, and a file goes through `attach-files!`, as
   one the button picks does."
  [!attachments !error]
  (e/client
    [(dom/On "paste" (fn [event] (paste-files! event !attachments !error)) nil)
     (dom/On "dragover" (fn [event] (drag-over! event)) nil)
     (dom/On "drop" (fn [event] (drop-files! event !attachments !error)) nil)]))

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
