(ns freememo.util
  "Shared utility functions for display formatting."
  (:require [clojure.string :as str])
  #?(:clj (:import [java.time LocalDateTime ZoneId]
                    [java.time.format DateTimeFormatter])))

;; ── URL query-string state ──────────────────────────────────────────
;; Generic mechanics only: these know nothing about any page's filter
;; vocabulary. Callers own the param names and the value grammar.
;;
;; replaceState, never pushState — no history entry and no popstate, so the
;; SPA router never re-resolves or remounts. Same discipline as
;; search_page.cljc's update-url! and nav/set-url-page!.

(defn query-params
  "Parse the current URL's query string into a map of string→string.
   Pre:  none. Post: {} on the JVM or when there is no query string."
  []
  #?(:cljs (let [p (js/URLSearchParams. (.. js/window -location -search))]
             (reduce (fn [m k] (assoc m k (.get p k)))
               {} (js->clj (js/Array.from (.keys p)))))
     :clj {}))

(defn set-query-params!
  "Rewrite the current URL's query string from `params` (string→value map),
   omitting entries whose value is nil or blank so defaults stay out of the URL.
   Pre:  keys are strings; values stringify meaningfully.
   Post: window.location.search reflects `params`; history.length unchanged;
         no-op when the resulting URL already matches."
  [params]
  #?(:cljs
     (let [p (js/URLSearchParams.)]
       (doseq [[k v] params]
         (when-not (str/blank? (str v)) (.set p k (str v))))
       (let [qs (.toString p)
             path (.. js/window -location -pathname)
             next-url (if (str/blank? qs) path (str path "?" qs))
             cur-url (str path (.. js/window -location -search))]
         (when (not= next-url cur-url)
           (.replaceState js/window.history nil "" next-url))))
     :clj nil))

;; ── Media ───────────────────────────────────────────────────────────

(def storable-image-mime-types
  "MIME types an image may declare to be pasted, dropped, or re-hosted into the
   media table. Single source of truth for both ends of that path:
   `editor-actions/install-attachment-upload!` filters clipboard/drop files against
   it, and `image-rehost/rehost-data-uris!` filters data: <img src> against it.

   Renderable raster formats only, and the exclusions are deliberate:

   - `image/svg+xml` — `get-media-handler` echoes the stored mime_type as the
     response Content-Type with no `nosniff`, so a stored SVG is a same-origin
     script when /api/media/<id> is navigated to directly.
   - `image/bmp`, `image/tiff` — storable, but browsers will not render them in
     an <img>, so accepting them trades a clear rejection for a broken image.

   The server-side filter is also a type gate, not just a format preference:
   `html-cleaner/clean-html` allow-lists the `data` protocol on <img src> with
   no MIME restriction, so without it a crafted `data:text/html;base64,…` src
   would be stored as kind \"image\" and echoed back as HTML."
  #{"image/png" "image/jpeg" "image/jpg" "image/gif" "image/webp" "image/avif"})

(def storable-audio-mime-types
  "MIME types an audio clip may declare to be dropped, pasted, or picked into
   the media table. The twin of `storable-image-mime-types`, read by the same
   filter in `editor-actions/install-attachment-upload!`.

   MP3 alone, and the set matches the server rather than leading it:
   `api/upload-media-handler` accepts exactly `audio/mpeg` beside `image/*`, so
   a wider set here would earn a 400 rather than a clip. `mime->ext` also maps
   only `audio/mpeg` to a real extension, and a clip pushed to Anki is named
   from that map — every other audio type would arrive as `.bin` and play
   nowhere."
  #{"audio/mpeg"})

(defn mime->ext
  "File extension for a MIME type, without the dot.

   Single source of truth for this mapping. Three sites previously carried
   their own: `anki-sync-helpers` had this table, and `editor-actions` +
   the image context menu each derived the extension as
   `(last (str/split mime #\"/\"))` — which yields \"jpeg\" for image/jpeg
   and \"svg+xml\" for image/svg+xml.

   Pre : `mime` is a MIME string, or nil, with or without parameters
         already stripped by the caller.
   Post: returns a lowercase extension; \"bin\" for anything unrecognised.
   Inv : total — never throws, never returns nil or a string with a dot."
  [mime]
  (case (str/lower-case (or mime ""))
    "image/png"     "png"
    "image/jpeg"    "jpg"
    "image/jpg"     "jpg"
    "image/gif"     "gif"
    "image/webp"    "webp"
    "image/svg+xml" "svg"
    "image/bmp"     "bmp"
    "image/tiff"    "tiff"
    "audio/mpeg"    "mp3"
    "bin"))

(defn strip-html-tags
  "Remove HTML tags from a string, collapse whitespace, and trim.
   Returns empty string for nil/non-string input."
  [html]
  (if (string? html)
    (-> html
        (str/replace #"<[^>]*>" " ")
        (str/replace #"&[a-zA-Z]+;" " ")
        (str/replace #"&#\d+;" " ")
        (str/replace #"\s+" " ")
        str/trim)
    ""))

(defn truncate
  "Truncate string to n chars, adding ellipsis if longer."
  [s n]
  (if (and (string? s) (> (count s) n))
    (str (subs s 0 n) "...")
    (or s "")))

(defn extract-preview
  "Generate a clean text preview from HTML content.
   Strips tags, then truncates to n chars (default 80)."
  ([html] (extract-preview html 80))
  ([html n]
   (truncate (strip-html-tags html) n)))

(defn mac-platform? []
  #?(:cljs (boolean (re-find #"(?i)mac" (str (.-platform js/navigator))))
     :clj false))

(defn firefox-browser? []
  #?(:cljs (boolean (re-find #"(?i)firefox" (str (.-userAgent js/navigator))))
     :clj false))

;; The test of "is the live selection inside this surface", shared by every
;; read-only surface a card action takes a passage from: the code pane's views
;; (`freememo.code-pane`) and the PDF text layer (`freememo.pdf-viewer`).
(defn selection-root
  "The element matching `selector` that holds both ends of the live selection.
   Pre : none. Client only; nil on the JVM.
   Post: [selection element], or nil when nothing is selected or the two ends
         sit in different elements, or outside any."
  [selector]
  #?(:cljs
     (when-let [sel (.getSelection js/window)]
       (when (and (pos? (.-rangeCount sel)) (not (.-isCollapsed sel)))
         (let [element-of (fn [n] (when n (if (= 1 (.-nodeType n)) n (.-parentElement n))))
               anchor (some-> (element-of (.-anchorNode sel)) (.closest selector))
               focus (some-> (element-of (.-focusNode sel)) (.closest selector))]
           (when (and anchor (identical? anchor focus))
             [sel anchor]))))
     :clj nil))

;; Debounce helper for search-as-you-type inputs — delays a server-bound
;; derived value behind rapid client input so every keystroke doesn't fire a
;; query. Does not touch the input's own displayed value (callers keep that
;; on its own, un-debounced atom when the input is controlled).
(defn cancel-debounce!
  "Cancel the timer owned by this input frame."
  [!timer]
  #?(:cljs (when-let [timer @!timer]
             (js/clearTimeout timer)
             (reset! !timer nil))
     :clj nil))

(defn debounce!
  "Reset `!debounced` to `v` after `ms` of idle time, cancelling any pending
   timer from a previous call. `!timer` is a plain (atom nil) owned by the
   caller, holding the in-flight setTimeout id."
  [!timer !debounced v ms]
  #?(:cljs
     (do
       (cancel-debounce! !timer)
       (reset! !timer (js/setTimeout #(do (reset! !timer nil)
                                        (reset! !debounced v)) ms)))
     :clj nil))

(defn reset-on-key!
  "Resets each atom of `pairs` ([[!a v] …]) to its `v` when `k` differs from
   the key that `!seen` holds for `slot`, then records `k`. Returns nil.

   The one reset path for view state that outlives its subject. The Topic View
   stays mounted across a Learn Session Next (plans/learn-next-in-place.md), so
   a component's atoms see the next topic as a new key, not as a new mount.
   Call this with the topic id as `k`, and an atom that holds topic N's state
   starts clean on topic N+1. An equal key does nothing, so a refresh that
   re-emits the same id keeps what the user changed.

   `!seen` maps `slot` to the key last seen. An absent slot always resets, so
   the first call on a mount seeds the atoms.

   `on-reset!`, when given, is a thunk that runs on each reset, before the
   atoms. It resets what no atom holds, for example the text of an
   uncontrolled input."
  ([!seen slot k pairs] (reset-on-key! !seen slot k pairs nil))
  ([!seen slot k pairs on-reset!]
   (when (not= (get @!seen slot ::unseeded) k)
     (swap! !seen assoc slot k)
     (when on-reset! (on-reset!))
     (doseq [[!a v] pairs]
       (reset! !a v)))
   nil))

;; Drag helper for split-pane dividers (PointerEvent API — works for mouse, touch, and stylus)
(defn start-drag!
  "Begin a split-pane drag. Call from a pointerdown handler.
   axis: :x for horizontal, :y for vertical.
   `on-commit` (optional) is called with the final pct on pointerup, for
   persistence — mirrors start-drag-px!."
  ([e axis !pct] (start-drag! e axis !pct nil))
  ([e axis !pct {:keys [on-commit]}]
   #?(:clj nil
      :cljs
      (do
        (.preventDefault e)
        (let [target (.-currentTarget e)
              horizontal? (= axis :x)
              start-pos (if horizontal? (.-clientX e) (.-clientY e))
              start-pct @!pct
              parent (.-parentElement target)
              parent-size (if horizontal? (.-offsetWidth parent) (.-offsetHeight parent))
              on-move (fn [me]
                        (let [delta (- (if horizontal? (.-clientX me) (.-clientY me)) start-pos)
                              delta-pct (* (/ delta parent-size) 100)
                              new-pct (-> (+ start-pct delta-pct) (max 15) (min 85))]
                          (reset! !pct new-pct)))
              on-up (fn self [ue]
                      (.releasePointerCapture target (.-pointerId ue))
                      (.removeEventListener target "pointermove" on-move)
                      (.removeEventListener target "pointerup" self)
                      (when on-commit (on-commit @!pct)))]
          (.setPointerCapture target (.-pointerId e))
          (.addEventListener target "pointermove" on-move)
          (.addEventListener target "pointerup" on-up))))))

;; Pixel-width drag for side panels (PointerEvent API — mouse, touch, stylus).
;; Distinct from start-drag! (which is %-of-parent for split panes): here the
;; panel has a fixed pixel width, so the helper drives a px atom directly and
;; never reads parent size — `min`/`max` are resolved by the caller.
(defn start-drag-px!
  "Begin a panel-width drag. Call from a pointerdown handler.
   Resets `!width-px` live during the drag, clamped to [min max].
   `invert?` true when the handle is on the panel's left edge (pins): dragging
   right shrinks the panel. `on-commit` (optional) is called with the final
   width on pointerup, for persistence."
  [e !width-px {:keys [min max invert? on-commit]}]
  #?(:clj nil
     :cljs
     (do
       (.preventDefault e)
       (let [target (.-currentTarget e)
             start-pos (.-clientX e)
             start-w @!width-px
             on-move (fn [me]
                       (let [delta (- (.-clientX me) start-pos)
                             signed (if invert? (- delta) delta)
                             new-w (-> (+ start-w signed)
                                     (cljs.core/max min)
                                     (cljs.core/min max))]
                         (reset! !width-px new-w)))
             on-up (fn self [ue]
                     (.releasePointerCapture target (.-pointerId ue))
                     (.removeEventListener target "pointermove" on-move)
                     (.removeEventListener target "pointerup" self)
                     (when on-commit (on-commit @!width-px)))]
         (.setPointerCapture target (.-pointerId e))
         (.addEventListener target "pointermove" on-move)
         (.addEventListener target "pointerup" on-up)))))

;; Keyboard analogs of the two drag helpers (WCAG 2.1.1 — resize must work
;; without a pointer). Call from a keydown handler on the divider; both
;; return nil for non-resize keys so callers can fall through.

(defn key-resize-pct!
  "Step a split percentage by ±2 on the arrow keys matching `axis`
   (:x → Left/Right, :y → Up/Down), clamped to the same [15 85] as
   start-drag!. Calls `on-commit` (nilable) with the new pct."
  [e axis !pct on-commit]
  #?(:clj nil
     :cljs
     (let [delta (case [axis (.-key e)]
                   [:x "ArrowLeft"] -2 [:x "ArrowRight"] 2
                   [:y "ArrowUp"] -2 [:y "ArrowDown"] 2
                   nil)]
       (when delta
         (.preventDefault e)
         (let [nv (-> (+ @!pct delta) (cljs.core/max 15) (cljs.core/min 85))]
           (reset! !pct nv)
           (when on-commit (on-commit nv))
           nv)))))

(defn key-resize-px!
  "Step a panel pixel width by ±16 on ArrowLeft/ArrowRight, clamped to
   [min max] like start-drag-px!. `invert?` true when the handle is on the
   panel's left edge (arrows track the DIVIDER's motion, so ArrowRight
   shrinks an invert? panel). Calls `on-commit` (nilable) with the new width."
  [e !width-px {:keys [min max invert? on-commit]}]
  #?(:clj nil
     :cljs
     (let [dir (case (.-key e) "ArrowLeft" -16 "ArrowRight" 16 nil)]
       (when dir
         (.preventDefault e)
         (let [signed (if invert? (- dir) dir)
               nv (-> (+ (or @!width-px 0) signed)
                    (cljs.core/max min)
                    (cljs.core/min max))]
           (reset! !width-px nv)
           (when on-commit (on-commit nv))
           nv)))))

(defn panel-resize-max
  "Max px this side panel may grow to without shrinking the flex content
   column below `content-floor`. The only reclaimable space is the content
   column's width above the floor; the opposite panel is flex-shrink:0 and
   never yields. `handle-node` is the resize handle (its parent is the panel
   root). `content-side` is :after (content is the next sibling, left/hierarchy
   panel) or :before (previous sibling, right/pins panel)."
  [handle-node content-side content-floor]
  #?(:clj content-floor
     :cljs
     (let [panel (.-parentElement handle-node)
           content (case content-side
                     :after (.-nextElementSibling panel)
                     :before (.-previousElementSibling panel))
           panel-w (.-offsetWidth panel)
           content-w (if content (.-offsetWidth content) 0)]
       (cljs.core/max panel-w (- (+ panel-w content-w) content-floor)))))

#?(:clj
   (defn format-bytes [n]
     (cond
       (nil? n) "0 B"
       (< n 1024) (str n " B")
       (< n (* 1024 1024)) (format "%.1f KB" (/ (double n) 1024))
       :else (format "%.1f MB" (/ (double n) (* 1024 1024))))))

(defn default-topic-title
  "Return the current local date and time as yyyyMMdd-HHmm."
  []
  #?(:clj (.format (LocalDateTime/now) (DateTimeFormatter/ofPattern "yyyyMMdd-HHmm"))
     :cljs (let [now (js/Date.)
                 pad (fn [n] (if (< n 10) (str "0" n) (str n)))]
             (str (.getFullYear now)
                  (pad (inc (.getMonth now)))
                  (pad (.getDate now)) "-"
                  (pad (.getHours now))
                  (pad (.getMinutes now))))))

#?(:clj
   (defn format-timestamp [ts]
     (when ts
       (let [inst (.toInstant ts)
             ldt (LocalDateTime/ofInstant inst (ZoneId/systemDefault))]
         (.format ldt (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm"))))))

#?(:clj
   (defn format-date-short [ts]
     (when ts
       (let [inst (.toInstant ts)
             ldt (LocalDateTime/ofInstant inst (ZoneId/systemDefault))]
         (.format ldt (DateTimeFormatter/ofPattern "MMM d"))))))

#?(:cljs
   (defn restore-scroll-after-render!
     "Hold `node`'s scrollTop at `target` across an async, data-driven re-render
      (expand/collapse of a server-sited virtual list). A single rAF fires
      before the new rows arrive and the re-render resets scrollTop to 0, so
      re-apply across a short burst of frames until the position sticks. rAF
      runs before paint, so each painted frame keeps the anchored row in place."
     [node target]
     (when (and node target)
       (let [tries (atom 0)]
         (letfn [(step []
                   (set! (.-scrollTop node) target)
                   (when (< (swap! tries inc) 20)
                     (js/requestAnimationFrame step)))]
           (js/requestAnimationFrame step))))))
