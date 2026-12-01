(ns freememo.scroll
  "App-local virtual-scroll primitive, vendored from hyperfiddle.electric-scroll0.

   Stateless Tape windowing with three deltas from upstream:

   1. `:reset-key` — scrollTop resets to 0 only when the caller's key changes
      (search / sort / navigate), NOT on every `record-count` change. Absent
      `:reset-key`, matches upstream (resets on count).

   2. D′ — `scroll-state` drops the upstream 16 ms throttle; the observer already
      coalesces to one emit per animation frame.

   3. Offset is a pure per-frame function of scrollTop (no cross-frame state), so
      it survives Electric frame re-mounts (WS reconnect / hot reload).

   The window is ALWAYS the viewport — this primitive has no row cap, on purpose.
   A cap here mounts fewer rows than the viewport shows, which paints a blank band
   under the last row. A caller that wants fewer mounted rows caps its scroll
   CONTAINER instead, and the window follows. See
   `plans/library-scroll-window-cap.md`.

   Flicker-free rendering depends on CSS companions in index.css. Always:
   `overflow-anchor: none` on `.tape-scroll` (browser scroll-anchoring otherwise
   fights the row repositioning into a ±row oscillation). Positioning is PER ROW
   (C1c) for EVERY `.tape-scroll` table — all Scroll-window callers, vendored and
   jar alike, since the positioning lives in the shared CSS, not here: each row
   sets `--order` (0-based) and gets its own `transform: translateY(var(--order) *
   var(--row-height))`; the table sets `height: calc(var(--count) *
   var(--row-height))` for the scroll range and columns via `var(--grid-cols)`.
   Row position and content live on the same element → one Electric commit → no
   skew. The older container-level `--offset` transform put position and content
   on different elements; they committed a frame apart and snapped one row at
   each boundary.

   `Tape` / `IndexRing` are unchanged and still referred from electric-scroll0."
  (:require [clojure.math :as math]
            [hyperfiddle.electric3 :as e]
            [hyperfiddle.electric-dom3 :as dom]
            [missionary.core :as m]))

(defn- clamp [x lo hi] (min (max x lo) hi))

#?(:cljs
   (defn scroll-state
     "Continuous flow of [scrollTop scrollHeight clientHeight scrollLeft scrollWidth
      clientWidth] for `scrollable`, sampled once per animation frame.

      Reads are deferred into a single rAF (never synchronously in the scroll/resize
      handler — a sync scrollTop read can force an expensive layout pass with sticky
      children or iOS Safari grid containers). The upstream 16 ms throttle is dropped
      (D′); the observer already coalesces to one emit per frame."
     [scrollable]
     (->> (m/observe
            (fn [!]
              (let [!state (object-array [(.-scrollTop scrollable)
                                          (.-scrollHeight scrollable)
                                          (.-clientHeight scrollable)
                                          (.-scrollLeft scrollable)
                                          (.-scrollWidth scrollable)
                                          (.-clientWidth scrollable)])
                    in-raf? (atom false)
                    ;; One rAF serves both the resize and the scroll handler, so
                    ;; it reads the scroll position itself. When it ran a callback
                    ;; that only one handler gave, a scroll that came while a
                    ;; resize rAF was pending was dropped: the hierarchy panel
                    ;; scrolled to its open topic at mount and kept the rows of
                    ;; the top. See plans/hierarchy-click-scrolls-up.md.
                    emit (fn [!]
                           (doto !state
                             (aset 0 (.-scrollTop scrollable))
                             (aset 3 (.-scrollLeft scrollable)))
                           (! (into [] (array-seq !state))))
                    schedule (fn []
                               (when (compare-and-set! in-raf? false true)
                                 (.requestAnimationFrame js/window
                                   (fn [_]
                                     (reset! in-raf? false)
                                     (emit !)))))
                    sizes (js/ResizeObserver. ; fires after layout flush
                            (fn [entries _]
                              (let [r (.-contentRect (aget entries 0))]
                                (doto !state
                                  (aset 5 (.-width r))
                                  (aset 2 (.-height r))))
                              (schedule)))
                    ;; Do not read scrollTop synchronously — layout pass risk.
                    on-scroll (fn [_] (schedule))]
                (.observe sizes scrollable)
                (.addEventListener scrollable "scroll" on-scroll #js{:passive true})
                (emit !)
                #(do (.disconnect sizes)
                     (.removeEventListener scrollable "scroll" on-scroll)))))
       (m/relieve {})))) ; discrete → continuous for e/input; keeps latest

#?(:cljs
   (defn compute-overquery [overquery-factor record-count offset limit]
     (let [q-limit (int (math/ceil (* limit overquery-factor))) ; ceil — limit is an item count, must be integer
           occluded (clamp (- q-limit limit) 0 record-count)
           q-offset (clamp (- offset (math/floor (/ occluded overquery-factor)))
                      0 (max 0 (- record-count q-limit)))] ; offset + limit ≤ record-count — no out-of-grid indices at far end
       [q-offset q-limit])))

#?(:cljs
   (defn compute-scroll-window
     "Stateless window for one axis: floor(scrollTop / row-height) → offset, plus the
      overquery buffer. Pure per-frame function of scrollTop (no cross-frame state)."
     [row-height record-count clientHeight scrollTop overquery-factor]
     (let [limit  (int (math/ceil (/ clientHeight (max row-height 1)))) ; visible row count (page-size)
           offset (int (/ (clamp scrollTop 0 (* record-count row-height)) ; clamp — no overscroll past the end
                         (max row-height 1)))]
       (compute-overquery overquery-factor record-count offset limit))))

(e/defn Scroll-window ; returns [offsetV, limitV, offsetH, limitH]
  [row-height record-count node
   #_& {:keys [column-width column-record-count overquery-factor reset-key]
        :or {column-width row-height
             overquery-factor 1}}]
  (e/client
    ;; Reset to top when the caller's reset-key changes (search / sort / navigate).
    ;; Falls back to record-count so callers that don't distinguish in-place row
    ;; growth from navigation keep the upstream behaviour.
    ((fn [_] (set! (.-scrollTop dom/node) 0)) (if (some? reset-key) reset-key record-count))
    (let [[scrollTop _ clientHeight scrollLeft _ clientWidth] (e/input (scroll-state node))]
      (concat
        (compute-scroll-window row-height record-count clientHeight scrollTop overquery-factor)
        ;; Horizontal axis may window a different item set (transposed tables);
        ;; column-record-count lets the caller specify it independently.
        (compute-scroll-window column-width (or column-record-count record-count) clientWidth scrollLeft (max 1 overquery-factor))))))
