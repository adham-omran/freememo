(ns freememo.navigation
  "Navigation state constructors and schema.
   All navigation mutations should use these constructors to ensure
   consistent data shapes. No ad-hoc map construction."
  (:require [clojure.string :as str]))

(defn path->tab
  "The tab that a URL path names: its first segment as a keyword, or :home for
   the root. The same rule as Main's `active-tab`, which reads router5's route.
   Pre : path is a URL path such as \"/library/documents\", or nil.
   Post: a keyword."
  [path]
  (let [seg (first (remove empty? (str/split (str path) #"/")))]
    (if seg (keyword seg) :home)))

(defn route-id
  "The integer an item route's id segment names, or nil.
   router5 decodes each segment as EDN, so `/viewer/topic/abc` gives the symbol
   `abc`, `1.5` a double and a huge number a BigInt. Only an integer that fits
   a long parses; a route asks the database about nothing else
   (plans/do-not-resolve-what-does-not-exist.md D3).
   Pre : seg is a decoded route segment of any type, or nil.
   Post: a long, or nil."
  [seg]
  (some-> seg str parse-long))

(defn current-tab
  "The tab the browser shows now, read from the URL when it is called. Main's
   navigate! uses it, so that navigate! does not close over `active-tab` and
   stays one value. Client only; nil on the JVM."
  []
  #?(:cljs (path->tab (.-pathname js/location))
     :clj nil))

(def kept-tabs
  "The tabs whose page Main keeps mounted after the first visit, hidden while
   another tab shows. On the target tablet a Learn unmount cost 8.5 s and its
   mount 5 s on every switch
   (plans/low-end-tablet-performance/issues/14-electric-mount-cost.md)."
  #{:learn :library})

(defn keep-tab!
  "Remember `tab` in `!kept` when it is a kept tab, and return the kept set.
   Pre : !kept is an atom holding a set of tab keywords.
   Post: the set never shrinks, and holds only members of `kept-tabs`."
  [!kept tab]
  (if (contains? kept-tabs tab)
    (swap! !kept conj tab)
    @!kept))

;; Viewer nav types (stored in !viewer-nav atom in Main):
;; {:type :topic           :topic-id _ :origin _}
;; {:type :learn-session}
;; {:type :card            :card-id _}
;; {:type :subset-review   :root-id _ :root-name _}
;; Search nav type (tab :search):
;; {:type :search-query    :query "text"}
;; Help nav type (tab :help):
;; {:type :help            :slug "section-slug"}

;; Cross-topic page handoff: a PDF-page extract's "Go to page" button sets this
;; before navigating to the PDF root; the destination TopicPage consumes it once
;; (→ same-doc target-page channel) and clears it. defonce on BOTH peers (no
;; reader conditional) — it is e/watch'd in an e/defn body, so the var must
;; resolve on CLJS to avoid a frame-signal mismatch. Shape: {:root id :page n}.
(defonce !pending-page-jump (atom nil))

(defn nav-topic
  ([topic-id origin] (nav-topic topic-id origin nil))
  ([topic-id origin page]
   ;; page (optional): a PDF page number for the /viewer/topic/<id>/<page> URL
   ;; anchor. nil for every non-PDF nav — nav->route omits the segment then.
   {:type :topic :topic-id topic-id :origin origin :page page}))

(defn nav-walkthrough
  "/viewer/topic/<repo-id>/walkthrough/<id>: a commit-range walkthrough, a
   sub-route of its repository node (plans/commit-range-walkthrough.md
   §6.6.7.1)."
  [repo-id walkthrough-id]
  {:type :walkthrough :topic-id repo-id :walkthrough-id walkthrough-id})

(defn nav-card
  "/viewer/card/<id>: one card's Card Page, a Viewer sub-route
   (plans/supermemo-like-view-of-cards.md D3)."
  [card-id]
  {:type :card :card-id card-id})

(defn card-route
  "The router5 route of a card nav: viewer, card, then the id. Main's
   nav->route calls it, and ViewerContent reads the id back through
   `route-id`, so a word or a missing segment names no card."
  [nav]
  (list 'viewer 'card (:card-id nav)))

(defn viewer-page?
  "True for the Viewer sub-routes that mount the one topic page: a topic
   address and a card address
   (plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md, One Viewer
   branch). A switch between them changes values, not branches."
  [vtype]
  (contains? #{"topic" "card"} (some-> vtype str)))

(defn viewer-address
  "The parse of a Viewer route `route`, the segments after `viewer`:
   /viewer/topic/<id>[/<page>], /viewer/topic/<id>/walkthrough/<id> and
   /viewer/card/<id>. Every id goes through `route-id`, so a word or a
   missing segment reads as nil.
   Post: {:card? :topic-id :page :walkthrough-id :card-id}, or nil for any
         other sub-route. A card address names only its card (D12)."
  [route]
  (let [[vtype a b c] route]
    (case (some-> vtype str)
      "topic" (let [walkthrough-id (when (= "walkthrough" (str b)) (route-id c))]
                {:card? false :topic-id (route-id a)
                 :page (when-not walkthrough-id (route-id b))
                 :walkthrough-id walkthrough-id :card-id nil})
      "card" {:card? true :topic-id nil :page nil :walkthrough-id nil
              :card-id (route-id a)}
      nil)))

(defn answer-for?
  "True when `answer`, the latest card read ({:card-id :view}, or nil while
   it is pending), is the read of card `card-id`. Until then the Viewer and a
   session's card layer keep what they showed (D5 of
   plans/i-don-t-like-how-much-mounting-and-unmounting-happ.md)."
  [card-id answer]
  (and (some? answer) (= card-id (:card-id answer))))

(defn viewer-shown
  "What the Viewer's one topic page shows, after `shown` (this step's last
   result, or nil) at `address` (viewer-address), with `answer` the latest
   card read: nil while it is pending, else {:card-id :view}, :view nil for a
   card the reader may not open.

   A topic address shows {:topic-id :page} at once. A card address keeps
   `shown` (the topic body, or the previous card) until the answer for its
   own card arrives (D5), then shows {:topic-id :page :card-id :view}: the
   topic is the one the card's row sits under (D2, card-view's
   :under-topic-id). Its page is the one already shown when that topic is
   already shown, so a PDF keeps its page, else nil, so a cold load falls
   back to the last page. A card that reads nil, and a card address with no
   id, give {:not-found? true} (D17)."
  [shown address answer]
  (cond
    (not (:card? address))
    {:topic-id (:topic-id address) :page (:page address)}

    (nil? (:card-id address))
    {:not-found? true}

    (answer-for? (:card-id address) answer)
    (if-some [view (:view answer)]
      (let [topic-id (:under-topic-id view)]
        {:topic-id topic-id
         :page (when (= topic-id (:topic-id shown)) (:page shown))
         :card-id (:card-id address)
         :view view})
      {:not-found? true})

    :else shown))

(defn viewer-state
  "Which page the Viewer mounts for `shown` (viewer-shown): :not-found for a
   card that read nil and for a topic the reader may not open (`authorized?`
   not true), :pending while a cold card address waits for its card, and
   :ready for the topic page."
  [shown authorized?]
  (cond
    (:not-found? shown) :not-found
    (nil? shown) :pending
    (true? authorized?) :ready
    :else :not-found))

(defn viewer-title
  "The tab title's subject of a Viewer `address` (D16): the card on a card
   address, the walkthrough on its sub-route, else the topic."
  [address]
  (cond
    (:card? address) [:card (:card-id address)]
    (:walkthrough-id address) [:walkthrough (:walkthrough-id address)]
    :else [:topic (:topic-id address)]))

(defn latch!
  "Store `v` in `!a` when it differs. The Viewer keeps viewer-shown's last
   result this way. Returns nil."
  [!a v]
  (when (not= @!a v) (reset! !a v))
  nil)

(defn nav-learn-session []
  {:type :learn-session})

(defn nav-subset-review [root-id root-name]
  {:type :subset-review :root-id root-id :root-name root-name})

(defn nav-search-query [query]
  {:type :search-query :query query})

(defn nav-help
  "/help/<slug>: one Help section. Pre: `slug` is a section's `:slug`
   (freememo.help-content); an unknown one shows the whole page."
  [slug]
  {:type :help :slug slug})

(defn nav-comprehension [cycle-id]
  {:type :comprehension-cycle :cycle-id cycle-id})

(defn set-url-page!
  "Reflect the current PDF page in the address bar as /viewer/topic/<root>/<page>.
   replaceState — no history entry (page scrolls don't spam back/forward) and no
   popstate, so the router does not re-resolve or remount the viewer. The URL is
   the solid anchor: on reload the segment is parsed back into initial-page.
   Pre:  root-id and page are non-nil; caller is on the PDF root doc (kind pdf).
   Post: window pathname == /viewer/topic/<root>/<page>; no-op if already equal."
  [root-id page]
  #?(:cljs
     (when (and root-id page)
       (let [path (str "/viewer/topic/" root-id "/" page)
             cur  (.. js/window -location -pathname)]
         (when (not= path cur)
           (.replaceState js/window.history nil "" path))))
     :clj nil))
