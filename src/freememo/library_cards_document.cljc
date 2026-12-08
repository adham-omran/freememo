(ns freememo.library-cards-document
  "Library Cards filtered to one Source Document
   (plans/supermemo-like-view-of-cards.md D9, user story 55).

   The Viewer's palette command Open Library Cards for this document asks for
   the filter here and navigates to /library/cards. Library stays mounted
   behind other tabs (freememo.navigation/kept-tabs), so the view cannot read
   the request from the URL at mount: it watches `!request` instead, applies
   it to its own document atom, and spends it. From there the filter lives in
   the Library Cards URL as `doc=<id>`, like the other filters, so a reload
   keeps it.

   The filter narrows the reader's own cards (db/get-user-flashcards), so an
   id of another account's document shows no cards and names nothing."
  (:require
   [hyperfiddle.electric3 :as e]
   [hyperfiddle.electric-dom3 :as dom]
   [freememo.command-bus :as bus]
   [freememo.icons :as icons]
   [freememo.tooltip :as tooltip]))

;; ── URL value ───────────────────────────────────────────────────────

(defn param->doc-id
  "The document id a `doc` query value names, or nil. Total: a word, a decimal,
   a number that does not fit a long, zero or a negative reads as no filter."
  [s]
  (when-let [n (some-> s str parse-long)]
    (when (pos? n) n)))

(defn doc-id->param
  "The `doc` query value for `doc-id`; nil leaves the parameter out."
  [doc-id]
  (some-> doc-id str))

;; ── Query ───────────────────────────────────────────────────────────

(defn filter-cards-document
  "The display rows whose Source Document is `doc-id`; all rows when nil.
   A group's members share one document, so the representative decides."
  [cards doc-id]
  (if (nil? doc-id)
    cards
    (filterv #(= doc-id (:flashcards/root_topic_id %)) cards)))

(defn document-title
  "The title of the document the filtered rows belong to, or nil when no row
   does. Read from the reader's own rows, so it never names another account's
   document."
  [doc-rows]
  (some :root_title doc-rows))

(defn chip-label [title]
  (if title (str "Document: " title) "Document (no cards)"))

;; ── Request from the palette ────────────────────────────────────────

(defonce !request (atom nil)) ; {:doc-id id :request-id uuid} | nil

(defn request!
  "Ask Library Cards to show `doc-id`'s cards. Returns nil."
  [doc-id]
  (reset! !request {:doc-id doc-id :request-id (random-uuid)})
  nil)

(defn apply-request!
  "Set `!doc` from `request` and spend the request. A newer request that landed
   meanwhile stays for the next run. Returns the applied doc id."
  [!doc request]
  (when request
    (reset! !doc (:doc-id request))
    (compare-and-set! !request request nil)
    (:doc-id request)))

;; DocumentMainColumn publishes :cards-document-id, the open Source Document.
;; With no open document the preparer hides the command.
(bus/register-preparer! :open-document-cards
  (fn [ctx] (when-let [id (:cards-document-id ctx)] {:doc-id id})))

(bus/register-handler! :open-document-cards
  (fn [ctx {:keys [doc-id]}]
    (when-let [navigate! (:navigate! ctx)]
      (when doc-id
        (request! doc-id)
        (navigate! :library {:type :library-cards})))))

;; ── Electric ────────────────────────────────────────────────────────

(e/defn DocumentRequests
  "Applies a pending palette request to `!doc`. Returns the applied id or nil,
   so the caller binds and references it."
  [!doc]
  (e/client
    (let [request (e/watch !request)]
      (when request
        (apply-request! !doc request)))))

(e/defn DocumentFilterChip
  "The active document filter as a chip the reader can clear. Mounted only
   while the filter is on."
  [title !doc]
  (e/client
    (dom/button
      (dom/props {:class "filter-chip filter-chip-active cards-document-chip"
                  :type "button" :aria-pressed true})
      (tooltip/Tooltip! "Show the cards of every document")
      (dom/span (dom/text (chip-label title)))
      (icons/Icon :x :size 12)
      (dom/On "click" (fn [_] (reset! !doc nil)) nil))))
