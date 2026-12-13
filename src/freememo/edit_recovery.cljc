(ns freememo.edit-recovery
  "Keep each Pending Edit on this browser until its own save succeeds.
   After an interruption the reader can compare and copy the text. Opening
   FreeMemo never replays a save against a newer version."
  (:require [clojure.string :as str]
            [hyperfiddle.electric3 :as e]
            [hyperfiddle.electric-dom3 :as dom]
            [freememo.card-page-save :as cards]
            [freememo.inline-error :as inline-error]
            [freememo.navigation :as nav]
            [freememo.rich-text-editor :as editor]))

(defn- prefix [user-id] (str "freememo.edits." user-id "."))
(defn- storage-key [user-id kind id]
  (str (prefix user-id) editor/client-id "." kind "." id))

(defn topic-copy [{:keys [html topic-id edit-id save-scope]}]
  (when (and topic-id edit-id (string? html))
    {:kind "topic" :id topic-id :edit-id edit-id :fields {:body html}
     :root (:source-root-id save-scope) :page (:requested-page save-scope)}))

(defn card-copy [{:keys [card-id edited edit]}]
  (when (seq edited)
    ;; A successful save can omit fields that failed validation.
    {:kind "card" :id card-id :fields edited
     :edit-id (when (every? (fn [[k v]] (= v (get (:fields edit) k))) edited)
                (:edit-id edit))}))

(defonce ^:private !writes (atom {}))
(defonce ^:private !failed (atom #{}))

(defn- save! [user-id {:keys [kind id edit-id] :as copy}]
  #?(:cljs
     (when copy
       (let [k (storage-key user-id kind id)]
         (swap! !writes assoc k edit-id)
         (try
           (.setItem js/localStorage k (js/JSON.stringify (clj->js copy)))
           (swap! !failed disj k)
           (catch :default _ (swap! !failed conj k)))))))

(defn- acknowledge! [k edit-id]
  #?(:cljs
     (when (and edit-id (= edit-id (get @!writes k)))
       (swap! !writes dissoc k)
       (swap! !failed disj k)
       (try (.removeItem js/localStorage k)
            (catch :default _ nil)))))

(defn- listen! [user-id]
  (add-watch editor/!dirty-html ::copy
    (fn [_ _ _ dirty]
      (when (= user-id (get-in dirty [:save-scope :user-id]))
        (save! user-id (topic-copy dirty)))))
  (add-watch editor/!saved-edit-id ::copy
    (fn [_ _ _ edit-id]
      (acknowledge! (storage-key user-id "topic" (:topic-id @editor/!dirty-html)) edit-id)))
  (add-watch cards/!cards ::copy
    (fn [_ _ previous current]
      (doseq [[id entry] current
              :when (not= (:edited entry) (get-in previous [id :edited]))]
        (save! user-id (card-copy entry)))))
  (add-watch cards/!saved-edit ::copy
    (fn [_ _ _ [id edit-id]]
      (acknowledge! (storage-key user-id "card" id) edit-id)))
  (fn []
    (doseq [a [editor/!dirty-html editor/!saved-edit-id cards/!cards cards/!saved-edit]]
      (remove-watch a ::copy))))

(defn- read-copy [k]
  #?(:cljs
     (let [copy (js->clj (js/JSON.parse (.getItem js/localStorage k)) :keywordize-keys true)]
       (when (and (pos-int? (:id copy)) (map? (:fields copy)))
         (assoc copy :key k)))))

(defn- previous-copies [user-id]
  #?(:cljs
     (try
       (into [] (keep (fn [i]
                        (let [k (.key js/localStorage i)]
                          (when (and (str/starts-with? k (prefix user-id))
                                     (not (contains? @!writes k)))
                            (try (read-copy k) (catch :default _ nil))))))
         (range (.-length js/localStorage)))
       (catch :default _ []))))

(defn- discard! [!copies !error {:keys [key] :as copy}]
  #?(:cljs
     (when (js/confirm "Delete this local copy? The saved version will not change.")
       (try
         (let [current (read-copy key)]
           (if (and current (not= copy current))
             (reset! !error "This copy changed in another tab. Reopen FreeMemo to review it.")
             (do
               (.removeItem js/localStorage key)
               (swap! !copies #(filterv (fn [c] (not= key (:key c))) %)))))
         (catch :default _
           (reset! !error "FreeMemo could not delete the local copy. Try again."))))))

(defn- display-text [value source?]
  #?(:cljs
     (let [s (if (vector? value) (str/join "\n" value) (str value))]
       (if source? s
         ;; A template is inert. No script, embedded image or link runs.
         (let [template (.createElement js/document "template")]
           (set! (.-innerHTML template) (str/replace s #"<br\s*/?>|</(?:p|li|div|h[1-6])>" "\n"))
           (.-textContent (.-content template)))))))

(e/defn EditRecovery [user-id navigate!]
  (e/client
    (e/on-unmount (e/snapshot (listen! user-id)))
    (when (seq (e/watch !failed))
      (dom/div (dom/props {:role "alert"})
        (dom/text "FreeMemo could not keep a local copy. Keep this tab open until the save finishes.")))
    (let [!copies (atom (e/snapshot (previous-copies user-id)))]
      (e/for [copy (e/diff-by :key (e/watch !copies))]
        (let [{:keys [kind id root page fields]} copy
              !error (atom nil)
              !source? (atom false)
              source? (e/watch !source?)]
          (dom/details
            (dom/props {:style {:padding "8px 16px" :max-height "40vh" :overflow "auto"
                                :background "var(--color-bg-subtle)" :flex-shrink "0"}})
            (dom/summary
              (dom/props {:style {:cursor "pointer"}})
              (dom/text (str "Review a local copy of " kind " " id)))
            (dom/p (dom/text "The last save did not finish or FreeMemo could not confirm it. Compare the text before you paste it."))
            (e/for [[field value] (e/diff-by first (vec fields))]
              (dom/label
                (dom/text (name field))
                (dom/textarea
                  (dom/props {:readOnly true :rows 4 :style {:width "100%"}
                              :value (display-text value source?)}))))
            (dom/button
              (dom/props {:class "btn btn-secondary"})
              (dom/text (if source? "Show text" "Show HTML"))
              (dom/On "click" (fn [_] (swap! !source? not)) nil))
            (dom/button
              (dom/props {:class "btn btn-primary"})
              (dom/text (str "Open " kind))
              (dom/On "click" (fn [_]
                                (navigate! :viewer
                                  (if (= "card" kind) (nav/nav-card id)
                                    (nav/nav-topic (or root id) :library (when root page))))) nil))
            (dom/button
              (dom/props {:class "btn btn-secondary"})
              (dom/text "Delete local copy")
              (dom/On "click" (fn [_] (discard! !copies !error copy)) nil))
            (inline-error/InlineError (e/watch !error))))))))
