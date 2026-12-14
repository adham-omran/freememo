(ns freememo.chapter-wizard-model
  "The pure part model of the Split into chapters wizard. No browser, no server.
   A wizard state is a map. Step 1 keeps its choice in :method and :starts.
   Step 2 keeps its edited parts in :custom, a vector of starts in page order.
   A start is {:id :from :title? :front? :included?}. A part ends before the
   next start. Pages before the first start form an unselected front matter
   part. See plans/pdf-chapter-split-wizard.md."
  (:require [clojure.string :as str]))

(def initial {:step 1 :method nil :starts ""})

(defn parse-pages
  "Page numbers in `text`, in 1..total, distinct and sorted."
  [text total]
  (->> (re-seq #"\d+" (or text "")) (map parse-long) (filter #(<= 1 % total)) distinct sort vec))

(defn base-starts
  "The starts that the step-1 choice makes, before any step-2 edit."
  [st total]
  (case (:method st)
    :pages (mapv (fn [p] {:from p}) (parse-pages (:starts st) total))
    []))

(defn materialize
  "Step-1 choice to starts. Pages before the first start become an unselected
   \"Front matter\" part. One start at page 1 makes one part, which the wizard
   treats as no split."
  [st total]
  (let [starts (base-starts st total)
        starts (if (and (seq starts) (> (:from (first starts)) 1))
                 (into [{:front? true :title "Front matter" :from 1}] starts)
                 starts)]
    (vec (map-indexed (fn [i s] (assoc s :id i :included? (not (:front? s)))) starts))))

(defn part-count
  "How many parts the step-1 choice makes. Next stays disabled below 2."
  [st total]
  (count (materialize st total)))

(defn- pad2 [k] (if (< k 10) (str "0" k) (str k)))

(defn default-name
  "\"<book>: pages A-B\" for a start by page, \"<book>: front matter\" for the
   front part. An outline start (a later ticket) is \"<book>: 01 <title>\"."
  [book {:keys [front? outline? title k from to]}]
  (cond
    front? (str book ": front matter")
    outline? (str book ": " (pad2 k) " " title)
    :else (str book ": pages " from "-" to)))

(defn rows
  "The parts of the edited state, each with :to, :i, :k and :name. An edited
   name wins over the default."
  [st {:keys [total title]}]
  (let [cs (vec (:custom st))]
    (loop [i 0 k 1 out []]
      (if (= i (count cs))
        out
        (let [r (nth cs i)
              nx (get cs (inc i))
              r (assoc r :to (if nx (dec (:from nx)) total) :i i :k (if (:front? r) 0 k))
              r (assoc r :name (or (:name r) (default-name title r)))]
          (recur (inc i) (if (:front? r) k (inc k)) (conj out r)))))))

(defn selected-rows [st book] (filterv :included? (rows st book)))

(defn set-field [st id k v]
  (update st :custom (fn [cs] (mapv #(if (= id (:id %)) (assoc % k v) %) cs))))

(defn toggle-break
  "Add a start at `page`, or remove the start there. The first part's start
   cannot be removed. A move is a remove and an add."
  [st page]
  (let [cs (vec (:custom st))]
    (if-let [i (first (keep-indexed #(when (= page (:from %2)) %1) cs))]
      (if (zero? i) st (assoc st :custom (into (subvec cs 0 i) (subvec cs (inc i)))))
      (assoc st :custom
        (vec (sort-by :from (conj cs {:id (str "cut" page) :from page :included? true})))))))

(defn choose
  "A new step-1 choice drops the step-2 edits."
  [st k v]
  (-> st (assoc k v) (dissoc :custom :selected :folded)))

(defn to-chapters
  "Leave step 1. Keep earlier edits when the reader comes back unchanged."
  [st total]
  (-> st (assoc :step 2) (update :custom #(or % (materialize st total)))))

(defn plural-pdfs [n] (str n (if (= 1 n) " PDF" " PDFs")))

(defn span [{:keys [from to]}] (if (= from to) (str from) (str from "–" to)))

(defn page-count-label [{:keys [from to]}]
  (let [n (inc (- to from))] (str n (if (= 1 n) " page" " pages"))))

(defn parts-line
  "The one line under step 1 that lists the parts."
  [st book]
  (let [parts (rows (assoc st :custom (materialize st (:total book))) book)]
    (when (>= (count parts) 2)
      (str (count parts) " parts: "
        (str/join ", " (map #(str (if (:front? %) "front matter" "pages") " " (span %)) parts))))))

(defn request-parts
  "The selected parts as the server wants them."
  [st book]
  (mapv #(select-keys % [:from :to :name]) (selected-rows st book)))

(defn work-on-original
  "The cards and extracts that stay on the original for the selected rows.
   `counts` is {page {:extracts n :cards m}}. Returns {:extracts :cards}."
  [counts rows]
  (let [pages (for [{:keys [from to]} rows, p (range from (inc to))] p)]
    {:extracts (reduce + (map #(get-in counts [% :extracts] 0) pages))
     :cards (reduce + (map #(get-in counts [% :cards] 0) pages))}))

(defn work-note
  "The Confirm note for `work`, or nil when there is none."
  [{:keys [extracts cards]}]
  (when (pos? (+ extracts cards))
    (str cards (if (= 1 cards) " card" " cards") " and " extracts
      (if (= 1 extracts) " extract" " extracts")
      " stay on the original PDF. Each new PDF links to them.")))
