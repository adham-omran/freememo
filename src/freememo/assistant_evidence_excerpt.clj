(ns freememo.assistant-evidence-excerpt
  "Build bounded, retained evidence blocks from stored document HTML."
  (:require
   [clojure.string :as str]
   [freememo.html-cleaner :as cleaner]
   [freememo.text :as text])
  (:import
   [org.jsoup Jsoup]
   [org.jsoup.nodes Element Node TextNode]))

(def max-visible-chars
  "Maximum visible characters in one retained evidence block."
  1000)

(def ^:private evidence-block-tags
  #{"address" "blockquote" "dl" "figure" "h1" "h2" "h3" "h4" "h5" "h6"
    "hr" "ol" "p" "pre" "table" "ul"})

(def ^:private heading-tags
  #{"h1" "h2" "h3" "h4" "h5" "h6"})

(defn- compact-output! [doc]
  (.prettyPrint (.outputSettings doc) false)
  doc)

(defn- code-block-container? [^Element element]
  (.hasClass element "ql-code-block-container"))

(defn- evidence-block? [^Element element]
  (or (contains? evidence-block-tags (.normalName element))
    (code-block-container? element)))

(defn- image? [^Node node]
  (and (instance? Element node) (= "img" (.normalName ^Element node))))

(defn- semantic-nodes [^Node node]
  (cond
    (instance? TextNode node)
    (when-not (str/blank? (.getWholeText ^TextNode node)) [node])

    (instance? Element node)
    (let [element ^Element node]
      (if (or (evidence-block? element) (image? element))
        [element]
        (mapcat semantic-nodes (.childNodes element))))

    :else
    (mapcat semantic-nodes (.childNodes node))))

(defn- strip-leading-newlines [value]
  (str/replace value #"\A\n+" ""))

(defn- text-parts
  "Split text into parts of at most max-visible-chars.
   Pre : `value` is a string or nil.
   Post: no part is blank or longer than max-visible-chars. A cut falls on the
         last line break in the back half of the window, else on the last space
         there, else at the limit. A part after a line-break cut keeps its first
         line's indentation, so a split code block stays indented."
  [value]
  (loop [remaining (str/trimr (strip-leading-newlines (or value "")))
         parts []]
    (if (<= (count remaining) max-visible-chars)
      (cond-> parts (not (str/blank? remaining)) (conj remaining))
      (let [window (subs remaining 0 max-visible-chars)
            half (quot max-visible-chars 2)
            last-break (.lastIndexOf window "\n")
            last-space (.lastIndexOf window " ")
            [cut tail] (cond
                         (>= last-break half)
                         [last-break (strip-leading-newlines (subs remaining (inc last-break)))]
                         (>= last-space half)
                         [last-space (str/triml (subs remaining last-space))]
                         :else
                         [max-visible-chars (strip-leading-newlines (subs remaining max-visible-chars))])
            part (str/trimr (subs remaining 0 cut))]
        (recur tail (cond-> parts (not (str/blank? part)) (conj part)))))))

(defn- long-element-html [^Element element part]
  (let [tag (.normalName element)
        wrapper (if (or (= "pre" tag) (code-block-container? element)) "pre" "p")]
    (cleaner/clean-html-fragment
      (str "<" wrapper ">" (text/escape-html part) "</" wrapper ">"))))

(defn- element-text-blocks
  "The text blocks of `element`, which holds no image: none when its visible
   text is blank, one when it fits in max-visible-chars, else one per part."
  [^Element element]
  (let [outer-html (.outerHtml element)
        visible (text/html->text-with-line-breaks outer-html)
        safe-html (cleaner/clean-html-fragment outer-html)]
    (cond
      (str/blank? visible) []
      (<= (count visible) max-visible-chars)
      [{:text visible :html safe-html}]
      :else
      (mapv (fn [part]
              {:text part :html (long-element-html element part)})
        (text-parts visible)))))

(defn- image-block
  "The block of one Body Image `img`. `:alt` is its decoded alt text or nil,
   and `:text`, the text a caller shows for it, is the alt text or \"image\"."
  [^Element img]
  (let [alt (some-> (.attr img "alt") (str/replace #"\s+" " ") str/trim not-empty)]
    {:image? true
     :src (not-empty (.attr img "src"))
     :alt alt
     :text (or alt "image")
     :html (cleaner/clean-html-fragment (.outerHtml img))}))

(defn- cut-siblings!
  "Remove from `node`'s tree, up to `root`, `node` itself and, at each level,
   the siblings that `siblings` picks: (siblings index children), `index` the
   node's place among `children`."
  [^Node node ^Node root siblings]
  (loop [^Node current node]
    (when-not (identical? current root)
      (let [parent (.parent current)]
        (doseq [^Node sibling (vec (siblings (.siblingIndex current) (.childNodes parent)))]
          (.remove sibling))
        (recur parent))))
  (.remove node))

(defn- cut-before!
  "Remove from `node`'s tree everything before `node` in document order, up
   to `root`, and `node` itself."
  [node root]
  (cut-siblings! node root take))

(defn- cut-after!
  "Remove from `node`'s tree everything after `node` in document order, up to
   `root`, and `node` itself."
  [node root]
  (cut-siblings! node root (fn [index children] (drop (inc index) children))))

(defn- segment
  "A copy of `element` that keeps only what lies between its image number
   `from` and its image number `to` (both excluded, nil for the element's
   start or end)."
  [^Element element from to]
  (let [copy (.clone element)
        images (vec (.select copy "img"))]
    (when to (cut-after! (nth images to) copy))
    (when from (cut-before! (nth images from) copy))
    copy))

(defn- element-blocks
  "The blocks of `element` in document order. An element that holds images
   splits into the text before each image, the image, and the text after it,
   so a `figure` gives its image, then its caption."
  [^Element element]
  (if (image? element)
    [(image-block element)]
    (let [images (vec (.select element "img"))]
      (if (empty? images)
        (element-text-blocks element)
        (into []
          (mapcat (fn [i]
                    (cond-> (element-text-blocks
                              (segment element (when (pos? i) (dec i))
                                (when (< i (count images)) i)))
                      (< i (count images)) (conj (image-block (nth images i))))))
          (range (inc (count images))))))))

(defn- node-blocks [^Node node]
  (cond
    (instance? TextNode node)
    (mapv (fn [part] {:text part :html nil})
      (text-parts (str/trim (.getWholeText ^TextNode node))))

    (instance? Element node)
    (element-blocks node)

    :else []))

(defn- short-label [value]
  (let [value (some-> value (str/replace #"\s+" " ") str/trim not-empty)]
    (when value
      (if (> (count value) 64)
        (str (subs value 0 63) "…")
        value))))

(defn evidence-blocks
  "Split stored HTML into retained source blocks.

   Each block has plain text, optional safe HTML, a section label, and an anchor.
   The HTML ends at an element boundary and has at most max-visible-chars of text.
   A text block carries `:block-index`, its number among the text blocks.

   Each `img` is a block of its own, a Body Image, in document order between
   the text around it (`element-blocks`). It carries `:image? true`, `:src`,
   `:alt` (decoded, or nil), `:text` (the alt text, else \"image\"), the cleaned
   `img` as `:html`, and `:image-index`, its number among the images. A caller
   that sends text only drops it (`text-blocks`).
   plans/fix-images-uploaded-being-omitted-from-the-context.md D1.
   `:text` keeps the source's line breaks and code indentation, with entities
   decoded (`text/html->text-with-line-breaks`). The assistant sends it to the
   model, so it must never carry markup or entities."
  [html]
  (let [doc (compact-output! (Jsoup/parseBodyFragment
                               (or (cleaner/clean-html html) "")))
        nodes (vec (semantic-nodes (.body doc)))]
    (loop [[node & remaining] nodes
           section nil
           anchor nil
           block-index 1
           image-index 1
           result []]
      (if-not node
        result
        (let [heading? (and (instance? Element node)
                         (contains? heading-tags (.normalName ^Element node)))
              next-section (if heading?
                             (or (short-label (.text ^Element node)) section)
                             section)
              next-anchor (if (and heading? (.hasAttr ^Element node "id"))
                            (.attr ^Element node "id")
                            anchor)
              blocks (node-blocks node)
              {:keys [indexed texts images]}
              (reduce (fn [acc block]
                        (let [block (assoc block
                                      :anchor next-anchor
                                      :section-title next-section)]
                          (if (:image? block)
                            (-> acc
                              (update :indexed conj
                                (assoc block :image-index (+ image-index (:images acc))))
                              (update :images inc))
                            (-> acc
                              (update :indexed conj
                                (assoc block :block-index (+ block-index (:texts acc))))
                              (update :texts inc)))))
                {:indexed [] :texts 0 :images 0}
                blocks)]
          (recur remaining next-section next-anchor (+ block-index texts)
            (+ image-index images) (into result indexed)))))))

(defn text-blocks
  "The text blocks of `blocks`, for a caller that sends text only: a repo
   file's own source and the walkthrough's document evidence (D3)."
  [blocks]
  (into [] (remove :image?) blocks))
