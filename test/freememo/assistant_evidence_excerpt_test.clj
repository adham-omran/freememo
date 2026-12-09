(ns freememo.assistant-evidence-excerpt-test
  "Evidence excerpt contracts that do not need a database."
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [freememo.assistant-evidence-excerpt :as excerpt])
  (:import
   [org.jsoup Jsoup]))

(deftest html-is-split-at-semantic-blocks
  (let [blocks (excerpt/evidence-blocks
                 (str "<h2 id=\"intro\">Introduction</h2>"
                   "<p>First <strong>paragraph</strong>.</p>"
                   "<p>Second paragraph.</p>"))]
    (is (= ["Introduction" "First paragraph." "Second paragraph."]
          (mapv :text blocks)))
    (is (= ["intro" "intro" "intro"] (mapv :anchor blocks)))
    (is (= ["Introduction" "Introduction" "Introduction"]
          (mapv :section-title blocks)))
    (is (= [1 2 3] (mapv :block-index blocks)))
    (is (str/includes? (:html (second blocks)) "<strong>paragraph</strong>"))))

(deftest excerpts-are-valid-and-bounded
  (let [source (str "<p>" (str/join " " (repeat 700 "evidence")) "</p>")
        blocks (excerpt/evidence-blocks source)]
    (is (< 1 (count blocks)))
    (is (every? #(<= (count (:text %)) excerpt/max-visible-chars) blocks))
    (doseq [{:keys [html text]} blocks]
      (testing "each HTML excerpt is a complete fragment"
        (let [body (.body (Jsoup/parseBodyFragment html))]
          (is (= 1 (.childrenSize body)))
          (is (= text (.text body))))))))

(deftest unsafe-html-does-not-enter-a-retained-block
  (let [[block] (excerpt/evidence-blocks
                  "<p onclick=\"steal()\">Safe<script>steal()</script> text</p>")]
    (is (= "Safe text" (:text block)))
    (is (not (str/includes? (:html block) "onclick")))
    (is (not (str/includes? (:html block) "script")))))

(defn- quill-code-block [lines]
  (str "<div class=\"ql-code-block-container\">"
    (apply str (map #(str "<div class=\"ql-code-block\">" % "</div>") lines))
    "</div>"))

(deftest a-code-block-keeps-its-lines-and-decoded-text
  (let [[block] (excerpt/evidence-blocks
                  (quill-code-block ["(m/sp" "  (m/? (m/?&lt; flow)))"]))]
    (is (= "(m/sp\n  (m/? (m/?< flow)))" (:text block)))))

(deftest a-long-code-block-splits-between-lines
  (let [lines (mapv #(str "  (step-" % " ?&lt;)") (range 150))
        decoded (mapv #(str/replace % "&lt;" "<") lines)
        blocks (excerpt/evidence-blocks (quill-code-block lines))]
    (is (< 1 (count blocks)))
    (is (every? #(<= (count (:text %)) excerpt/max-visible-chars) blocks))
    (testing "the parts rejoin to the whole block, so every cut fell on a line break"
      (is (= (str/join "\n" decoded) (str/join "\n" (map :text blocks)))))
    (testing "each part starts with an indented line"
      (is (every? #(str/starts-with? (:text %) "  (step-") blocks)))
    (testing "each part's HTML is preformatted"
      (is (every? #(str/starts-with? (:html %) "<pre>") blocks)))))

;; ── Body Images (plans/fix-images-uploaded-being-omitted-from-the-context.md D1) ──

(defn- shape [blocks]
  (mapv #(if (:image? %) [:image (:text %)] [:text (:text %)]) blocks))

(deftest an-image-alone-is-one-image-block
  (let [[block :as blocks] (excerpt/evidence-blocks
                             "<p><img src=\"/api/media/42\" alt=\"Krebs cycle\"></p>")]
    (is (= 1 (count blocks)))
    (is (:image? block))
    (is (= "/api/media/42" (:src block)))
    (is (= "Krebs cycle" (:alt block)))
    (is (= "Krebs cycle" (:text block)))
    (is (= 1 (:image-index block)))
    (is (str/starts-with? (:html block) "<img"))
    (is (str/includes? (:html block) "/api/media/42"))))

(deftest an-image-with-no-alt-text-reads-image
  (let [[block] (excerpt/evidence-blocks "<img src=\"/api/media/7\">")]
    (is (:image? block))
    (is (nil? (:alt block)))
    (is (= "image" (:text block)))))

(deftest an-image-inside-a-paragraph-splits-it-in-order
  (let [blocks (excerpt/evidence-blocks
                 (str "<h2 id=\"fig\">Figure</h2>"
                   "<p>Before <strong>the</strong> image "
                   "<img src=\"/api/media/1\" alt=\"One\"> after it.</p>"
                   "<p>Next paragraph.</p>"))]
    (is (= [[:text "Figure"] [:text "Before the image"] [:image "One"]
            [:text "after it."] [:text "Next paragraph."]]
          (shape blocks)))
    (testing "an image takes the section and anchor of the text it sits in"
      (is (= ["fig" "Figure"] ((juxt :anchor :section-title) (nth blocks 2)))))
    (testing "text blocks and images are numbered apart"
      (is (= [1 2 3 4] (keep :block-index (remove :image? blocks))))
      (is (= [1] (keep :image-index (filter :image? blocks)))))
    (testing "each text part keeps its element and its markup"
      (is (str/starts-with? (:html (second blocks)) "<p>"))
      (is (str/includes? (:html (second blocks)) "<strong>the</strong>"))
      (is (not (str/includes? (:html (second blocks)) "img")))
      (is (not (str/includes? (:html (nth blocks 3)) "Before"))))))

(deftest a-figure-gives-its-image-then-its-caption
  (let [blocks (excerpt/evidence-blocks
                 (str "<figure><img src=\"https://example.com/a.png\" alt=\"Chart\">"
                   "<figcaption>Sales by year</figcaption></figure>"))]
    (is (= [[:image "Chart"] [:text "Sales by year"]] (shape blocks)))))

(deftest alt-text-entities-are-decoded-and-never-markup
  (let [[block] (excerpt/evidence-blocks
                  "<p><img src=\"/api/media/3\" alt=\"A &amp; B &lt;b&gt;\"></p>")]
    (is (= "A & B <b>" (:text block)))
    (is (= "A & B <b>" (:alt block)))
    (testing "the alt text stays inside the attribute, so the HTML is one img"
      (let [body (.body (Jsoup/parseBodyFragment (:html block)))]
        (is (= ["img"] (mapv #(.normalName %) (.children body))))
        (is (= "A & B <b>" (.attr (.child body 0) "alt")))))))

(deftest two-images-are-numbered-among-themselves
  (let [blocks (excerpt/evidence-blocks
                 "<p>Text.</p><p><img src=\"/a\" alt=\"A\"><img src=\"/b\" alt=\"B\"></p><p>More.</p>")]
    (is (= [[:text "Text."] [:image "A"] [:image "B"] [:text "More."]] (shape blocks)))
    (is (= [1 2] (keep :image-index blocks)))
    (is (= [1 2] (keep :block-index blocks)))))
