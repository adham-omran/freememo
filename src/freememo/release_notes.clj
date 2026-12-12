(ns freememo.release-notes
  "The sections of CHANGELOG.md that FreeMemo can show in the app and email."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def ^:private broadcast-headings
  "Subsections that reach subscribers, in order. `Technical` is excluded by
   omission — this vector is the single enforcement point for that contract."
  ["For users" "Known issues"])

(defn parse-releases
  "Parse changelog markdown into release maps, newest-first.
   Post: vector of {:version <str> :body <str>}; `body` is the markdown
   between this `## ` heading and the next. Empty vector for nil/blank input."
  [changelog-md]
  (if (str/blank? changelog-md)
    []
    (->> (str/split changelog-md #"(?m)^## +")
      (drop 1) ; discard any preamble before the first `## ` heading
      (mapv (fn [chunk]
              (let [nl (str/index-of chunk "\n")
                    version (str/trim (if nl (subs chunk 0 nl) chunk))
                    body (if nl (subs chunk (inc nl)) "")]
                {:version version :body body}))))))

(defn- subsection
  "Markdown body under a `### <heading>` within a release body, trimmed, or
   nil when the heading is absent. Body runs to the next `### ` or end."
  [release-body heading]
  (let [pat (re-pattern (str "(?m)^### +"
                          (java.util.regex.Pattern/quote heading) "\\s*$"))]
    (when-let [m (re-find pat release-body)]
      (let [after (subs release-body (+ (str/index-of release-body m) (count m)))
            next-heading (re-find #"(?m)^\h*###(?:\h+|$)" after)
            block (if next-heading
                    (subs after 0 (str/index-of after next-heading))
                    after)]
        (str/trim block)))))

(defn release-broadcast-markdown
  "Subscriber-facing markdown for a release: `For users` + `Known issues`
   each under its own H3, concatenated; `Technical` excluded.
   Post: markdown string, or nil when neither subsection has content."
  [release]
  (let [parts (for [h broadcast-headings
                    :let [body (subsection (:body release) h)]
                    :when (seq body)]
                (str "### " h "\n\n" body))]
    (when (seq parts)
      (str/join "\n\n" parts))))

(def resource-name "freememo/release-notes.edn")

(defn- valid-id? [id]
  (when-let [[_ date] (re-matches #"v(\d{8})-[0-9a-f]{7,40}" id)]
    (try
      (java.time.LocalDate/parse date java.time.format.DateTimeFormatter/BASIC_ISO_DATE)
      (catch java.time.format.DateTimeParseException _ false))))

(defn public-entries
  "Keep the file order and only the sections for users. Each ID must identify one entry."
  [markdown]
  (let [releases (parse-releases markdown)
        ids (map :version releases)]
    (when-not (and (= (count ids) (count (re-seq #"(?m)^\h*##(?!#)" (or markdown ""))))
                   (every? valid-id? ids)
                   (= (count ids) (count (set ids))))
      (throw (ex-info "Check the release headings in CHANGELOG.md for invalid or duplicate IDs." {})))
    (into []
      (keep (fn [release]
              (when-let [body (release-broadcast-markdown release)]
                {:id (:version release) :markdown body})))
      releases)))

(defn entries
  "Read the jar resource in production. The development server reads the working tree."
  []
  (if-let [resource (io/resource resource-name)]
    (edn/read-string (slurp resource :encoding "UTF-8"))
    (let [file (io/file "CHANGELOG.md")]
      (if (.isFile file) (public-entries (slurp file :encoding "UTF-8")) []))))
