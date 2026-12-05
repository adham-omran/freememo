(ns freememo.assistant-component-shape-test
  "Electric boundary contracts for the assistant panel."
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(defn- read-source-forms [path]
  (with-open [reader (java.io.PushbackReader. (io/reader path))]
    (binding [*read-eval* false]
      (loop [forms []]
        (let [form (read {:eof ::eof :read-cond :allow :features #{:clj}}
                     reader)]
          (if (= ::eof form)
            forms
            (recur (conj forms form))))))))

(defn- calls-to [forms component]
  (filter
    #(and (seq? %) (= component (first %)))
    (tree-seq coll? seq forms)))

(defn- opaque-map-entry? [[key value]]
  (or (= :token key)
      (and (keyword? key) (str/starts-with? (name key) "!"))
      (and (symbol? value) (str/starts-with? (name value) "!"))))

(deftest assistant-components-pass-opaque-state-positionally
  (let [forms (read-source-forms "src/freememo/assistant_panel.cljc")]
    (doseq [component '[submit-effect/SubmitEffect
                        transcript/AssistantTranscript
                        composer/AssistantComposer]]
      (testing (str component " does not serialize atoms or tokens inside a map")
        (let [calls (calls-to forms component)
              config (second (first calls))]
          (is (= 1 (count calls)))
          (is (map? config))
          (is (empty? (filter opaque-map-entry? config))))))))

(deftest transcript-diffs-at-the-server-source
  (let [source (slurp "src/freememo/assistant_transcript.cljc")]
    (is (re-find #"\(e/server\s+\(e/diff-by :transcript/key" source))
    (is (str/includes? source
          "(assistant/transcript-window-rows result projection active indices live-row)")
      "the view is diffed, so a row's shape and content cross in one frame")
    (is (not (str/includes? source
               "(e/server (assistant/transcript-message-view message))"))
      "a per-row server read makes the content a second, demand-driven transfer")))

(deftest document-mention-list-is-windowed-at-the-server-source
  (let [panel-source (slurp "src/freememo/assistant_panel.cljc")
        composer-source (slurp "src/freememo/assistant_composer.cljc")
        row-source (slurp "src/freememo/assistant_panel_rows.cljc")
        data-source (slurp "src/freememo/assistant_panel_data.cljc")]
    (is (str/includes? panel-source "(and at-open? (some? mention-query))"))
    (is (str/includes? panel-source "(m/sleep 200 mention-query)"))
    (is (str/includes? panel-source "(= mention-query (:query result))"))
    (is (str/includes? panel-source "(e/server (count reference-documents))"))
    (is (str/includes? composer-source
          "(rows/ReferenceMenu at-open? reference-documents reference-document-count"))
    (is (not (str/includes? composer-source
               "(when at-open?\n        (rows/ReferenceMenu"))
        "the virtual list stays mounted while Forms5 handles the input event")
    (is (str/includes? composer-source "close-reference-menu-after-input!"))
    (is (str/includes? panel-source ":at-open? at-open?"))
    (is (str/includes? row-source "[freememo.scroll :refer [Scroll-window]]"))
    (is (str/includes? row-source "assistant-panel__mention-menu--closed"))
    (is (str/includes? row-source "(e/server (nth reference-documents i nil))"))
    (is (str/includes? row-source ":reset-key mention-query"))
    (is (not (str/includes? row-source "(if (pos? reference-document-count)")))
    (is (not (str/includes? data-source "referenceable-docs")))))

(deftest rich-answer-is-an-unmanaged-leaf
  (let [source (slurp "src/freememo/assistant_message_content.cljc")]
    (is (str/includes? source "(math/set-html! node safe-html"))
    (is (str/includes? source "(let [node dom/node]")
      "the after-render callback closes over the element, not over dom/node")
    (is (not (str/includes? source "assistant-render-tree")))
    (is (not (str/includes? source "render-tree/RenderTree")))))

(deftest fatal-client-report-does-not-use-electric
  (let [source (slurp "src/freememo/client_boot.cljs")]
    (is (str/includes? source ".sendBeacon"))
    (is (str/includes? source ":keepalive true"))
    (is (str/includes? source "/api/client-reactor-failure"))))

(deftest stream-publication-uses-its-own-bounded-channel
  (let [assistant-source (slurp "src/freememo/assistant.clj")
        commands-source (slurp "src/freememo/commands.cljc")]
    (is (str/includes? assistant-source
          "(commands/bump-channels! user-id #{:assistant-stream})"))
    (is (str/includes? assistant-source "100000000"))
    (is (str/includes? commands-source ":assistant-stream"))))

(deftest transcript-rows-never-share-a-branch-with-the-empty-state
  (testing "the row loop is always mounted, in an element of its own"
    (let [source (slurp "src/freememo/assistant_transcript.cljc")]
      (is (re-find #"\(dom/props \{:class \"assistant-panel__rows assistant-panel__rows--windowed\"\}\)[\s\S]*\(e/for \[display-message" source))
      (is (< (str/index-of source "(e/for [display-message")
             (str/index-of source "(when (zero? message-count)"))
        "the row loop is a sibling that comes before the empty-state branch, never inside it")
      (is (str/includes? source "(when (zero? message-count)"))
      (is (not (str/includes? source "(if (zero? message-count)"))
        "a branch from the starters to every row at once is what detached the rows")
      (is (str/includes? (slurp "resources/public/freememo/index.css")
            ".assistant-panel__rows { display: contents; }")
        "the wrapper must not change the transcript's flex layout"))))

(defn- form-contains? [form pred]
  (boolean (some pred (tree-seq coll? seq form))))

(defn- call-of? [head]
  #(and (seq? %) (= head (first %))))

(deftest attachment-strip-sits-outside-the-text-fields-amb
  (let [forms (read-source-forms "src/freememo/assistant_composer.cljc")
        composer (first (filter #(and (seq? %) (= 'AssistantComposer (second %))) forms))
        ambs (filter (call-of? 'e/amb) (tree-seq coll? seq composer))]
    (is (some? composer))
    (is (= 1 (count ambs)) "the text field's e/amb is the composer's only one")
    (testing "the strip mounts in the composer, beside the chips"
      (is (form-contains? composer (call-of? 'attachments/AttachmentStrip))))
    (testing "conditional DOM inside the amb nulls the text field's props"
      (is (not (form-contains? (first ambs) (call-of? 'attachments/AttachmentStrip)))))
    (testing "the attach button sits beside Send, always mounted, and is not the footer's value"
      (let [footer (->> (tree-seq coll? seq (first ambs))
                     (filter #(and (seq? %) (= 'dom/div (first %))
                                (form-contains? % (call-of? 'attachments/AttachButton))))
                     last)]
        (is (some? footer))
        (is ((call-of? 'forms/Button!) (last footer)))))
    (testing "paste and drop listen on the whole composer, outside the amb (D9)"
      (is (form-contains? composer (call-of? 'attachments/PasteAndDrop)))
      (is (not (form-contains? (first ambs) (call-of? 'attachments/PasteAndDrop)))))))

(deftest side-question-panel-has-no-attach-control
  (let [source (slurp "src/freememo/assistant_side_question.cljc")]
    (is (not (str/includes? source "assistant-attachments")))
    (is (not (re-find #"(?i)attach" source)))))

(deftest transcript-images-come-with-the-row
  (let [entry (slurp "src/freememo/assistant_transcript_entry.cljc")]
    (is (str/includes? entry
          "(attachments/MessageImages (:assistant_messages/image_media_ids message))"))
    (is (not (str/includes? entry "e/server"))
      "no nested server read per row")))
