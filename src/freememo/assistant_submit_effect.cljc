(ns freememo.assistant-submit-effect
  "Submission effect for one assistant message."
  (:require
   [hyperfiddle.electric3 :as e]
   [clojure.string :as str]
   [freememo.assistant-annotations :as annotations]
   [freememo.assistant-attachments :as attachments]
   [freememo.assistant-answer-selection :as answer-selection]
   [freememo.assistant-composer :as composer]
   [freememo.assistant-diagnostics :as diagnostics]
   [freememo.assistant-slash :as slash]
   [freememo.interaction-trail :as trail]
   #?(:clj [freememo.assistant :as assistant])))

(defn- echo-text
  "What the optimistic echo of a send shows: the text the server will store.
   nil for `/compact`, which stores no turn. A `/fork` stores its question
   (plans/assistant-chat-forks.md §4.3.2)."
  [text wire-annotations question-pins? pin-id]
  (let [command (when-not (or (seq wire-annotations) question-pins? pin-id)
                  (slash/parse text))]
    (cond
      question-pins? "Asking about my open pins…"
      pin-id "Asking about my pinned passage…"
      (seq wire-annotations) (annotations/user-message wire-annotations text)
      (= :compact (:command command)) nil
      (= :fork (:command command)) (:question command)
      :else text)))

(e/defn SubmitEffect
  "Send one composer submit and settle the panel.
   Post: on success the panel shows the chat the server names, which is the
   new fork for a fork, and a pending fork the send consumed is cleared. On an
   error the draft, references, annotations and Attached Images come back
   (plans/assistant-enable-attaching-images.md D16)."
  [{:keys [submit refs annotation-state user-id root-topic-id page-topic-id]}
   token !draft !refs !echo !active !error !annotations !pending-fork !attachments]
  (e/client
    ;; Here, not in AssistantPanel, which sits at the 64KB bytecode limit.
    (attachments/ObjectUrlRelease (e/watch !attachments) (e/watch !echo))
    (when token
      (let [{:keys [id text chat mode web-search? question-pins? pin-id fork] ref-ids :refs
             wire-annotations :annotations image-ids :images sent-images :attachments} submit
            image-ids (vec image-ids)
            sent-images (vec sent-images)
            refs-snapshot (e/snapshot refs)
            annotation-snapshot (e/snapshot annotation-state)
            annotated? (boolean (seq wire-annotations))
            ;; An Ask over pins carries no text: the server builds the turn
            ;; from the open pins (plans/anchored-questions.md §6.2.5.1), or
            ;; from the one pin (plans/document-question-pins.md §4.4). Either
            ;; leaves the composer as it is.
            question-pins? (or (boolean question-pins?) (some? pin-id))
            echo (echo-text text wire-annotations question-pins? pin-id)
            compact? (and (nil? echo) (not question-pins?))]
        (if (and (str/blank? text) (not annotated?) (not question-pins?)
              (empty? image-ids))
          (token)
          (case
            (trail/record! :assistant
              {:action (if compact? :compact :submit)
               :client-id id :chat-id chat :topic-id root-topic-id
               :page-topic-id page-topic-id :reference-count (count ref-ids)
               :annotation-count (count wire-annotations)
               :image-count (count image-ids)
               :question-pins? question-pins?})
            (do
              (when-not question-pins?
                (composer/replace-composer-draft! !draft "")
                (reset! !refs [])
                (reset! !annotations answer-selection/empty-annotations))
              ;; The echo is the text the server stores, so the row that
              ;; retires it shows the same words. It shows the sent images
              ;; from their local URLs, so it is set before the strip clears:
              ;; no URL is ever shown by neither.
              (reset! !echo (when echo {:id id :text echo
                                        :images (attachments/echo-images sent-images)}))
              (when (seq sent-images)
                (swap! !attachments
                  (fn [items] (reduce attachments/remove-attachment items
                                (map :client-id sent-images)))))
              (let [result
                    (e/server
                      (e/Offload
                        #(cond
                           pin-id
                           (assistant/submit-pin-question!
                             user-id root-topic-id page-topic-id chat mode web-search? id pin-id)
                           question-pins?
                           (assistant/submit-question-pins!
                             user-id root-topic-id page-topic-id chat mode web-search? id)
                           :else
                           (assistant/submit-chat-input!
                             user-id root-topic-id page-topic-id chat mode web-search?
                             text ref-ids id wire-annotations fork image-ids))))]
                (case result
                  (case
                    (diagnostics/replace-state!
                      {:topic-id root-topic-id
                       :page-topic-id page-topic-id
                       :chat-id (:chat-id result)
                       :run-uuid (:run-uuid result)
                       :run-kind (some-> (:command result) name)
                       :run-status (if (:ok result) "queued" "rejected")
                       :render-phase (if (:ok result) "streaming" "terminal")})
                    (do
                      (reset! !active (:chat-id result))
                      (if (:ok result)
                        (do (reset! !error nil)
                            (when (= :fork (:command result))
                              (reset! !pending-fork nil)))
                        (do
                          (reset! !error (:error result))
                          (when-not question-pins?
                            (composer/replace-composer-draft! !draft text)
                            (reset! !refs refs-snapshot)
                            (reset! !annotations annotation-snapshot))
                          ;; Before the echo goes, so no URL is shown by neither.
                          (when (seq sent-images)
                            (swap! !attachments attachments/restore sent-images))
                          (reset! !echo nil)))
                      (token))))))))))))
