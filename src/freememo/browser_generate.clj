(ns freememo.browser-generate
  "Generate cards from the app at `/app/`: a job of `freememo.browser-jobs`.

   POST /api/web/jobs/generate-cards takes `job`, `topic`, `kind` and `count`. It can take
   `reply` too, the id of an answer of the Assistant. The cards are then from the text of
   that answer (`assistant/reply-card-text`), and not from the text of the topic. It can take
   `passage`, the HTML of the text that the reader selected. The cards are then from that
   passage, and the text of the topic is its context, as in the Electric app. The rest of
   the settings are those that the account saved. The work is that of the toolbar of the
   Electric app (`freememo.content-toolbar-helpers`), so the credit gate, the queue and the
   Activity monitor are too."
  (:require [freememo.assistant :as assistant]
            [freememo.browser-jobs :as jobs]
            [freememo.content-toolbar-helpers :as helpers]
            [freememo.db :as db]
            [freememo.gen-settings :as gen-settings]
            [freememo.work-run :as run]))

(defn- failed [error]
  (jobs/failed error "Could not start card generation."))

(defn- done [result]
  {:state "done" :message (helpers/generation-summary result)})

(defn- item-of
  "The item of the generation: {:item}, or {:error}. `reply` is the id of an answer, or nil for the
   text of the topic. `passage` is the HTML of a part of that text, or nil for all of it."
  [user-id topic reply passage]
  (cond
    (or (nil? topic) (:topics/staged_delete_id topic))
    {:error "This topic is not on the server any more."}

    reply
    (let [{:keys [text error]} (assistant/reply-card-text user-id reply)]
      (if error {:error error} {:item (helpers/text-item user-id topic text)}))

    (and (nil? passage) (nil? (:topics/parent_id topic)) (= "pdf" (:topics/kind topic)))
    {:error "Generate cards from a page of this PDF."}

    :else
    (if-let [item (helpers/topic-item user-id topic passage)]
      {:item item}
      {:error helpers/nothing-to-generate-from})))

(defn- begin!
  "Queue the generation for `topic-id`. Post: nil, or the end of the job when it cannot start."
  [user-id topic-id reply passage settings hooks]
  (let [topic (when (db/owns-topic? user-id topic-id) (db/get-topic topic-id))
        {:keys [item error]} (item-of user-id topic reply passage)
        outcome (if error error (helpers/enqueue-card-gen! (merge item settings hooks)))]
    (when (not= :enqueued outcome) (failed outcome))))

(defn start-handler
  "POST /api/web/jobs/generate-cards"
  [request]
  (jobs/with-job request
    (fn [user-id id {:strs [topic kind count reply passage]}]
      (if-not (and (integer? topic) (integer? count) (or (nil? reply) (integer? reply))
                (or (nil? passage) (string? passage)))
        (jobs/bad-request)
        (let [attempt (run/start)]
          (jobs/start-run!
            {:user-id user-id :id id :kind "generate-cards" :attempt attempt
             :begin! #(begin! user-id topic reply (not-empty passage)
                        {:card-type (gen-settings/normalize :kind kind)
                         :card-count (gen-settings/normalize :count count)}
                        %)
             :cancel! #(helpers/cancel-run! user-id topic attempt)
             :asked? #(helpers/run-started? attempt)
             :done done :failed failed}))))))
