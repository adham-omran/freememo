(ns freememo.browser-generate
  "Generate cards from the app at `/app/`: a job of `freememo.browser-jobs`.

   POST /api/web/jobs/generate-cards takes `job`, `topic`, `kind` and `count`. The rest of
   the settings are those that the account saved. The work is that of the toolbar of the
   Electric app (`freememo.content-toolbar-helpers`), so the credit gate, the queue and the
   Activity monitor are too."
  (:require [freememo.browser-jobs :as jobs]
            [freememo.content-toolbar-helpers :as helpers]
            [freememo.db :as db]
            [freememo.gen-settings :as gen-settings]
            [freememo.work-run :as run]))

(defn- failed [error]
  (jobs/failed error "Could not start card generation."))

(defn- done [result]
  {:state "done" :message (helpers/generation-summary result)})

(defn- begin!
  "Queue the generation for `topic-id`. Post: nil, or the end of the job when it cannot start."
  [user-id topic-id settings hooks]
  (let [topic (when (db/owns-topic? user-id topic-id) (db/get-topic topic-id))]
    (cond
      (or (nil? topic) (:topics/staged_delete_id topic))
      (failed "This topic is not on the server any more.")

      (and (nil? (:topics/parent_id topic)) (= "pdf" (:topics/kind topic)))
      (failed "Generate cards from a page of this PDF.")

      :else
      (if-let [item (helpers/topic-item user-id topic)]
        (let [outcome (helpers/enqueue-card-gen! (merge item settings hooks))]
          (when (not= :enqueued outcome) (failed outcome)))
        (failed helpers/nothing-to-generate-from)))))

(defn start-handler
  "POST /api/web/jobs/generate-cards"
  [request]
  (jobs/with-job request
    (fn [user-id id {:strs [topic kind count]}]
      (if-not (and (integer? topic) (integer? count))
        (jobs/bad-request)
        (let [attempt (run/start)]
          (jobs/start-run!
            {:user-id user-id :id id :kind "generate-cards" :attempt attempt
             :begin! #(begin! user-id topic
                        {:card-type (gen-settings/normalize :kind kind)
                         :card-count (gen-settings/normalize :count count)}
                        %)
             :cancel! #(helpers/cancel-run! user-id topic attempt)
             :asked? #(helpers/run-started? attempt)
             :done done :failed failed}))))))
