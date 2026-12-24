(ns freememo.browser-grade
  "Grade the typed answer to a card with AI, for the app at `/app/`.

   | Route                      | Takes                   | Answers                                         |
   |----------------------------|-------------------------|-------------------------------------------------|
   | GET  /api/web/card-grading |                         | {funded}: whether the credit gate is open now   |
   | POST /api/web/card-grading | `card`, `ord`, `answer` | {verdict, rating, explanation, reference}, or {error, reason} |

   Each route takes the token of the browser, or its web session. `reference` is the
   stored HTML of the answer that the model compared with. The browser can have an
   older one. `reason` is `insufficient-credits`, or null.

   THE BROWSER WRITES THE REVIEW, because it has the schedule. So this writes nothing
   but the charge, and a request whose reply got lost leaves no half of a review. The
   grade, its prompt, the credit gate and the charge are those of the Quiz of the
   Electric app (`kg-grade/grade-card`)."
  (:require [clojure.string :as str]
            [freememo.browser-jobs :refer [json-response]]
            [freememo.db :as db]
            [freememo.desktop-auth :as desktop-auth]
            [freememo.kg-grade :as grade]
            [freememo.settings :as settings]))

(defn- refused [error & [reason]]
  {:error error :reason reason})

(defn- graded
  "The answer about one card. Only a card that is here asks the model."
  [user-id card ord answer]
  (cond
    (not (settings/card-quiz-llm-grading? user-id)) (refused "AI grading is off in your settings.")
    (nil? (db/get-card-item user-id card ord)) (refused "This card is not on the server any more.")
    :else
    (let [{:keys [success verdict explanation reference-answer error error-type]} (grade/grade-card user-id card ord answer)]
      (if success
        {:verdict verdict :rating (grade/verdict->rating verdict) :explanation explanation
         :reference reference-answer}
        (refused error (some-> error-type name))))))

(defn grade-handler
  "POST /api/web/card-grading"
  [request]
  (let [{:keys [user-id]} (desktop-auth/requester request)
        {:strs [card ord answer]} (when user-id (desktop-auth/request-params request))]
    (cond
      (nil? user-id) (json-response 401 {:error "unauthorized"})
      (not (and (integer? card) (integer? ord) (string? answer) (not (str/blank? answer))))
      (json-response 400 {:error "bad-answer"})
      :else (json-response 200 (graded user-id card ord answer)))))

(defn funded-handler
  "GET /api/web/card-grading"
  [request]
  (if-let [{:keys [user-id]} (desktop-auth/requester request)]
    (json-response 200 {:funded (grade/ai-grading-available? user-id)})
    (json-response 401 {:error "unauthorized"})))
