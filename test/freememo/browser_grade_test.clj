(ns freememo.browser-grade-test
  "The AI grade of a card for a browser, through the routes: who can ask, the credit
   gate, the grade, and each refusal. The model, the credits and the card are
   stand-ins, so this runs with no PostgreSQL."
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [freememo.api :as api]
            [freememo.credits :as credits]
            [freememo.db :as db]
            [freememo.kg-llm :as llm]
            [freememo.settings :as settings])
  (:import (java.io ByteArrayInputStream)))

(def ^:private uri "/api/web/card-grading")

(defn- call [user-id method & [body]]
  (let [response (api/api-routes
                   {:request-method method :uri uri
                    :session (when user-id {:user-id user-id})
                    :headers {"content-type" "application/json"}
                    :body (some-> body json/generate-string (.getBytes "UTF-8") ByteArrayInputStream.)})]
    [(:status response) (json/parse-string (:body response) true)]))

(defn- grade! [& [more]]
  (call 50 :post (merge {:card 11 :ord 2 :answer "the nucleus"} more)))

(defn- with-server
  "Run `work` on a server where `model` answers with a grade. `out?` empties the balance, and `off?` turns
   the grading off. `work` gets the atom with each charge and each write of a review."
  [{:keys [model off? out?] :or {model (constantly {:verdict "correct" :explanation "You named it."})}} work]
  (let [!done (atom [])]
    (with-redefs [settings/card-quiz-llm-grading? (constantly (not off?))
                  settings/get-openrouter-api-key (constantly "no-key")
                  settings/get-kg-model (constantly "gemini-3.8-flash")
                  credits/check-cost-billed-balance! (constantly (if out? {:ok false :error "Out of credits."} {:ok true}))
                  credits/record-cost-charge! (fn [user-id feature & _] (swap! !done conj [:charge user-id feature]))
                  db/apply-fsrs-review! (fn [& _] (swap! !done conj [:review]))
                  db/get-card-item (fn [user-id card-id ord]
                                     (when (= [50 11 2] [user-id card-id ord])
                                       {:card-id card-id :ord ord :kind "cloze" :prompt "<p>DNA is in [...]</p>" :answer "<b>the nucleus</b>"}))
                  llm/chat! (fn [_ _ payload & _] {:parsed (model (json/parse-string payload true)) :cost 0.001 :tokens []})]
      (work !done))))

(deftest a-grade-has-the-verdict-its-reason-and-the-rating-and-the-browser-writes-the-review
  (with-server {:model (fn [{:keys [prompt reference-answer answer]}]
                         {:verdict "Correct" :explanation (str prompt " / " reference-answer " / " answer)})}
    (fn [!done]
      (is (= [200 {:verdict "correct" :rating 3 :explanation "DNA is in [...] / the nucleus / the nucleus"
                   :reference "<b>the nucleus</b>"}] (grade!)))
      (is (= [[:charge 50 "cards.grade"]] (mapv #(update % 2 (fn [f] (subs (str f) 1))) @!done))))))

(deftest each-other-verdict-gives-the-rating-again
  (doseq [verdict ["partial" "incorrect"]]
    (with-server {:model (constantly {:verdict verdict :explanation "Not all of it."})}
      (fn [_] (is (= [verdict 1] ((juxt :verdict :rating) (second (grade!)))))))))

(deftest the-credit-gate-is-that-of-each-ai-action
  (with-server {:out? true}
    (fn [!done]
      (is (= [200 {:funded false}] (call 50 :get)))
      (let [[status answer] (grade!)]
        (is (= [200 "insufficient-credits"] [status (:reason answer)]))
        (is (re-find #"needs credits" (:error answer)))
        (is (not (contains? answer :verdict))))
      (is (= [] @!done))))
  (with-server {}
    (fn [_] (is (= [200 {:funded true}] (call 50 :get))))))

(deftest a-grade-that-cannot-be-says-why-and-charges-nothing
  (testing "the model fails"
    (with-server {:model (fn [_] (throw (ex-info "Provider down" {})))}
      (fn [!done]
        (is (= [200 {:error "Grading failed: Provider down." :reason nil}] (grade!)))
        (is (= [] @!done)))))
  (testing "the card is of another account, or its deletion is gone"
    (with-server {:model (fn [_] (throw (ex-info "The model must get no question" {})))}
      (fn [_]
        (doseq [more [{:card 12} {:ord 3}]]
          (is (= [200 {:error "This card is not on the server any more." :reason nil}] (grade! more)))))))
  (testing "the account has the AI grading off"
    (with-server {:off? true}
      (fn [!done]
        (is (= [200 {:error "AI grading is off in your settings." :reason nil}] (grade!)))
        (is (= [] @!done))))))

(deftest a-request-needs-an-account-a-card-and-an-answer
  (with-server {}
    (fn [_]
      (is (= 401 (first (call nil :get))))
      (is (= 401 (first (call nil :post {:card 11 :ord 2 :answer "x"}))))
      (doseq [more [{:card "11"} {:card nil} {:ord nil} {:answer nil} {:answer "  "}]]
        (is (= 400 (first (grade! more))) (pr-str more))))))
