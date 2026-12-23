(ns freememo.client-reactor-failure-test
  "HTTP contracts for fatal browser reports."
  (:require
   [cheshire.core :as json]
   [clojure.test :refer [deftest is testing]]
   [freememo.client-failure-http :as client-failure-http]
   [taoensso.telemere :as tel]))

(defn- report-request [session-id overrides]
  {:session {:user-id 91}
   :headers {"user-agent" "test-browser"}
   :remote-addr "127.0.0.1"
   :params
   (merge
     {"session-id" session-id
      "termination" "failure"
      "message" "boom"
      "stack" "stack"
      "route" "/viewer/topic/89913"
      "client-version" "test-version"
      "chat-id" "17"
      "run-uuid" "run-17"
      "interactions" "[{\"kind\":\"assistant\",\"detail\":{\"action\":\"submit\"}}]"}
     overrides)})

(deftest fatal-report-requires-authentication
  (is (= 401 (:status (client-failure-http/handler
                        {:params {} :session {}})))))

(deftest fatal-report-is-bounded-and-deduplicated
  (testing "the first bounded report is accepted"
    (let [session-id (str (random-uuid))
          first-response (client-failure-http/handler
                           (report-request session-id {}))
          duplicate-response (client-failure-http/handler
                               (report-request session-id {}))]
      (is (= 202 (:status first-response)))
      (is (true? (:accepted (json/parse-string (:body first-response) true))))
      (is (false? (:accepted
                    (json/parse-string (:body duplicate-response) true))))))
  (testing "an oversized report is rejected"
    (is (= 413
          (:status
            (client-failure-http/handler
              (report-request (str (random-uuid))
                {"stack" (apply str (repeat 17000 "x"))})))))))

(defn- logged
  "The one log signal of a report with `overrides`, as [id message data]."
  [overrides]
  (let [{:keys [signals]} (tel/with-signals false true
                            (client-failure-http/handler (report-request (str (random-uuid)) overrides)))
        [signal & more] (filter #(= ::client-failure-http/client-reactor-failure (:id %)) signals)]
    (is (nil? more))
    [(force (:msg_ signal)) (:data signal)]))

(deftest the-log-says-which-app-stopped
  (let [[message data] (logged {})]
    (is (= "Electric client process failed" message))
    (is (= "" (:app data))))
  (let [[message data] (logged {"app" "browser" "termination" "no-start"
                                "message" "loadModule returned status -17 (TypeError)"
                                "client-version" "an-archive-hash"})]
    (is (= "The program of the browser app failed" message))
    (is (= {:user-id 91 :app "browser" :termination "no-start" :client-version "an-archive-hash"
            :message "loadModule returned status -17 (TypeError)"}
           (select-keys data [:user-id :app :termination :client-version :message])))))

(deftest recent-interactions-are-sanitized
  (is (= [{:kind "assistant" :detail {:action "submit"}}]
        (#'client-failure-http/sanitized-interactions
          "[{\"kind\":\"assistant\",\"detail\":{\"action\":\"submit\"}}]"))))
