(ns freememo.ai-proxy-test
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.ai-proxy :as proxy]
            [freememo.credits :as credits]
            [freememo.sync-server :as sync-server]))

(deftest desktop-transcription-models
  (with-redefs [sync-server/with-access (fn [request _ f] (f {:user-id 1} (:body request) nil))
                credits/check-cost-billed-balance! (constantly {:ok true})
                proxy/forward (fn [_ _ body] body)]
    (let [post (fn [path body]
                 (proxy/post-handler {:uri (str "/api/desktop/ai" path) :body body}))
          video {"response_format" "verbose_json" "timestamp_granularities" ["segment"]}]
      (testing "Both desktop versions request Large V3 with segment timestamps"
        (doseq [model ["openai/whisper-1" "openai/whisper-large-v3"]]
          (is (= {:model "openai/whisper-large-v3"
                  :response_format "verbose_json" :timestamp_granularities ["segment"]}
                (post "/audio/transcriptions" (assoc video "model" model))))))
      (testing "Audio topics keep GPT Transcribe"
        (is (= {:model "openai/gpt-transcribe"}
              (post "/audio/transcriptions" {"model" "openai/gpt-transcribe"}))))
      (testing "The proxy rejects Whisper-1 on other routes"
        (is (= 403 (:status (post "/chat/completions" {"model" "openai/whisper-1"}))))))))
