(ns freememo.upload-media-handler-test
  "How `/api/upload-media` refuses an upload, with no database
   (plans/assistant-enable-attaching-images.md D16): a full storage quota is
   its own refusal, with a code the composer can name."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [freememo.api :as api]
            [freememo.db :as db]
            [freememo.quota :as quota])
  (:import [java.io File]))

(defn- upload [user-id]
  (let [file (File/createTempFile "freememo-upload-media-" ".png")]
    (with-open [out (io/output-stream file)] (.write out (byte-array [1 2 3])))
    (try
      (api/upload-media-handler
        {:session {:user-id user-id}
         :params {"file" {:tempfile file :filename "a.png" :content-type "image/png"}}})
      (finally (.delete file)))))

(deftest a-full-storage-quota-is-refused-as-over-quota
  (with-redefs [api/upload-byte-cap (constantly nil)
                db/upsert-media! (fn [_] (throw (quota/quota-error :over-quota
                                                  {:used 10 :limit 10 :incoming 3})))]
    (let [response (upload 7)
          body (json/parse-string (:body response) true)]
      (is (= 507 (:status response)))
      (is (= "over-quota" (:code body)))
      (is (false? (:success body))))))

(deftest a-stored-image-answers-its-id
  (with-redefs [api/upload-byte-cap (constantly nil)
                db/upsert-media! (constantly 41)]
    (let [response (upload 7)]
      (is (= 200 (:status response)))
      (is (= 41 (:id (json/parse-string (:body response) true)))))))
