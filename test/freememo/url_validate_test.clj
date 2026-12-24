(ns freememo.url-validate-test
  "The guard before each fetch of an address that a person gave. No test asks the network."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.config :as config]
            [freememo.launch-env :as launch-env]
            [freememo.url-validate :as url]))

(deftest an-address-of-the-network-of-the-server-is-refused
  (doseq [address ["http://127.0.0.1:8224/page" "http://localhost/" "http://10.0.0.7/" "http://192.168.0.125/"
                   "http://169.254.169.254/latest/meta-data" "http://0.0.0.0/" "file:///etc/passwd" "not an address" nil]]
    (is (not (url/safe-url? address)) (str address)))
  (is (url/safe-url? "https://93.184.215.14/")))

(deftest only-the-origin-of-a-test-is-an-exception
  (let [origin "http://127.0.0.1:8224"
        env (fn [k] (when (= "IMPORT_TEST_ORIGIN" k) origin))]
    (with-redefs [launch-env/getenv env
                  config/credits-enabled? (constantly false)]
      (is (url/safe-url? (str origin "/page")))
      (testing "its host with another port, scheme or user is another origin"
        (doseq [address ["http://127.0.0.1:8225/page" "http://127.0.0.1/" "https://127.0.0.1:8224/" "http://localhost:8224/"
                         "http://127.0.0.1:8224@127.0.0.1:22/" "http://a@127.0.0.1:8224/"]]
          (is (not (url/safe-url? address)) address))))
    (testing "the official deployment has no exception"
      (with-redefs [launch-env/getenv env
                    config/credits-enabled? (constantly true)]
        (is (not (url/safe-url? (str origin "/page"))))))))
