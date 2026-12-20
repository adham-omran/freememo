(ns freememo.local-install-locale-test
  "Seam 1: the Local Install starts on a computer whose locale is not English.

   A Persian Windows made the JVM write a number as ۱۲۳. The schema setup sent
   those digits to PostgreSQL, and the launcher failed at every start
   (plans/jvm-locale-pin.md).

   Each case starts the real launcher JVM under one locale, with a new data
   directory, so PostgreSQL is new and the schema setup runs in full. fa-IR
   has its own digits. tr-TR has its own case rule (I and ı) and a decimal
   comma.

   Needs a client build. Needs no server: the default account points at a
   closed port."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.local-install-harness :as h]))

(defn- start-under
  "Post: a Local Install whose JVM started with `language` and `country` as
   its locale, as an operating system of that locale gives them."
  [language country]
  (h/start-local-install!
    {:env {"JAVA_TOOL_OPTIONS" (str "-Duser.language=" language " -Duser.country=" country)}}))

(defn- starts-and-serves
  "Start the Local Install under one locale, and check that it serves."
  [language country]
  (let [li (start-under language country)]
    (try
      (testing "the locale reached the JVM, so this case can fail"
        (is (str/includes? (h/log-text li) (str "-Duser.language=" language))))
      (testing "PostgreSQL started and the schema setup ended"
        (is (pos-int? (:pg-port li))))
      (testing "the app serves its page"
        (let [{:keys [cookie]} (h/sign-in! li)
              page (h/http (h/url li "/") {:cookie cookie})]
          (is (= 200 (:status page)))
          (is (str/includes? (:body page) "<title>FreeMemo Local"))))
      (testing "Quit ends the JVM cleanly"
        (is (contains? #{0 143} (h/stop! li))))
      (finally
        (when (h/alive? li) (h/kill! li))
        (h/delete-tree! (:data-dir li))))))

(deftest the-local-install-starts-under-a-persian-locale
  (starts-and-serves "fa" "IR"))

(deftest the-local-install-starts-under-a-turkish-locale
  (starts-and-serves "tr" "TR"))
