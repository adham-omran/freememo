(ns freememo.jvm-locale-test
  "The locale of the computer must not reach SQL, stored text or case changes.

   A Local Install crashed at every start on a Persian Windows: `format` wrote
   the sequence cap in Persian digits, and PostgreSQL refused the statement.
   See plans/jvm-locale-pin.md."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [freememo.jvm-locale :as jvm-locale]
            [freememo.sync-apply :as sync-apply]
            [freememo.sync-schema :as sync-schema])
  (:import [java.util Locale Locale$Category]))

(def ^:private persian (Locale/forLanguageTag "fa-IR"))
(def ^:private iraqi-arabic (Locale/forLanguageTag "ar-IQ"))
(def ^:private turkish (Locale/forLanguageTag "tr-TR"))
(def ^:private german (Locale/forLanguageTag "de-DE"))

(defn- under-locale
  "Call `f` with `locale` as the JVM default, then restore every category."
  [^Locale locale f]
  (let [base (Locale/getDefault)
        fmt (Locale/getDefault Locale$Category/FORMAT)
        display (Locale/getDefault Locale$Category/DISPLAY)]
    (Locale/setDefault locale)
    (try (f)
         (finally
           (Locale/setDefault base)
           (Locale/setDefault Locale$Category/FORMAT fmt)
           (Locale/setDefault Locale$Category/DISPLAY display)))))

(deftest the-fixture-locales-change-what-the-jvm-writes
  (testing "this JVM has the locale data, so the tests below can fail"
    (under-locale persian
      #(is (= "۱۰۹۹۵۱۱۶۲۷۷۷۵" (format "%d" 1099511627775))))
    (under-locale turkish
      #(is (= "tıtle" (str/lower-case "TITLE"))))))

(deftest sql-has-ascii-digits-under-any-locale
  (doseq [^Locale locale [persian iraqi-arabic]]
    (testing (.toLanguageTag locale)
      (under-locale locale
        (fn []
          (is (= "ALTER SEQUENCE topics_id_seq AS bigint MAXVALUE 1099511627775"
                (#'sync-schema/cap-sequence-sql "topics_id_seq")))
          (is (= "(t.usn < 1234567 OR EXCLUDED.mtime > t.mtime)"
                (#'sync-apply/incoming-wins-sql :server 1234567)))
          (is (= "(t.usn >= 1234567)"
                (#'sync-apply/concurrent-sql :server 1234567))))))))

(deftest the-pin-gives-one-locale-on-every-computer
  (doseq [^Locale locale [persian iraqi-arabic turkish german]]
    (testing (.toLanguageTag locale)
      (under-locale locale
        (fn []
          (jvm-locale/pin!)
          (is (= Locale/US (Locale/getDefault)))
          (is (= Locale/US (Locale/getDefault Locale$Category/FORMAT)))
          (is (= Locale/US (Locale/getDefault Locale$Category/DISPLAY)))
          (is (= "1099511627775 3.14 0042" (format "%d %.2f %04d" 1099511627775 3.14159 42)))
          (is (= "title" (str/lower-case "TITLE")))
          (is (= "ID" (str/upper-case "id"))))))))

;; ── Every entry point pins ─────────────────────────────────────────

(defn- main-files
  "Post: each source file that defines a JVM `-main`, as a path."
  []
  (->> (mapcat (comp file-seq io/file) ["src" "src-prod" "src-dev"])
       (filter #(re-find #"\.cljc?$" (.getName ^java.io.File %)))
       (filter #(str/includes? (slurp %) "(defn -main "))
       (map #(str/replace (.getPath ^java.io.File %) "\\" "/"))
       sort))

(defn- first-body-line
  "Post: the first line of the `-main` body in `text` that is code: the line
   after the `(defn -main [...]` line, with blank and comment lines left out."
  [text]
  (->> (str/split-lines (subs text (str/index-of text "(defn -main ")))
       rest
       (map str/trim)
       (remove #(or (str/blank? %) (str/starts-with? % ";")))
       first))

(deftest every-main-pins-the-locale-first
  (testing "the scan finds the entry points"
    (is (every? (set (main-files))
          ["src-prod/prod.cljc" "src-dev/dev.cljc" "src/freememo/local_install.clj"])))
  (doseq [path (main-files)]
    (testing path
      (is (str/starts-with? (str (first-body-line (slurp path))) "(jvm-locale/pin!)")
        "A new entry point starts with (jvm-locale/pin!). See freememo.jvm-locale."))))
