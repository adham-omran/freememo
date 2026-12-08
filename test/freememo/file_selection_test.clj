(ns freememo.file-selection-test
  "The selection rules that the video import and the Import Batch share: file
   identity, merge with duplicates and rejects reported, removal, and natural
   filename order. Pure and database-free."
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [freememo.file-selection :as sel]))

(defn- pdf? [nm] (str/ends-with? (str/lower-case nm) ".pdf"))

(deftest adding-merges-and-reports
  (let [a (sel/entry "a.pdf" 10 1)
        b (sel/entry "b.pdf" 20 2)]
    (testing "new files follow the staged ones, in pick order"
      (is (= {:accepted [a b] :rejected [] :duplicates []}
            (sel/add-to-selection pdf? [a] [b]))))

    (testing "a file with the same name, size and modified time is a duplicate"
      (is (= {:accepted [a] :rejected [] :duplicates ["a.pdf"]}
            (sel/add-to-selection pdf? [a] [(sel/entry "a.pdf" 10 1)]))))

    (testing "a duplicate inside one pick is caught too"
      (is (= {:accepted [a] :rejected [] :duplicates ["a.pdf"]}
            (sel/add-to-selection pdf? [] [a a]))))

    (testing "the same name with another size or time is another file"
      (is (= 3 (count (:accepted (sel/add-to-selection pdf? [a]
                                   [(sel/entry "a.pdf" 11 1) (sel/entry "a.pdf" 10 2)]))))))

    (testing "a name the predicate refuses is rejected, not added"
      (is (= {:accepted [a] :rejected ["notes.txt"] :duplicates []}
            (sel/add-to-selection pdf? [a] [(sel/entry "notes.txt" 5 3)]))))

    (testing "extra keys, such as the browser's File, ride along untouched"
      (let [with-file (assoc b :file :the-file)]
        (is (= [with-file] (:accepted (sel/add-to-selection pdf? [] [with-file]))))))))

(deftest removal-works-on-the-list
  (let [staged [:a :b :c]]
    (is (= [:b :c] (sel/remove-from-selection staged 0)) "first")
    (is (= [:a :c] (sel/remove-from-selection staged 1)) "middle")
    (is (= [:a :b] (sel/remove-from-selection staged 2)) "last")
    (is (= staged (sel/remove-from-selection staged 3)) "out of range is a no-op")
    (is (= staged (sel/remove-from-selection staged -1)))
    (is (= [] (sel/remove-from-selection [] 0)))))

(deftest natural-filename-order
  (let [sorted (fn [names] (vec (sort sel/natural-compare names)))]
    (testing "a number sorts by its value, so 2 comes before 10"
      (is (= ["Lecture 2.pdf" "Lecture 10.pdf"] (sorted ["Lecture 10.pdf" "Lecture 2.pdf"])))
      (is (= ["1.pdf" "2.pdf" "9.pdf" "10.pdf" "100.pdf"]
            (sorted ["100.pdf" "10.pdf" "9.pdf" "2.pdf" "1.pdf"])))
      (is (= ["ch1 part2.md" "ch1 part10.md" "ch2 part1.md"]
            (sorted ["ch2 part1.md" "ch1 part10.md" "ch1 part2.md"]))
        "each run of digits compares on its own"))

    (testing "case does not split a name from its neighbour, and the tie-break is stable"
      (is (= ["A.pdf" "a.pdf" "B.pdf" "b.pdf"] (sorted ["b.pdf" "a.pdf" "B.pdf" "A.pdf"])))
      (is (= ["apple.pdf" "Banana.pdf" "cherry.pdf"]
            (sorted ["cherry.pdf" "Banana.pdf" "apple.pdf"]))))

    (testing "names with no digits sort alphabetically"
      (is (= ["intro.epub" "notes.md" "summary.html"]
            (sorted ["summary.html" "intro.epub" "notes.md"]))))

    (testing "an equal prefix puts the shorter name first"
      (is (= ["Lecture" "Lecture 1" "Lecture 1a"] (sorted ["Lecture 1a" "Lecture" "Lecture 1"])))
      (is (= ["notes.md" "notes.md.bak"] (sorted ["notes.md.bak" "notes.md"]))))

    (testing "leading zeros: equal value, the full name breaks the tie"
      (is (= ["Part 002.pdf" "Part 02.pdf" "Part 2.pdf" "Part 3.pdf"]
            (sorted ["Part 3.pdf" "Part 2.pdf" "Part 02.pdf" "Part 002.pdf"]))))

    (testing "numbers past the range of a long still compare by value"
      (is (= ["x 99999999999999999999.pdf" "x 100000000000000000000.pdf"]
            (sorted ["x 100000000000000000000.pdf" "x 99999999999999999999.pdf"]))))

    (testing "equal names compare equal"
      (is (zero? (sel/natural-compare "a 1.pdf" "a 1.pdf"))))))

(deftest natural-order-sorts-entries-by-name
  (is (= ["Week 2.pdf" "week 3.pdf" "Week 10.pdf"]
        (mapv :name (sel/natural-order [(sel/entry "Week 10.pdf" 1 1)
                                        (sel/entry "Week 2.pdf" 1 1)
                                        (sel/entry "week 3.pdf" 1 1)])))))
