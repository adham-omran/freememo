(ns freememo.file-selection
  "The selection rules shared by the video import and the Import Batch (ADR-0010).

   A selection entry is plain data: `{:name :size :modified}`. The browser side
   keeps the `File` beside it under `:file` (`file->entry`), and every pure
   function here reads only the three data keys, so the JVM can test them and
   neither import holds its own copy of the identity, merge or duplicate rules."
  (:require [clojure.string :as str]))

(defn entry
  "A selection entry from a file's name, size in bytes and modified time in ms."
  [name size modified]
  {:name name :size size :modified modified})

#?(:cljs
   (defn file->entry
     "A browser `File` → a selection entry that carries the `File` under `:file`."
     [^js f]
     (assoc (entry (.-name f) (.-size f) (.-lastModified f)) :file f))
   :clj
   (defn file->entry [_f] nil))

(defn file-identity
  "What makes two picks the same file: its name, size and modified time.

   A `File` carries no id, so this is the strongest key available. It is not a
   guarantee — two genuinely different files could share all three — but a
   collision costs the user one re-pick, where a missed duplicate costs them a
   second upload of the same bytes and a second quota reservation."
  [{:keys [name size modified]}]
  [name size modified])

(defn add-to-selection
  "Merge the entries `incoming` into the already-staged entries `staged`.

   Three-way split rather than two: a duplicate is neither accepted nor a wrong
   file type, and telling the user \"already staged\" is different from telling
   them that the type is not accepted.

   Pre:  `staged` holds entries this function has already accepted. `accepts?`
         takes a file name.
   Post: {:accepted [entry …] :rejected [name …] :duplicates [name …]}, where
         `:accepted` is `staged` followed by the new entries in pick order (no
         sorting: a caller that wants natural order applies `natural-order`), and
         no two entries share a `file-identity`.
   Invariant: every caller replaces the whole selection with `:accepted` — a
   caller that conjes onto its own list instead would reintroduce duplicates."
  [accepts? staged incoming]
  (let [seen (volatile! (set (map file-identity staged)))]
    (reduce (fn [acc e]
              (let [nm (:name e)
                    id (file-identity e)]
                (cond
                  (not (accepts? nm)) (update acc :rejected conj nm)
                  (contains? @seen id) (update acc :duplicates conj nm)
                  :else (do (vswap! seen conj id)
                            (update acc :accepted conj e)))))
      {:accepted (vec staged) :rejected [] :duplicates []}
      incoming)))

(defn remove-from-selection
  "Drop the entry at `idx`. Index, not identity: `add-to-selection` guarantees the
   vector is duplicate-free, so position is unambiguous and cheaper than
   re-deriving a key. Out-of-range leaves the selection untouched."
  [staged idx]
  (if (and (nat-int? idx) (< idx (count staged)))
    (into (subvec staged 0 idx) (subvec staged (inc idx)))
    staged))

(defn- chunk-compare
  "Compare one run of digits or of non-digits from each name. Two digit runs
   compare by value, as strings with their leading zeros dropped, so a number
   past the range of a long still compares right. Anything else compares
   case-insensitively."
  [a b]
  (let [digits? (fn [s] (re-matches #"\d+" s))]
    (if (and (digits? a) (digits? b))
      (let [a' (str/replace a #"^0+" "")
            b' (str/replace b #"^0+" "")
            by-len (compare (count a') (count b'))]
        (if (zero? by-len) (compare a' b') by-len))
      (compare (str/lower-case a) (str/lower-case b)))))

(defn natural-compare
  "A comparator on file names in natural order: `Lecture 2.pdf` before
   `Lecture 10.pdf`, case-insensitive, so `a` sits beside `A`.

   Post: 0 only for equal names. Names that tie in natural order (case, leading
         zeros) are ordered by the plain comparison of the full names, so the
         order never depends on the order of the input (D18)."
  [a b]
  (let [chunks (fn [s] (re-seq #"\d+|\D+" (or s "")))]
    (loop [xs (chunks a) ys (chunks b)]
      (cond
        (and (empty? xs) (empty? ys)) (compare (or a "") (or b ""))
        (empty? xs) -1
        (empty? ys) 1
        :else (let [c (chunk-compare (first xs) (first ys))]
                (if (zero? c) (recur (rest xs) (rest ys)) c))))))

(defn natural-order
  "The entries sorted by `:name` in natural filename order (D18). The Import
   Batch lists and imports in this order. The video import keeps pick order,
   because its playlist order is the user's."
  [entries]
  (vec (sort-by :name natural-compare entries)))
