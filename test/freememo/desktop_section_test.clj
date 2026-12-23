(ns freememo.desktop-section-test
  "The split of an account's Computer Sign-ins into the signed-in table and
   the `Signed out (N)` drawer (plans/signed-out-should-appear-under-a-drawer-or-a-separ.md,
   D3, D8, D12). Literal rows, no database."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.desktop-section :as section])
  (:import (java.time OffsetDateTime)))

(defn- t [s] (OffsetDateTime/parse s))

(defn- sign-in
  "A Computer Sign-in as `desktop-auth/list-tokens` returns it."
  [id device-name created revoked]
  {:id id :device_name device-name :created_at (t created)
   :last_used_at (t created) :revoked_at (some-> revoked t)})

(deftest no-computer-sign-ins
  (is (= {:signed-in [] :signed-out [] :browsers []} (section/split-sign-ins []))))

(deftest only-signed-in-rows-are-newest-sign-in-first
  ;; Ids run opposite to time: a larger id is not a newer row.
  (let [old (sign-in 9 "Laptop" "2026-01-01T10:00:00Z" nil)
        new (sign-in 2 "Desk" "2026-06-01T10:00:00Z" nil)]
    (is (= {:signed-in [new old] :signed-out [] :browsers []}
           (section/split-sign-ins [old new])))))

(deftest only-signed-out-rows-are-newest-sign-out-first
  (testing "ordered by sign-out time, not sign-in time, and not id"
    (let [a (sign-in 1 "Laptop" "2026-05-01T10:00:00Z" "2026-05-02T10:00:00Z")
          b (sign-in 7 "Desk" "2026-01-01T10:00:00Z" "2026-09-01T10:00:00Z")
          c (sign-in 3 "Tablet" "2026-03-01T10:00:00Z" "2026-04-01T10:00:00Z")]
      (is (= {:signed-in [] :signed-out [b a c] :browsers []}
             (section/split-sign-ins [a b c]))))))

(deftest a-mix-splits-on-the-sign-out-time
  (let [live-old (sign-in 50 "Laptop" "2026-02-01T10:00:00Z" nil)
        live-new (sign-in 10 "Desk" "2026-08-01T10:00:00Z" nil)
        out-1 (sign-in 40 "Laptop" "2026-01-01T10:00:00Z" "2026-01-15T10:00:00Z")
        out-2 (sign-in 30 "Laptop" "2026-01-20T10:00:00Z" "2026-02-01T09:00:00Z")
        {:keys [signed-in signed-out]}
        (section/split-sign-ins [live-new out-2 live-old out-1])]
    (is (= [live-new live-old] signed-in))
    (testing "two sign-outs of one computer name stay two rows (D12)"
      (is (= [out-2 out-1] signed-out)))))

(deftest a-blank-sign-out-time-is-not-signed-out
  (let [row (assoc (sign-in 1 "Laptop" "2026-01-01T10:00:00Z" nil) :revoked_at "")]
    (is (= {:signed-in [row] :signed-out [] :browsers []} (section/split-sign-ins [row])))))

(deftest a-browser-is-no-computer
  (let [web #(assoc % :kind "web")
        laptop (assoc (sign-in 1 "Laptop" "2026-01-01T10:00:00Z" nil) :kind "desktop")
        old (web (sign-in 2 "Chrome on Linux" "2026-02-01T10:00:00Z" nil))
        new (web (sign-in 3 "Firefox on Windows" "2026-03-01T10:00:00Z" nil))
        revoked (web (sign-in 4 "Safari on Mac" "2026-04-01T10:00:00Z" "2026-04-02T10:00:00Z"))]
    (is (= {:signed-in [laptop] :signed-out [] :browsers [new old]}
           (section/split-sign-ins [revoked old laptop new]))
      "a revoked browser is in no list")))

(deftest the-drawer-label-and-the-signed-out-cell
  (is (= "Signed out (3)" (section/signed-out-label 3)))
  (is (= "Signed out 2026-09-01T10:00" (section/signed-out-text "2026-09-01T10:00:00Z"))))
