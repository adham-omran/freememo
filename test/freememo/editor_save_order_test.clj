(ns freememo.editor-save-order-test
  "A save of an older edit never replaces a newer one
   (plans/fix-open-risks/issues/02-editor-saves-ordered-per-document.md,
   ADR-0007).

   These tests drive the one editor save step, `save-editor-html!*`, on real
   threads with the database writes stubbed, so they need no database. The
   browser checks are `older-autosave-lands-last` and its Next variant in
   `playwright/learn-session-run.mjs`."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [freememo.db :as db]
   [freememo.editor-pane :as editor-pane]
   [freememo.image-rehost :as image-rehost]
   [freememo.save-order :as save-order]))

(use-fixtures :each
  (fn [f]
    (save-order/reset-entries!)
    (try (f) (finally (save-order/reset-entries!)))))

(def ^:private client "client-a")

(defn- save-map
  [topic-id seq html]
  {:user-id 7 :topic-id topic-id :html html :merged? false
   :client-id client :edit-seq seq})

(defmacro ^:private with-stubbed-db
  "Run `body` with the ownership check, the rehost and both content writes
   stubbed. `rows` is an atom of topic-id -> html. `slow` maps an html to the
   ms its write sleeps. `fail` is a set of html whose write throws."
  [rows slow fail & body]
  `(with-redefs [db/owns-topic? (fn [_# _#] true)
                 image-rehost/rehost-data-uris! (fn [m#] {:html (:html m#)})
                 db/update-topic-content!
                 (fn [topic-id# html#]
                   (when-let [ms# (get ~slow html#)] (Thread/sleep (long ms#)))
                   (when (contains? ~fail html#) (throw (ex-info "refused" {})))
                   (swap! ~rows assoc topic-id# html#))
                 db/save-merged-pages!
                 (fn [root-id# html# pages#]
                   (when-let [ms# (get ~slow html#)] (Thread/sleep (long ms#)))
                   (swap! ~rows assoc [:merged root-id#] html#)
                   {:written (count pages#)})]
     ~@body))

(defn- save-on-thread
  "Start `save-editor-html!*` of `m` on a new thread. Returns a future."
  [m]
  (future (editor-pane/save-editor-html!* m)))

(deftest an-older-save-that-starts-later-never-lands-last
  (let [rows (atom {})
        slow {"<p>one</p>" 300}]
    (with-stubbed-db rows slow #{}
      ;; seq 2 starts first and its write is fast; seq 1 starts after it and its
      ;; write is slow. On the code before the gate, seq 1 commits last.
      (let [two (save-on-thread (save-map 41 2 "<p>one two</p>"))
            _ (deref two 2000 nil)
            one (save-on-thread (save-map 41 1 "<p>one</p>"))]
        (is (:success (deref two 2000 nil)))
        (is (:success (deref one 2000 nil)))
        (is (= "<p>one two</p>" (get @rows 41)))))))

(deftest an-older-save-that-waits-on-the-lock-is-skipped
  (let [rows (atom {})
        slow {"<p>one two</p>" 300}]
    (with-stubbed-db rows slow #{}
      ;; seq 2 holds the lock with a slow write while seq 1 arrives.
      (let [two (save-on-thread (save-map 41 2 "<p>one two</p>"))
            _ (Thread/sleep 50)
            one (save-on-thread (save-map 41 1 "<p>one</p>"))
            r1 (deref one 2000 nil)]
        (is (:success (deref two 2000 nil)))
        (is (= {:success true :superseded true} r1))
        (is (= "<p>one two</p>" (get @rows 41)))))))

(deftest two-documents-with-interleaved-seqs-each-keep-their-newest
  (let [rows (atom {})]
    (with-stubbed-db rows {} #{}
      (doseq [[topic seq html] [[41 1 "a1"] [42 2 "b2"] [41 3 "a3"] [42 4 "b4"]
                                [41 1 "a1"] [42 2 "b2"]]]
        (editor-pane/save-editor-html!* (save-map topic seq html)))
      (is (= "a3" (get @rows 41)))
      (is (= "b4" (get @rows 42))))))

(deftest a-failed-write-records-no-seq
  (let [rows (atom {})
        fail (atom #{"<p>x</p>"})]
    (with-redefs [db/owns-topic? (fn [_ _] true)
                  image-rehost/rehost-data-uris! (fn [m] {:html (:html m)})
                  db/update-topic-content!
                  (fn [topic-id html]
                    (when (contains? @fail html) (throw (ex-info "refused" {})))
                    (swap! rows assoc topic-id html))]
      (let [failed (editor-pane/save-editor-html!* (save-map 41 5 "<p>x</p>"))]
        (is (= false (:success failed)))
        (is (nil? (get @rows 41))))
      (reset! fail #{})
      (testing "a retry of the same seq writes"
        (let [retried (editor-pane/save-editor-html!* (save-map 41 5 "<p>x</p>"))]
          (is (= {:success true} retried))
          (is (= "<p>x</p>" (get @rows 41))))))))

(deftest an-equal-seq-is-skipped-and-reported-as-superseded
  (let [rows (atom {})
        writes (atom 0)]
    (with-redefs [db/owns-topic? (fn [_ _] true)
                  image-rehost/rehost-data-uris! (fn [m] {:html (:html m)})
                  db/update-topic-content!
                  (fn [topic-id html] (swap! writes inc) (swap! rows assoc topic-id html))]
      (is (= {:success true} (editor-pane/save-editor-html!* (save-map 41 3 "<p>a</p>"))))
      (is (= {:success true :superseded true}
             (editor-pane/save-editor-html!* (save-map 41 3 "<p>a</p>"))))
      (is (= 1 @writes)))))

(deftest a-merged-save-is-keyed-by-the-pdf-root
  (let [rows (atom {})]
    (with-stubbed-db rows {} #{}
      (let [merged {:user-id 7 :topic-id 101 :merged? true :pdf-root-id 100
                    :page-numbers [1 2] :client-id client}]
        (is (= {:success true :written 2}
               (editor-pane/save-editor-html!* (assoc merged :edit-seq 5 :html "m5"))))
        (testing "a per-page save of a page of that root has its own key"
          (is (= {:success true}
                 (editor-pane/save-editor-html!* (save-map 101 3 "p3"))))
          (is (= "p3" (get @rows 101))))
        (testing "a merged save from another page of the root shares the root's key"
          (is (= {:success true :superseded true}
                 (editor-pane/save-editor-html!*
                   (assoc merged :topic-id 102 :edit-seq 4 :html "m4"))))
          (is (= "m5" (get @rows [:merged 100]))))))))

(deftest another-client-has-its-own-key
  (let [rows (atom {})]
    (with-stubbed-db rows {} #{}
      (editor-pane/save-editor-html!* (save-map 41 9 "a9"))
      (is (= {:success true}
             (editor-pane/save-editor-html!* (assoc (save-map 41 1 "b1") :client-id "client-b"))))
      (is (= "b1" (get @rows 41))))))

(deftest a-cancelled-save-that-waits-on-the-lock-writes-nothing
  (let [rows (atom {})
        slow {"<p>two</p>" 400}]
    (with-stubbed-db rows slow #{}
      (let [two (save-on-thread (save-map 41 2 "<p>two</p>"))
            _ (Thread/sleep 50)
            waiter-thread (promise)
            three (future
                    (deliver waiter-thread (Thread/currentThread))
                    (editor-pane/save-editor-html!* (save-map 41 3 "<p>three</p>")))]
        (Thread/sleep 50)
        (.interrupt ^Thread @waiter-thread)
        (let [r3 (deref three 2000 nil)]
          (is (= false (:success r3))))
        (is (:success (deref two 2000 nil)))
        (is (= "<p>two</p>" (get @rows 41)))
        (testing "the cancelled seq was not recorded, so it can still write"
          (is (= {:success true}
                 (editor-pane/save-editor-html!* (save-map 41 3 "<p>three</p>"))))
          (is (= "<p>three</p>" (get @rows 41))))))))

(deftest an-idle-entry-is-removed
  (let [rows (atom {})
        clock (atom 0)]
    (with-redefs [save-order/now-ms (fn [] @clock)]
      (with-stubbed-db rows {} #{}
        (editor-pane/save-editor-html!* (save-map 41 5 "a5"))
        (is (= 1 (save-order/entry-count)))
        (reset! clock (+ save-order/idle-ms 1))
        (editor-pane/save-editor-html!* (save-map 42 1 "b1"))
        (is (= 1 (save-order/entry-count)) "the entry of topic 41 went")
        (testing "a removed entry only lets the next save write"
          (is (= {:success true} (editor-pane/save-editor-html!* (save-map 41 2 "a2"))))
          (is (= "a2" (get @rows 41))))))))

(deftest a-save-with-no-seq-or-no-client-writes-as-today
  (let [rows (atom {})
        writes (atom 0)]
    (with-redefs [db/owns-topic? (fn [_ _] true)
                  image-rehost/rehost-data-uris! (fn [m] {:html (:html m)})
                  db/update-topic-content!
                  (fn [topic-id html] (swap! writes inc) (swap! rows assoc topic-id html))]
      (dotimes [_ 2]
        (is (= {:success true}
               (editor-pane/save-editor-html!* {:user-id 7 :topic-id 41 :html "x"}))))
      (dotimes [_ 2]
        (is (= {:success true}
               (editor-pane/save-editor-html!* (dissoc (save-map 41 4 "y") :client-id)))))
      (is (= 4 @writes))
      (is (zero? (save-order/entry-count))))))

(deftest the-rehost-runs-before-the-lock
  (let [rows (atom {})
        in-rehost (atom 0)
        max-in-rehost (atom 0)]
    (with-redefs [db/owns-topic? (fn [_ _] true)
                  image-rehost/rehost-data-uris!
                  (fn [m]
                    (swap! max-in-rehost max (swap! in-rehost inc))
                    (Thread/sleep 100)
                    (swap! in-rehost dec)
                    {:html (:html m)})
                  db/update-topic-content!
                  (fn [topic-id html] (Thread/sleep 100) (swap! rows assoc topic-id html))]
      (let [fs (mapv #(save-on-thread (save-map 41 % (str "s" %))) [1 2])]
        (run! #(deref % 2000 nil) fs))
      (is (= 2 @max-in-rehost) "two rehosts of one key ran at once")
      (is (= "s2" (get @rows 41))))))
