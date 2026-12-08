(ns freememo.document-workspace-test
  "Cards in Hierarchy (plans/supermemo-like-view-of-cards.md D2, D13, D14).
   The mode decides whether the Viewer mounts a Card Table, and the setting
   behind it is off until the reader turns it on. No database: the settings
   read is redefined."
  (:require [clojure.test :refer [deftest is testing]]
            [freememo.db :as db]
            [freememo.document-workspace :as workspace]
            [freememo.settings :as settings]))

(deftest the-card-table-follows-its-setting-while-the-mode-is-off
  (is (true? (workspace/card-table-mounted? {:cards-in-hierarchy? false
                                             :card-table-open? true
                                             :structure? false})))
  (is (false? (workspace/card-table-mounted? {:cards-in-hierarchy? false
                                              :card-table-open? false
                                              :structure? false}))))

(deftest the-mode-mounts-no-card-table-whatever-the-setting
  (doseq [open? [true false]]
    (testing (str "Card Table setting " open?)
      (is (false? (workspace/card-table-mounted? {:cards-in-hierarchy? true
                                                  :card-table-open? open?
                                                  :structure? false}))))))

(deftest a-structure-kind-mounts-no-card-table
  (doseq [mode? [true false]]
    (testing (str "mode " mode?)
      (is (false? (workspace/card-table-mounted? {:cards-in-hierarchy? mode?
                                                  :card-table-open? true
                                                  :structure? true}))))))

(deftest a-missing-setting-reads-as-off
  (with-redefs [db/get-setting (fn [_ k]
                                 (is (= settings/CARDS_IN_HIERARCHY k))
                                 nil)]
    (is (false? (settings/get-cards-in-hierarchy 7))))
  (with-redefs [db/get-setting (fn [_ _] "true")]
    (is (true? (settings/get-cards-in-hierarchy 7))))
  (with-redefs [db/get-setting (fn [_ _] "false")]
    (is (false? (settings/get-cards-in-hierarchy 7)))))

(deftest saving-writes-the-global-key
  (let [!written (atom nil)]
    (with-redefs [db/set-setting (fn [uid k v] (reset! !written [uid k v]))]
      (is (= {:success true} (settings/save-cards-in-hierarchy 7 true)))
      (is (= [7 settings/CARDS_IN_HIERARCHY "true"] @!written))
      (settings/save-cards-in-hierarchy 7 nil)
      (is (= [7 settings/CARDS_IN_HIERARCHY "false"] @!written)))))

(deftest the-key-is-global
  (testing "a global key carries no topic id, so account transfer needs no prefix entry"
    (is (not (re-find #"\d" settings/CARDS_IN_HIERARCHY)))))
