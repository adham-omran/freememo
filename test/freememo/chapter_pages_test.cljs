(ns freememo.chapter-pages-test
  (:require [freememo.chapter-pages :as pages]))

;; JS fixture entry points for both the Node and Chromium runs.
(defn ^:export open [key loaded doc digest lib ready failed]
  (pages/open! key loaded doc digest #(js/Promise.resolve lib) ready failed))

(defn ^:export render [doc canvas page zoom ready failed]
  (pages/render! doc canvas page zoom ready failed))
