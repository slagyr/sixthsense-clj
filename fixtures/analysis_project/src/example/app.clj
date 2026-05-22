(ns example.app
  (:require [example.core :as core]))

(defn -main
  []
  (core/format-values ["a" "b"]))
