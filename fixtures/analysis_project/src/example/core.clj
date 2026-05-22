(ns example.core
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [example.helper :as helper]
            [example.math :refer [minus plus]]))

(defn- used-helper
  [values]
  (str/join "," values))

(defn- unused-helper
  [value]
  (str value))

(defn format-values
  [values]
  (helper/identity* (str (plus 1 2) ":" (used-helper values))))
