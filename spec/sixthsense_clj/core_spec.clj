(ns sixthsense-clj.core-spec
  (:require [sixthsense-clj.core :as sense]
            [speclj.core :refer :all]))

(def fixture-src-path "fixtures/analysis_project/src")

(describe "sixthsense-clj CLI"
  (it "defaults to src when no paths are provided"
    (should= ["src"] (:paths (sense/parse-args []))))

  (it "parses format flags and paths"
    (should= {:paths ["lib" "test"]
              :format :edn}
             (sense/parse-args ["--edn" "lib" "test"])))

  (it "reports unused namespaces, vars, and requires"
    (let [result (sense/analyze {:paths [fixture-src-path]})]
      (should= :ok (:status result))
      (should= [fixture-src-path] (:paths result))
      (should= #{{:type :unused-namespace
                  :ns 'example.orphan
                  :line 1}
                 {:type :unreachable-branch
                  :ns 'example.orphan
                  :line 4}
                 {:type :unreachable-expression
                  :ns 'example.orphan
                  :line 9}
                 {:type :unreachable-branch
                  :ns 'example.orphan
                  :line 12}
                 {:type :unreachable-branch
                  :ns 'example.orphan
                  :line 14}
                 {:type :unreachable-branch
                  :ns 'example.orphan
                  :line 17}
                 {:type :unreachable-branch
                  :ns 'example.orphan
                  :line 19}
                 {:type :unreachable-branch
                  :ns 'example.orphan
                  :line 20}
                 {:type :unused-private-var
                  :ns 'example.core
                  :name 'unused-helper
                  :line 11}
                 {:type :unused-public-var
                  :ns 'example.math
                  :name 'minus
                  :line 7}
                 {:type :unused-public-var
                  :ns 'example.helper
                  :name 'dead-public
                  :line 7}
                 {:type :unused-refer
                  :ns 'example.core
                  :require 'example.math
                  :refer ['minus]
                  :line 5}
                    {:type :unused-require
                     :ns 'example.core
                     :require 'clojure.set
                     :alias 'set
                     :line 3}}
                (set (map #(select-keys % [:type :ns :name :require :alias :refer :line])
                          (:findings result))))))

  (it "prints help from main"
    (should-contain "Usage: clj -M:sense"
                    (with-out-str (sense/-main "--help")))
    (should-contain "bb sense"
                    (with-out-str (sense/-main "--help"))))

  (it "prints edn from main"
    (with-redefs [sense/analyze (fn [_]
                                  {:status :ok
                                   :paths ["src"]
                                   :findings []})]
      (should= "{:status :ok, :paths [\"src\"], :findings []}\n"
               (with-out-str (sense/-main "--edn"))))))
