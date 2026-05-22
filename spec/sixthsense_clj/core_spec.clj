(ns sixthsense-clj.core-spec
  (:require [sixthsense-clj.core :as sense]
            [speclj.core :refer :all]))

(describe "sixthsense-clj CLI"
  (it "defaults to src when no paths are provided"
    (should= ["src"] (:paths (sense/parse-args []))))

  (it "parses format flags and paths"
    (should= {:paths ["lib" "test"]
              :format :edn}
             (sense/parse-args ["--edn" "lib" "test"])))

  (it "returns a placeholder analysis result"
    (should= {:status :not-implemented
              :paths ["src"]
              :findings []}
             (sense/analyze)))

  (it "prints help from main"
    (should-contain "Usage: clj -M:sense"
                    (with-out-str (sense/-main "--help")))
    (should-contain "bb sense"
                    (with-out-str (sense/-main "--help"))))

  (it "prints edn from main"
    (should= "{:status :not-implemented, :paths [\"src\"], :findings []}\n"
             (with-out-str (sense/-main "--edn")))))
