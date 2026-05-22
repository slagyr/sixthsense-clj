;; mutation-tested: no
(ns sixthsense-clj.core
  (:require [clojure.string :as str]))

(def default-options
  {:paths ["src"]
   :format :text})

(def flag-options
  {"--edn" [:format :edn]
   "--text" [:format :text]})

(def help-options #{"--help" "-h"})

(defn- finalize-paths
  [options]
  (update options :paths #(if (seq %) % ["src"])))

(defn- apply-flag-option
  [options arg]
  (let [[option-key option-value] (flag-options arg)]
    (assoc options option-key option-value)))

(defn parse-args
  [args]
  (loop [options (assoc default-options :paths [])
         remaining (seq args)]
    (if-not remaining
      (finalize-paths options)
      (let [arg (first remaining)]
        (cond
          (flag-options arg) (recur (apply-flag-option options arg) (next remaining))
          (help-options arg) (assoc options :help true)
          :else (recur (update options :paths conj arg) (next remaining)))))))

(def usage
  (str/join
   "\n"
   ["Usage: clj -M:sense [options] [file-or-directory ...]"
    "       bb sense [options] [file-or-directory ...]"
    ""
    "Options:"
    "  --edn           Output EDN"
    "  --text          Output text"]))

(defn analyze
  ([] (analyze default-options))
  ([options]
   {:status :not-implemented
    :paths (:paths (merge default-options options))
    :findings []}))

(defn- print-text
  [result]
  (if (seq (:findings result))
    (println (str/join "\n" (map pr-str (:findings result))))
    (println "No findings. Analysis engine not implemented yet.")))

(defn -main
  [& args]
  (let [options (parse-args args)]
    (if (:help options)
      (println usage)
      (let [result (analyze options)]
        (case (:format options)
          :edn (prn result)
          :text (print-text result))))))
