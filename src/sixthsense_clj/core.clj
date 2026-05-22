;; mutation-tested: no
(ns sixthsense-clj.core
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p])
  (:import [java.io File]))

(def default-options
  {:paths ["src"]
   :format :text})

(def flag-options
  {"--edn" [:format :edn]
   "--text" [:format :text]})

(def help-options #{"--help" "-h"})

(def source-file-extensions [".clj" ".cljc" ".cljs"])

(def binding-special-keys #{:keys :syms :strs :as :or})

(def definition-ops '#{def defn defn- defmacro defonce})

(def fn-ops '#{fn fn*})

(def let-ops '#{let let* loop loop* binding})

(def conditional-binding-ops '#{if-let when-let if-some when-some})

(defn- form-line
  [form]
  (or (:line (meta form)) 1))

(defn- source-file?
  [file]
  (and (.isFile ^File file)
       (some #(.endsWith (.getName ^File file) %) source-file-extensions)))

(defn- source-files-for-path
  [path]
  (let [file (io/file path)]
    (cond
      (not (.exists ^File file)) []
      (.isFile ^File file) (if (source-file? file) [(.getPath ^File file)] [])
      (.isDirectory ^File file) (->> (file-seq file)
                                     (filter source-file?)
                                     (map #(.getPath ^File %)))
      :else [])))

(defn- scan-source-files
  [paths]
  (->> paths
       (mapcat source-files-for-path)
       distinct
       sort
       vec))

(declare parse-ns-form)

(defn- read-forms
  [file-path]
  (let [root (p/parse-file-all file-path)
        form-nodes (->> (n/children root)
                        (filter n/sexpr-able?))
        attach-line-meta (fn [node form]
                           (let [row (:row (meta node))]
                             (if (and row (instance? clojure.lang.IObj form))
                               (vary-meta form assoc :line row)
                               form)))
        node->form (fn node->form [node auto-resolve]
                     (let [child-forms #(mapv (fn [child]
                                                (node->form child auto-resolve))
                                              (filter n/sexpr-able? (n/children node)))]
                       (case (n/tag node)
                         :list (attach-line-meta node (apply list (child-forms)))
                         :vector (attach-line-meta node (vec (child-forms)))
                         :set (attach-line-meta node (set (child-forms)))
                         :map (attach-line-meta node (apply array-map (child-forms)))
                         (attach-line-meta node (n/sexpr node {:auto-resolve auto-resolve})))))
        initial-form (when-let [first-node (first form-nodes)]
                       (node->form first-node (constantly 'user)))
        ns-info (when (and (seq? initial-form) (= 'ns (first initial-form)))
                  (parse-ns-form initial-form))
        alias-map (->> (:requires ns-info)
                       (keep (fn [{:keys [alias lib]}]
                               (when alias [alias lib])))
                       (into {}))
        current-ns (:name ns-info)
        auto-resolve (fn [alias]
                       (or (get alias-map alias)
                           current-ns
                           'user))]
    (mapv #(node->form % auto-resolve) form-nodes)))

(defn- read-edn-file
  [file-path]
  (when (.exists (io/file file-path))
    (edn/read-string (slurp file-path))))

(defn- strip-docstring-and-attr
  [forms]
  (loop [remaining forms]
    (cond
      (string? (first remaining)) (recur (rest remaining))
      (map? (first remaining)) (recur (rest remaining))
      :else remaining)))

(defn- binding-symbols
  [binding-form]
  (cond
    (symbol? binding-form) (if (= '& binding-form) #{} #{binding-form})

    (vector? binding-form) (loop [symbols #{}
                                  remaining (seq binding-form)]
                             (if-not remaining
                               symbols
                               (let [item (first remaining)]
                                 (if (= '& item)
                                   (recur symbols (nnext remaining))
                                   (recur (into symbols (binding-symbols item))
                                          (next remaining))))))

    (map? binding-form) (let [keys-bindings (set (:keys binding-form))
                              syms-bindings (set (:syms binding-form))
                              strs-bindings (->> (:strs binding-form)
                                                 (map #(cond
                                                         (symbol? %) %
                                                         (string? %) (symbol %)
                                                         :else (symbol (str %))))
                                                 set)
                              as-binding (if (symbol? (:as binding-form))
                                           #{(:as binding-form)}
                                           #{})
                              nested-bindings (->> binding-form
                                                   (remove (comp binding-special-keys key))
                                                   (mapcat (comp binding-symbols val))
                                                   set)]
                          (into #{} (concat keys-bindings
                                            syms-bindings
                                            strs-bindings
                                            as-binding
                                            nested-bindings)))

    :else #{}))

(declare collect-form resolve-reference analyze-unreachable-form parse-ns-form)

(defn- collect-forms
  [refs locals forms]
  (reduce #(collect-form %1 locals %2) refs forms))

(defn- fn-arities
  [forms]
  (let [remaining (strip-docstring-and-attr forms)]
    (if (vector? (first remaining))
      [{:params (first remaining)
        :body (rest remaining)}]
      (map (fn [arity-form]
             {:params (first arity-form)
              :body (rest arity-form)})
           remaining))))

(defn- literal-truthiness
  [form]
  (cond
    (nil? form) :falsey
    (= false form) :falsey
    (= true form) :truthy
    (or (number? form)
        (string? form)
        (keyword? form)
        (char? form)
        (vector? form)
        (map? form)
        (set? form)) :truthy
    (and (seq? form) (= 'quote (first form))) (if (#{nil false} (second form)) :falsey :truthy)
    :else nil))

(defn- literal-value
  [form]
  (cond
    (or (nil? form)
        (true? form)
        (false? form)
        (number? form)
        (string? form)
        (keyword? form)
        (char? form)) [true form]
    (and (seq? form) (= 'quote (first form))) [true (second form)]
    :else [false nil]))

(defn- unreachable-finding
  [{:keys [path ns]} type line details]
  (merge {:type type
          :path path
          :line line
          :ns ns}
         details))

(defn- analyze-unreachable-forms
  [context forms]
  (loop [findings []
         terminated? false
         remaining (seq forms)]
    (if-not remaining
      {:findings findings
       :terminates? terminated?}
      (let [form (first remaining)]
        (if terminated?
          (recur (conj findings (unreachable-finding context
                                                     :unreachable-expression
                                                     (form-line form)
                                                     {}))
                 true
                 (next remaining))
          (let [analysis (analyze-unreachable-form context form)]
            (recur (into findings (:findings analysis))
                   (:terminates? analysis)
                   (next remaining))))))))

(defn- analyze-unreachable-collection
  [context forms]
  {:findings (vec (mapcat :findings (map #(analyze-unreachable-form context %) forms)))
   :terminates? false})

(defn- analyze-if-form
  [context form invert?]
  (let [[op test then else] form
        test-analysis (analyze-unreachable-form context test)
        then-analysis (analyze-unreachable-form context then)
        else-analysis (when else (analyze-unreachable-form context else))
        truthiness (literal-truthiness test)
        reachable-then? (case truthiness
                          :truthy (not invert?)
                          :falsey invert?
                          nil nil)
        reachable-else? (case truthiness
                          :truthy invert?
                          :falsey (not invert?)
                          nil nil)]
    (cond
      (true? reachable-then?) {:findings (cond-> (:findings test-analysis)
                                           else (into [(unreachable-finding context
                                                                            :unreachable-branch
                                                                            (form-line else)
                                                                            {:form op
                                                                             :branch :else})])
                                           true (into (:findings then-analysis)))
                               :terminates? (:terminates? then-analysis)}

      (true? reachable-else?) {:findings (cond-> (:findings test-analysis)
                                           true (into [(unreachable-finding context
                                                                            :unreachable-branch
                                                                            (form-line then)
                                                                            {:form op
                                                                             :branch :then})])
                                           else-analysis (into (:findings else-analysis)))
                               :terminates? (:terminates? else-analysis)}

      :else {:findings (into (:findings test-analysis)
                             (concat (:findings then-analysis)
                                     (:findings else-analysis)))
             :terminates? (and then
                               else
                               (:terminates? then-analysis)
                               (:terminates? else-analysis))})))

(defn- analyze-when-form
  [context form invert?]
  (let [[op test & body] form
        test-analysis (analyze-unreachable-form context test)
        body-analysis (analyze-unreachable-forms context body)
        truthiness (literal-truthiness test)
        body-reachable? (case truthiness
                          :truthy (not invert?)
                          :falsey invert?
                          nil nil)]
    (cond
      (true? body-reachable?) {:findings (into (:findings test-analysis)
                                               (:findings body-analysis))
                               :terminates? (:terminates? body-analysis)}

      (false? body-reachable?) {:findings (cond-> (:findings test-analysis)
                                            (seq body) (conj (unreachable-finding context
                                                                              :unreachable-branch
                                                                              (form-line (first body))
                                                                              {:form op
                                                                               :branch :body})))
                                :terminates? false}

      :else {:findings (into (:findings test-analysis)
                             (:findings body-analysis))
             :terminates? false})))

(defn- analyze-cond-form
  [context [_ & clauses]]
  (loop [findings []
         remaining clauses
         prior-unknown? false
         terminating? false
         cutoff? false]
    (if-not (seq remaining)
      {:findings findings
       :terminates? terminating?}
      (let [[test body & rest-clauses] remaining]
        (cond
          cutoff?
          (recur (cond-> findings
                   body (conj (unreachable-finding context
                                                   :unreachable-branch
                                                   (form-line body)
                                                   {:form 'cond
                                                    :branch :clause})))
                 rest-clauses
                 prior-unknown?
                 terminating?
                 true)

          (nil? body)
          (let [test-analysis (analyze-unreachable-form context test)]
            {:findings (into findings (:findings test-analysis))
             :terminates? false})

          :else
          (let [test-analysis (analyze-unreachable-form context test)
                body-analysis (analyze-unreachable-form context body)
                truthiness (literal-truthiness test)]
            (case truthiness
              :falsey
              (recur (cond-> (into findings (:findings test-analysis))
                       true (conj (unreachable-finding context
                                                       :unreachable-branch
                                                       (form-line body)
                                                       {:form 'cond
                                                        :branch :clause})))
                     rest-clauses
                     prior-unknown?
                     false
                     false)

              :truthy
              (recur (into findings (concat (:findings test-analysis)
                                            (:findings body-analysis)))
                     rest-clauses
                     prior-unknown?
                     (and (not prior-unknown?) (:terminates? body-analysis))
                     true)

              (recur (into findings (concat (:findings test-analysis)
                                            (:findings body-analysis)))
                     rest-clauses
                     true
                     false
                     false))))))))

(defn- case-test-values
  [case-test]
  (cond
    (or (vector? case-test) (set? case-test))
    (let [values (map literal-value case-test)]
      (when (every? first values)
        (set (map second values))))

    (seq? case-test)
    (when-not (= 'quote (first case-test))
      (let [values (map literal-value case-test)]
        (when (every? first values)
          (set (map second values)))))

    :else
    (when-let [[known? value] (literal-value case-test)]
      (when known?
        #{value}))))

(defn- analyze-case-form
  [context [_ expr & clauses]]
  (let [expr-analysis (analyze-unreachable-form context expr)
        clause-pairs (partition 2 clauses)
        default (when (odd? (count clauses)) (last clauses))
        [known-value? expr-value] (literal-value expr)]
    (if-not known-value?
      {:findings (into (:findings expr-analysis)
                       (concat (mapcat (comp :findings #(analyze-unreachable-form context %)
                                       second)
                                       clause-pairs)
                               (when default
                                 (:findings (analyze-unreachable-form context default)))))
       :terminates? false}
      (loop [findings (:findings expr-analysis)
             remaining clause-pairs
             matched? false
             terminates? false]
        (if-not (seq remaining)
          {:findings (cond-> findings
                       (and (not matched?) default) (into (:findings (analyze-unreachable-form context default)))
                       matched? identity
                       (and matched? default) (conj (unreachable-finding context
                                                                        :unreachable-branch
                                                                        (form-line default)
                                                                        {:form 'case
                                                                         :branch :default})))
           :terminates? terminates?}
          (let [[[case-test body] & rest-pairs] remaining
                matches? (contains? (or (case-test-values case-test) #{}) expr-value)]
            (cond
              matched?
              (recur (conj findings (unreachable-finding context
                                                         :unreachable-branch
                                                         (form-line body)
                                                         {:form 'case
                                                          :branch :clause}))
                     rest-pairs
                     true
                     terminates?)

              matches?
              (let [body-analysis (analyze-unreachable-form context body)]
                (recur (into findings (:findings body-analysis))
                       rest-pairs
                       true
                       (:terminates? body-analysis)))

              :else
              (recur (conj findings (unreachable-finding context
                                                         :unreachable-branch
                                                         (form-line body)
                                                         {:form 'case
                                                          :branch :clause}))
                     rest-pairs
                     false
                     false))))))))

(defn- analyze-fn-declarations
  [context declarations]
  {:findings (vec (mapcat (comp :findings #(analyze-unreachable-forms context (:body %)))
                          (fn-arities declarations)))
   :terminates? false})

(defn- analyze-unreachable-fn-form
  [context form]
  (let [[_ & tail] form
        declarations (if (symbol? (first tail))
                       (rest tail)
                       tail)]
    (analyze-fn-declarations context declarations)))

(defn- analyze-unreachable-let-form
  [context [_ bindings & body]]
  (analyze-unreachable-forms context (concat (take-nth 2 (rest bindings)) body)))

(defn- analyze-unreachable-form
  [context form]
  (cond
    (or (nil? form)
        (symbol? form)
        (string? form)
        (number? form)
        (keyword? form)
        (char? form)
        (true? form)
        (false? form)) {:findings []
                        :terminates? false}

    (map? form) (analyze-unreachable-collection context (concat (keys form) (vals form)))
    (vector? form) (analyze-unreachable-collection context form)
    (set? form) (analyze-unreachable-collection context form)

    (seq? form) (let [op (first form)]
                  (cond
                    (= 'quote op) {:findings [] :terminates? false}
                    (= 'comment op) {:findings [] :terminates? false}
                    (= 'if op) (analyze-if-form context form false)
                    (= 'if-not op) (analyze-if-form context form true)
                    (= 'when op) (analyze-when-form context form false)
                    (= 'when-not op) (analyze-when-form context form true)
                    (= 'cond op) (analyze-cond-form context form)
                    (= 'case op) (analyze-case-form context form)
                    (= 'do op) (analyze-unreachable-forms context (rest form))
                    (fn-ops op) (analyze-unreachable-fn-form context form)
                    (let-ops op) (analyze-unreachable-let-form context form)
                    (= 'letfn op) (let [[_ bindings & body] form
                                        body-analysis (analyze-unreachable-forms context body)]
                                    {:findings (vec (concat (mapcat (comp :findings
                                                                        #(analyze-fn-declarations context (rest %)))
                                                                  bindings)
                                                           (:findings body-analysis)))
                                     :terminates? (:terminates? body-analysis)})
                    (= 'throw op) {:findings (vec (mapcat :findings
                                                         (map #(analyze-unreachable-form context %) (rest form))))
                                   :terminates? true}
                    (= 'recur op) {:findings (vec (mapcat :findings
                                                         (map #(analyze-unreachable-form context %) (rest form))))
                                   :terminates? true}
                    :else (analyze-unreachable-collection context form)))

    :else {:findings []
           :terminates? false}))

(defn- collect-fn-form
  [refs locals form]
  (let [[_ & tail] form
        [fn-name declarations] (if (symbol? (first tail))
                                 [(first tail) (rest tail)]
                                 [nil tail])
        fn-locals (cond-> locals fn-name (conj fn-name))]
    (reduce (fn [collected {:keys [params body]}]
              (collect-forms collected
                             (into fn-locals (binding-symbols params))
                             body))
            refs
            (fn-arities declarations))))

(defn- collect-let-bindings
  [refs locals bindings]
  (loop [collected refs
         current-locals locals
         remaining (seq bindings)]
    (if-not remaining
      [collected current-locals]
      (let [binding-form (first remaining)
            init-form (second remaining)
            next-collected (collect-form collected current-locals init-form)
            next-locals (into current-locals (binding-symbols binding-form))]
        (recur next-collected next-locals (nnext remaining))))))

(defn- collect-let-form
  [refs locals [_ bindings & body]]
  (let [[binding-refs bound-locals] (collect-let-bindings refs locals bindings)]
    (collect-forms binding-refs bound-locals body)))

(defn- collect-conditional-binding-form
  [refs locals [_ bindings & body]]
  (let [[binding-form init-form] bindings
        binding-refs (collect-form refs locals init-form)
        bound-locals (into locals (binding-symbols binding-form))]
    (collect-forms binding-refs bound-locals body)))

(defn- collect-letfn-form
  [refs locals [_ bindings & body]]
  (let [local-fns (->> bindings (map first) (filter symbol?) set)
        locals-with-fns (into locals local-fns)
        binding-refs (reduce (fn [collected binding-form]
                               (let [fn-name (first binding-form)]
                                 (reduce (fn [refs* {:keys [params body]}]
                                           (collect-forms refs*
                                                          (into locals-with-fns
                                                                (conj (binding-symbols params) fn-name))
                                                          body))
                                         collected
                                         (fn-arities (rest binding-form)))))
                             refs
                             bindings)]
    (collect-forms binding-refs locals-with-fns body)))

(defn- collect-try-form
  [refs locals [_ & clauses]]
  (loop [collected refs
         remaining clauses]
    (if-not remaining
      collected
      (let [clause (first remaining)]
        (cond
          (and (seq? clause) (= 'catch (first clause)))
          (let [[_ class-symbol binding-form & catch-body] clause
                next-collected (collect-form collected locals class-symbol)
                catch-locals (into locals (binding-symbols binding-form))]
            (recur (collect-forms next-collected catch-locals catch-body)
                   (next remaining)))

          (and (seq? clause) (= 'finally (first clause)))
          (recur (collect-forms collected locals (rest clause))
                 (next remaining))

          :else
          (recur (collect-form collected locals clause)
                 (next remaining)))))))

(defn- collect-form
  [refs locals form]
  (cond
    (nil? form) refs
    (symbol? form) (if (contains? locals form) refs (conj refs form))
    (map? form) (-> refs
                    (collect-forms locals (keys form))
                    (collect-forms locals (vals form)))
    (vector? form) (collect-forms refs locals form)
    (set? form) (collect-forms refs locals form)
    (seq? form) (let [op (first form)]
                  (cond
                    (= 'quote op) refs
                    (= 'comment op) refs
                    (fn-ops op) (collect-fn-form refs locals form)
                    (let-ops op) (collect-let-form refs locals form)
                    (conditional-binding-ops op) (collect-conditional-binding-form refs locals form)
                    (= 'letfn op) (collect-letfn-form refs locals form)
                    (= 'try op) (collect-try-form refs locals form)
                    :else (collect-forms refs locals form)))
    :else refs))

(defn- parse-require-spec
  [require-spec]
  (let [line (form-line require-spec)]
    (cond
      (symbol? require-spec) {:lib require-spec
                              :line line}

      (vector? require-spec) (loop [require-entry {:lib (first require-spec)
                                                   :line line}
                                    remaining (next require-spec)]
                               (if-not remaining
                                 require-entry
                                 (let [option (first remaining)
                                       value (second remaining)]
                                   (case option
                                     :as (recur (assoc require-entry :alias value)
                                                (nnext remaining))
                                     :refer (recur (if (= :all value)
                                                     (assoc require-entry :refer-all? true)
                                                     (assoc require-entry :refer (set value)))
                                                 (nnext remaining))
                                     (recur require-entry (next remaining))))))

      :else nil)))

(defn- parse-ns-form
  [form]
  (let [[_ namespace-name & clauses] form]
    {:name namespace-name
     :requires (->> clauses
                    (filter #(and (seq? %) (= :require (first %))))
                    (mapcat rest)
                    (map parse-require-spec)
                    (remove nil?)
                    vec)}))

(defn- private-definition?
  [op name-symbol]
  (or (= 'defn- op)
      (:private (meta name-symbol))))

(defn- definition-entry
  [file-path namespace-name form]
  (let [op (first form)
        name-symbol (second form)
        line (or (:line (meta name-symbol)) (form-line form))]
    (case op
      (def defonce) {:kind :def
                     :id [file-path namespace-name name-symbol line]
                     :path file-path
                     :line line
                     :ns namespace-name
                     :name name-symbol
                     :form form
                     :private? (private-definition? op name-symbol)
                     :refs (collect-forms #{} #{} (nnext form))}

      (defn defn- defmacro) {:kind :def
                             :id [file-path namespace-name name-symbol line]
                             :path file-path
                             :line line
                             :ns namespace-name
                             :name name-symbol
                             :form form
                             :private? (private-definition? op name-symbol)
                             :refs (reduce (fn [refs {:keys [params body]}]
                                             (collect-forms refs
                                                            (binding-symbols params)
                                                            body))
                                           #{}
                                           (fn-arities (nnext form)))}

      nil)))

(defn- top-level-entry
  [file-path namespace-name form]
  (if (and (seq? form) (definition-ops (first form)))
    (definition-entry file-path namespace-name form)
    {:kind :form
     :id [file-path namespace-name (form-line form)]
     :path file-path
     :line (form-line form)
     :ns namespace-name
     :form form
     :refs (collect-form #{} #{} form)}))

(defn- index-file
  [file-path]
  (let [forms (read-forms file-path)
        ns-form (first (filter #(and (seq? %) (= 'ns (first %))) forms))
        ns-info (when ns-form (parse-ns-form ns-form))]
    {:path file-path
     :ns (:name ns-info)
     :requires (:requires ns-info)
     :entries (if (:name ns-info)
                (->> forms
                     (remove #(and (seq? %) (= 'ns (first %))))
                     (map #(top-level-entry file-path (:name ns-info) %))
                     vec)
                [])}))

(defn- symbol-reference?
  [reference namespace-name var-name]
  (or (= reference var-name)
      (= reference (symbol (str namespace-name) (name var-name)))))

(defn- definition-key
  [{:keys [ns name]}]
  [ns name])

(defn- all-definitions
  [files]
  (->> files
       (mapcat :entries)
       (filter #(= :def (:kind %)))))

(defn- definitions-by-namespace
  [definitions]
  (reduce (fn [index {:keys [ns name]}]
            (update index ns (fnil conj #{}) name))
          {}
          definitions))

(defn- definitions-by-key
  [definitions]
  (into {} (map (juxt definition-key identity) definitions)))

(defn- config-file-exists?
  [directory file-name]
  (.exists (io/file directory file-name)))

(defn- path-directory
  [path]
  (let [file (.getAbsoluteFile (io/file path))]
    (if (.isDirectory ^File file)
      file
      (.getParentFile ^File file))))

(defn- project-root-for-path
  [path]
  (some (fn [directory]
          (when (or (config-file-exists? directory "deps.edn")
                    (config-file-exists? directory "bb.edn"))
            (.getPath ^File directory)))
        (take-while some?
                    (iterate #(.getParentFile ^File %) (path-directory path)))))

(defn- project-roots
  [paths]
  (->> paths
       (map project-root-for-path)
       (remove nil?)
       distinct))

(defn- main-opts-entrypoints
  [main-opts]
  (loop [entrypoints #{}
         remaining (seq main-opts)]
    (if-not remaining
      entrypoints
      (let [opt (first remaining)
            arg (second remaining)]
        (cond
          (#{"-m" "--main"} opt)
          (recur (cond-> entrypoints
                   arg (conj [(symbol arg) '-main]))
                 (nnext remaining))

          :else (recur entrypoints (next remaining)))))))

(defn- deps-entrypoint-keys
  [project-root]
  (let [config (read-edn-file (str (io/file project-root "deps.edn")))]
    (->> (:aliases config)
         vals
         (mapcat (fn [alias-config]
                   (concat (main-opts-entrypoints (:main-opts alias-config))
                           (when-let [exec-fn (:exec-fn alias-config)]
                             [[(symbol (namespace exec-fn))
                               (symbol (name exec-fn))]]))))
         set)))

(defn- bb-task-requires
  [task-config]
  (->> (:requires task-config)
       (map parse-require-spec)
       (remove nil?)
       vec))

(defn- bb-entrypoint-keys
  [project-root definitions-index definitions-map]
  (let [config (read-edn-file (str (io/file project-root "bb.edn")))]
    (set
     (mapcat (fn [task-config]
               (let [task-requires (bb-task-requires task-config)]
                 (keep (fn [reference]
                         (let [resolved-reference (resolve-reference definitions-index
                                                                     {:ns nil :requires task-requires}
                                                                     reference)]
                           (when (contains? definitions-map resolved-reference)
                             resolved-reference)))
                       (collect-form #{} #{} (:task task-config)))))
             (vals (:tasks config))))))

(defn- entrypoint-definition-keys
  [paths definitions]
  (let [definitions-index (definitions-by-namespace definitions)
        definitions-map (definitions-by-key definitions)]
    (set
     (mapcat (fn [project-root]
               (concat (deps-entrypoint-keys project-root)
                       (bb-entrypoint-keys project-root definitions-index definitions-map)))
             (project-roots paths)))))

(defn- resolve-aliased-reference
  [requires symbol-namespace symbol-name]
  (some (fn [{:keys [lib alias]}]
          (when (= symbol-namespace (some-> alias name))
            [lib symbol-name]))
        requires))

(defn- resolve-referred-reference
  [requires reference]
  (some (fn [{:keys [lib refer]}]
          (when (contains? refer reference)
            [lib reference]))
        requires))

(defn- resolve-reference
  [definitions-index {:keys [ns requires]} reference]
  (let [symbol-namespace (namespace reference)
        symbol-name (some-> reference name symbol)]
    (cond
      symbol-namespace (or (resolve-aliased-reference requires symbol-namespace symbol-name)
                           [(symbol symbol-namespace) symbol-name])

      (contains? (get definitions-index ns #{}) reference) [ns reference]

      :else (resolve-referred-reference requires reference))))

(defn- used-definition-keys
  [files definitions root-definition-keys]
  (let [definitions-index (definitions-by-namespace definitions)
        definitions-map (definitions-by-key definitions)]
    (into root-definition-keys
          (->> files
               (mapcat (fn [file-info]
                         (mapcat (fn [entry]
                                   (keep (fn [reference]
                                           (let [resolved-reference (resolve-reference definitions-index file-info reference)
                                                 definition (get definitions-map resolved-reference)]
                                             (when (and definition
                                                        (not= (:id entry) (:id definition)))
                                               resolved-reference)))
                                         (:refs entry)))
                                 (:entries file-info))))))))

(defn- resolved-references
  [definitions-index file-info]
  (->> (:entries file-info)
       (mapcat :refs)
       (keep #(resolve-reference definitions-index file-info %))
       set))

(defn- used-namespaces
  [definitions used-keys]
  (->> definitions
       (filter #(contains? used-keys (definition-key %)))
       (map :ns)
       set))

(defn- used-private-definition?
  [entries definition]
  (some (fn [entry]
          (and (not= (:id entry) (:id definition))
               (some #(symbol-reference? % (:ns definition) (:name definition))
                     (:refs entry))))
        entries))

(defn- require-used?
  [resolved-refs {:keys [lib]}]
  (some #(= lib (first %)) resolved-refs))

(defn- unused-refer-findings
  [definitions-index {:keys [path ns requires] :as file-info}]
  (let [resolved-refs (resolved-references definitions-index file-info)]
    (->> requires
         (filter #(and (seq (:refer %))
                       (not (:refer-all? %))
                       (require-used? resolved-refs %)))
         (keep (fn [{:keys [line lib refer]}]
                 (let [used-refers (->> resolved-refs
                                        (filter #(= lib (first %)))
                                        (map second)
                                        set)
                       unused-refers (->> refer
                                          (remove used-refers)
                                          sort
                                          vec)]
                   (when (seq unused-refers)
                     {:type :unused-refer
                      :path path
                      :line line
                      :ns ns
                      :require lib
                      :refer unused-refers})))))))

(defn- unused-private-findings
  [{:keys [entries]}]
  (->> entries
       (filter :private?)
       (remove #(used-private-definition? entries %))
       (map (fn [{:keys [path line ns name]}]
              {:type :unused-private-var
               :path path
               :line line
               :ns ns
               :name name}))))

(defn- unreachable-entry-findings
  [{:keys [kind path ns form]}]
  (let [context {:path path :ns ns}
        op (when (seq? form) (first form))]
    (case kind
      :def (case op
             (def defonce) (:findings (analyze-unreachable-forms context (nnext form)))
             (defn defn- defmacro) (:findings (analyze-fn-declarations context (nnext form)))
             [])
      :form (:findings (analyze-unreachable-form context form))
      [])))

(defn- unused-public-findings
  [files root-definition-keys]
  (let [definitions (all-definitions files)
        used-keys (used-definition-keys files definitions root-definition-keys)]
    (->> definitions
         (remove :private?)
         (remove #(contains? used-keys (definition-key %)))
         (map (fn [{:keys [path line ns name]}]
                {:type :unused-public-var
                 :path path
                 :line line
                 :ns ns
                 :name name})))))

(defn- unused-namespace-findings
  [files root-definition-keys]
  (let [definitions (all-definitions files)
        used-keys (used-definition-keys files definitions root-definition-keys)
        live-namespaces (used-namespaces definitions used-keys)
        bare-required-namespaces (->> files
                                      (mapcat :requires)
                                      (filter #(and (:lib %)
                                                    (not (:alias %))
                                                    (not (seq (:refer %)))
                                                    (not (:refer-all? %))))
                                      (map :lib)
                                      set)
        root-namespaces (set (map first root-definition-keys))]
    (->> files
         (map (fn [{:keys [path ns]}]
                {:path path :ns ns}))
         distinct
         (remove #(or (contains? live-namespaces (:ns %))
                      (contains? bare-required-namespaces (:ns %))
                      (contains? root-namespaces (:ns %))))
         (map (fn [{:keys [path ns]}]
                {:type :unused-namespace
                 :path path
                 :line 1
                 :ns ns})))))

(defn- unused-require-findings
  [definitions-index {:keys [path ns requires] :as file-info}]
  (let [resolved-refs (resolved-references definitions-index file-info)]
    (->> requires
         (filter #(or (:alias %) (seq (:refer %))))
         (remove #(require-used? resolved-refs %))
         (map (fn [{:keys [line lib alias refer]}]
                (cond-> {:type :unused-require
                         :path path
                         :line line
                         :ns ns
                         :require lib}
                  alias (assoc :alias alias)
                  (seq refer) (assoc :refer (vec (sort refer)))))))))

(defn- collect-findings
  [paths files]
  (let [definitions (all-definitions files)
        root-definition-keys (entrypoint-definition-keys paths definitions)
        definitions-index (definitions-by-namespace definitions)]
    (->> (concat (unused-namespace-findings files root-definition-keys)
                 (unused-public-findings files root-definition-keys)
                (mapcat (fn [file-info]
                          (concat (mapcat unreachable-entry-findings (:entries file-info))
                                  (unused-private-findings file-info)
                                  (unused-refer-findings definitions-index file-info)
                                  (unused-require-findings definitions-index file-info)))
                        files))
         (sort-by (juxt :path :line :type #(str (:name %) (:require %))))
         vec)))

(defn- format-finding
  [{:keys [type path line ns name require alias refer form branch]}]
  (case type
    :unused-namespace (str path ":" line " unused namespace " ns)
    :unreachable-branch (str path ":" line " unreachable branch in " form " " branch)
    :unreachable-expression (str path ":" line " unreachable expression")
    :unused-private-var (str path ":" line " unused private var " ns "/" name)
    :unused-public-var (str path ":" line " unused public var " ns "/" name)
    :unused-refer (str path ":" line " unused refer " require " " (pr-str refer))
    :unused-require (str path ":" line " unused require " require
                         (when alias (str " as " alias))
                         (when (seq refer) (str " refer " (pr-str refer))))))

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
   (let [resolved-options (merge default-options options)
         files (mapv index-file (scan-source-files (:paths resolved-options)))]
     {:status :ok
      :paths (:paths resolved-options)
      :findings (collect-findings (:paths resolved-options) files)})))

(defn- print-text
  [result]
  (if (seq (:findings result))
    (println (str/join "\n" (map format-finding (:findings result))))
    (println "No findings.")))

(defn -main
  [& args]
  (let [options (parse-args args)]
    (if (:help options)
      (println usage)
      (let [result (analyze options)]
        (case (:format options)
          :edn (prn result)
          :text (print-text result))))))
