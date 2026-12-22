(ns orchard.eldoc
  "Some helper functions to support eldoc-like functionality
  in editors."
  {:author "Bozhidar Batsov"}
  (:require
   [clojure.string :as str]))

(defn- well-formed-arglists
  "The `arglists` that are lists of arguments. The metadata of a var is
  whatever its author put there, so it can be anything: a single arglist, a
  string, the arglists still quoted."
  [arglists]
  (let [arglists (if (and (seq? arglists) (= 'quote (first arglists)))
                   (second arglists)
                   arglists)]
    (when (sequential? arglists)
      (filter sequential? arglists))))

(defn- extract-arglists
  [info]
  (cond
    (:special-form info) (->> (:forms info)
                              ;; :forms contains a vector of sequences or symbols
                              ;; which we have to convert the format employed by :arglists
                              (map #(if (coll? %) (vec %) (vector %))))
    (:candidates info) (->> (:candidates info)
                            vals
                            (mapcat :arglists)
                            distinct
                            (sort-by count))
    :else (well-formed-arglists (:arglists info))))

(defn- format-arglists [raw-arglists]
  (map #(mapv str %) raw-arglists))

(defn- extract-ns-or-class
  [{:keys [ns class candidates]}]
  (cond
    ns {:ns (str ns)}
    class {:class [(str class)]}
    candidates {:class (map key candidates)}))

(defn- extract-name-or-member
  [{:keys [name member candidates]}]
  (cond
    name {:name (str name)}
    member {:member (str member)}
    candidates {:member (->> candidates vals (map :member) first str)}))

(defn- java-field?
  "True if `info` describes a Java field. A field has no argument types, while
  a method has a vector of them, even when it takes no arguments."
  [info]
  (and (:member info) (not (:argtypes info))))

(defn- extract-eldoc
  [info]
  (if-let [arglists (when-not (java-field? info)
                      (seq (-> info extract-arglists format-arglists)))]
    {:eldoc arglists
     :type (cond
             (:special-form info) "special-form"
             (:macro info) "macro"
             :else "function")}
    {:type "variable"}))

(defn eldoc
  "Generate an eldoc from `info`.

  The result is a map featuring:

  * :ns or :class - depending on whether we're dealing with Clojure or Java symbol
  * :name or :member - depending on whether we're dealing with Clojure or Java symbol
  * :eldoc - a list of type signatures suitable to be displayed by Emacs's eldoc
  * :type - the type of the symbol (e.g. function, variable, special-form)
  * :docstring

  See `orchard.info/info` for the structure of the `info`."
  [info]
  (merge (extract-ns-or-class info)
         (extract-name-or-member info)
         (extract-eldoc info)
         {:docstring (:doc info)}))

;;; ## Signature
;;
;; What `eldoc` returns grew by accretion: a class is a list where a
;; namespace is a string, a member doesn't say whether it's static, and the
;; overloads of a Java method can't be told apart. `signature` is the same
;; information in one shape for vars and Java members alike.

(defn- simple-type
  "The name of the type `t` without its package, `this` being untyped."
  [t]
  (if (or (nil? t) (= 'this t))
    ""
    ;; An array type comes as either `char[]` or `char<>`.
    (-> (last (.split (str t) "\\."))
        (str/replace "<>" "[]"))))

(defn- member-kind
  [{:keys [class member modifiers] :as info}]
  (let [static? (contains? modifiers :static)]
    (cond
      (= class member) "constructor"
      (java-field? info) (if static? "static-field" "field")
      :else (if static? "static-method" "method"))))

(defn- callable?
  "Whether Clojure code can call the Java member `info`, going by its
  modifiers where it has them."
  [{:keys [modifiers] :as info}]
  (or (not (contains? info :modifiers))
      (some modifiers [:public :protected])))

(defn- member-arglists
  "The arglists of the Java member `info` paired with the types of their
  arguments, as `[arglist argtypes]`. One that can't be called, like the
  private constructor of `Math`, has none."
  [{:keys [arglists arglists-types] :as info}]
  (when (and (callable? info) (not (java-field? info)))
    (map (fn [arglist types]
           (let [types (take (count arglist) (concat types (repeat nil)))]
             ;; Without the sources of the class the arguments are named
             ;; by their types, which is no type next to a name then.
             [(mapv #(if (and (= %1 %2) (not= 'this %1)) (simple-type %1) (str %1))
                    arglist types)
              (mapv #(if (= %1 %2) "" (simple-type %2)) arglist types)]))
         arglists
         (concat arglists-types (repeat nil)))))

(defn- distinct-arglists
  "Drop from `arglists`, pairs of an arglist and its types, the ones that
  take what an earlier one does: classes name the arguments of a method they
  share as they please."
  [arglists]
  (->> arglists
       (reduce (fn [[seen kept] [names types :as arglist]]
                 (let [k (if (some seq types) types names)]
                   (if (seen k)
                     [seen kept]
                     [(conj seen k) (conj kept arglist)])))
               [#{} []])
       second))

(defn- member-signature
  "The signature of what one or more classes call `member`, `infos` being
  the info of each."
  [infos]
  (let [classes (map (comp str :class) infos)
        arglists (->> (mapcat member-arglists infos)
                      distinct-arglists
                      (sort-by (comp count first)))
        kinds (distinct (map member-kind infos))
        {:keys [class member doc]} (first infos)]
    (cond-> {:name (if (= class member)
                     (simple-type class)
                     (str member))
             ;; The classes may disagree, a field here and a method there.
             :kind (if (next kinds) "method" (first kinds))}
      true (merge (if (next classes)
                    {:classes classes}
                    {:class (first classes)}))
      (seq arglists) (assoc :arglists (map first arglists)
                            :argtypes (map second arglists))
      (and doc (not (next classes))) (assoc :doc doc))))

(def ^:private clause-arglists
  "The arguments of the clauses of `try`, whose info is that of `try`."
  '{catch [[classname name expr*]]
    finally [[expr*]]})

(defn- var-signature
  [{:keys [ns name special-form macro forms arglists doc] :as info}]
  (let [arglists (cond
                   (not special-form) (well-formed-arglists arglists)
                   (clause-arglists name) (clause-arglists name)
                   :else (map (fn [form]
                                (let [form (if (coll? form) form [form])]
                                  ;; A form starts with the name of the special
                                  ;; form, which the name says already.
                                  (cond->> form (= name (first form)) rest)))
                              forms))]
    (cond-> {:name (str name)
             :kind (cond
                     special-form "special-form"
                     (seq arglists) (if macro "macro" "function")
                     (:class info) "class"
                     (= ns name) "namespace"
                     :else "variable")}
      ns (assoc :ns (str ns))
      (:class info) (assoc :class (str (:class info)))
      (seq arglists) (assoc :arglists (->> arglists
                                           (map #(mapv str %))
                                           (sort-by count)))
      doc (assoc :doc doc))))

(defn signature
  "What an editor shows of `info` while its user types a call.

  The result is a map featuring:

  * :name - of the var, special form, class or Java member
  * :ns - of a var
  * :class - of a Java member, or :classes where `info` is of a member that
    more than one class has, with nothing to tell which one is meant
  * :kind - one of function, macro, special-form, variable, namespace,
    class, method, static-method, field, static-field and constructor
  * :arglists - the argument lists, each a list of strings, the shortest
    first; absent where there's nothing to call
  * :argtypes - for a Java member, the types of the arguments of each of
    :arglists, with an empty string where there's none to tell
  * :doc

  See `orchard.info/info` for the structure of the `info`. Without one
  there's no signature."
  [info]
  (cond
    (:candidates info) (member-signature (vals (:candidates info)))
    (:member info) (member-signature [info])
    (:name info) (var-signature info)))

(defn datomic-query
  "Return a map with :inputs for a Datomic query's :in clause, formatted for eldoc display."
  [ns sym]
  (let [ns (read-string ns)
        sym (read-string sym)
        query (if (symbol? sym)
                (deref (ns-resolve ns sym))
                (eval sym))
        inputs (if (map? query)
                 ;; query as map
                 (or (:in query) "$")
                 ;; query as vector
                 (let [partitioned (partition-by keyword? query)
                       index (.indexOf ^clojure.lang.LazySeq partitioned '(:in))]
                   (if (= index -1)
                     "$"
                     (nth partitioned (+ 1 index)))))]
    {:inputs (format-arglists [inputs])}))
