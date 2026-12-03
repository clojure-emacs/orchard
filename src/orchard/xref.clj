(ns orchard.xref
  "Utilities for finding function dependencies and
  references."
  {:added "0.5"}
  (:require
   [clojure.java.io :as io]
   [clojure.set :as set]
   [clojure.string :as str]
   [orchard.query :as q])
  (:import (clojure.lang LineNumberingPushbackReader MultiFn)
           (java.io StringReader)
           (java.lang.ref Reference)
           (java.lang.reflect Modifier)
           (java.util.function BiConsumer)))

(defn- var->fn [var-ref]
  (let [{:keys [test]} (meta var-ref)]
    (if (fn? test)
      test ;; for deftests, :test metadata contains the actual test implementation, with all the interesting contents.
      (var-get var-ref))))

(defn- to-fns
  "Return the functions whose code makes up `thing`, which can be a function
  value, a var or a symbol: the function itself or, for a multimethod, its
  methods and its dispatch function."
  [thing]
  (let [f (cond
            (var? thing) (var->fn thing)
            (symbol? thing) (var->fn (find-var thing))
            (or (fn? thing) (instance? MultiFn thing)) thing)]
    (cond
      (instance? MultiFn f) (filter fn? (cons (.dispatchFn ^MultiFn f) (vals (methods f))))
      (some? f) [f])))

(defn fn-deps-class
  "Returns a set with all the functions invoked by `v`.
  `v` can be a function class or a symbol."
  {:added "0.9"}
  [v]
  (let [^Class v (cond (class? v) v
                       (symbol? v) (resolve v))]
    (when (class? v) ;; maybe a non-class was resolved
      (into #{} (keep (fn [^java.lang.reflect.Field f]
                        (when (and (identical? clojure.lang.Var (.getType f))
                                   (Modifier/isPublic (.getModifiers f))
                                   (Modifier/isStatic (.getModifiers f))
                                   (str/starts-with? (.getName f) "const__"))
                          (.get f nil))))
            (.getDeclaredFields v)))))

(def ^:private ^java.util.concurrent.ConcurrentHashMap class-cache
  "Reference to Clojures class cache.
   This holds of classes compiled by the Clojure compiler,
   one class per function and one per repl eval.
   This field is package private, so it has to be set to
   accessible otherwise an IllegalAccess exception would
   be thrown."
  (let [classCache* (.getDeclaredField clojure.lang.DynamicClassLoader "classCache")]
    (.setAccessible classCache* true)
    (.get classCache* clojure.lang.DynamicClassLoader)))

(defn- owned-by?
  "True if the class named `class-name` is the function class `fn-class-name` or
  one of the classes nested in it. The compiler names those after the
  surrounding function class, followed by a `$`."
  [^String class-name ^String fn-class-name]
  (and (str/starts-with? class-name fn-class-name)
       (or (= (count class-name) (count fn-class-name))
           (= \$ (.charAt class-name (count fn-class-name))))))

(defn fn-deps
  "Returns a set with all the functions invoked inside `v` or any contained anonymous functions.
  `v` can be a function value, a var or a symbol. For a multimethod, that's
  the functions its methods and its dispatch function invoke.
   If a function was defined multiple times, old lambda deps will
   be returned.
   This does not return functions marked with meta :inline like `+`
   since they are already compiled away at this point."
  {:added "0.5"}
  [v]
  (when-let [fns (seq (to-fns v))]
    (let [f-class-names (mapv #(.getName (class %)) fns)
          deps (volatile! {})
          _ (.forEach
             class-cache
             (reify BiConsumer
               (accept [_ k v]
                 ;; A loop, as this runs for every loaded class and `some`
                 ;; would allocate each time.
                 (loop [i 0]
                   (when (< i (count f-class-names))
                     (let [owner (nth f-class-names i)]
                       (if (owned-by? k owner)
                         (vswap! deps update owner (fnil into #{})
                                 (fn-deps-class (.get ^Reference v)))
                         (recur (inc i)))))))))
          result (into #{}
                       (mapcat (fn [f]
                                 ;; if there's no deps the class is most likely
                                 ;; AoT compiled, try to access it directly
                                 (or (not-empty (get @deps (.getName (class f))))
                                     (fn-deps-class (class f)))))
                       fns)]
      ;; Re-resolve all vars to pick up the freshest. This is important because
      ;; there can be two seemingly equal #'foo.bar/baz var objects in the
      ;; result. That can happen as one re-evaluates code and the old var hasn't
      ;; been GC'd yet.
      (into #{} (map (comp resolve symbol)) result))))

(defn fn-transitive-deps
  "Returns a set with all the functions invoked inside `v` or inside those functions.
  `v` can be a function value, a var or a symbol."
  {:added "0.9"}
  [v]
  (let [deps (fn-deps v)]
    (loop [checked #{}
           to-check (into [] deps)
           deps deps]
      (if (empty? to-check)
        deps
        (let [[current & remaining] to-check
              new-deps (fn-deps current)]
          (recur (conj checked current)
                 (into (vec remaining) (remove checked new-deps))
                 (set/union deps new-deps)))))))

(defn- fn->sym
  "Convert a function value `f` to symbol."
  [f]
  (symbol (Compiler/demunge (.getName ^Class (type f)))))

(defn- as-var
  "Convert `thing` to a var."
  [thing]
  (cond
    (var? thing) thing
    (symbol? thing) (find-var thing)
    (fn? thing) (find-var (fn->sym thing))))

(defn fn-refs
  "Find all functions that refer `var`.
  `var` can be a function value, a var or a symbol."
  {:added "0.5"}
  [var]
  (let [var (as-var var)
        all-vars (doall (q/vars {:ns-query {:project? true} :private? true}))]
    (filterv (fn [v2] (contains? (fn-deps v2) var)) all-vars)))

;;; Protocol and multimethod implementations

(defn- cached-classes
  "Return the classes currently held in Clojure's `DynamicClassLoader` cache."
  []
  (let [acc (volatile! (transient []))]
    (.forEach class-cache
              (reify BiConsumer
                (accept [_ _k v]
                  (when-let [c (.get ^Reference v)]
                    (when (class? c)
                      (vswap! acc conj! c))))))
    (persistent! @acc)))

(defn- class->location
  "Best-effort source location for the Clojure type named `class-name`.
  Records and types expose a `->Name` factory var that carries :file/:line; we
  go through it because the class object itself doesn't keep that metadata.
  Returns a map with :file/:line/:column, or nil for Java classes and the like."
  [^String class-name]
  (when-let [dot (str/last-index-of class-name ".")]
    (let [ns-part (clojure.lang.Compiler/demunge (subs class-name 0 dot))
          tname (subs class-name (inc dot))
          factory (try (resolve (symbol ns-part (str "->" tname)))
                       (catch Throwable _ nil))]
      (when factory
        (not-empty (select-keys (meta factory) [:file :line :column]))))))

(defn protocol-impls
  "Return the implementations of protocol `p` (a protocol var or its value).
  Covers both `extend`/`extend-type`/`extend-protocol` targets and inline
  `defrecord`/`deftype` implementers - the latter found by scanning loaded
  classes for the protocol's generated interface.  Each entry is a map with
  :name and, when resolvable, :file/:line/:column.  Only loaded code is visible."
  {:added "0.43"}
  [p]
  (let [proto (if (var? p) (deref p) p)
        ^Class iface (:on-interface proto)
        extend-names (keep #(when (class? %) (.getName ^Class %))
                           (extenders proto))
        inline-names (keep (fn [^Class c]
                             (let [n (.getName c)]
                               (when (and (not (identical? c iface))
                                          (not (str/starts-with? n "compile__stub."))
                                          ;; skip reify/anonymous classes
                                          (not (str/includes? n "$"))
                                          (.isAssignableFrom iface c))
                                 n)))
                           (cached-classes))]
    (->> (distinct (concat extend-names inline-names))
         (map (fn [n] (merge {:name n} (class->location n))))
         (sort-by :name)
         vec)))

(defn multimethod-dispatch-values
  "Return the dispatch values of multimethod `m` (a var or a `MultiFn`).
  Each value is rendered with `pr-str`.  `multimethod-impls` returns them with
  the source locations of their methods, and this may go away in its favor."
  {:added "0.43"}
  [m]
  (let [mf (if (var? m) (deref m) m)]
    (->> (methods mf) keys (map pr-str) sort vec)))

(defn- defining-ns
  "The namespace that the function `f` was compiled in, going by the name of
  its class, or nil if it's gone."
  [f]
  (let [class-name (.getName (class f))
        i (.indexOf class-name "$")]
    (when (pos? i)
      (find-ns (symbol (Compiler/demunge (subs class-name 0 i)))))))

(defn- ns-source-files
  "The source files of namespace object `ns`, as the `:file` metadata of its
  vars has them. A namespace can span several, like `clojure.core` does."
  [ns]
  (distinct (keep (comp :file meta) (vals (ns-interns ns)))))

(defn- read-source-forms
  "Read the forms of source `file` (a resource name or a path) as code of
  namespace object `ns`, evaluating nothing. Returns the forms up to the first
  one that can't be read, and nil if there's no such file or it doesn't
  mention `word`, which saves reading most files."
  [ns ^String file ^String word]
  (when-let [source (or (io/resource file)
                        (let [f (io/file file)]
                          (when (.isFile f) f)))]
    (let [text (slurp source)]
      (when (str/includes? text word)
        (with-open [reader (LineNumberingPushbackReader. (StringReader. text))]
          (binding [*ns* ns ; for ::keywords
                    *read-eval* false
                    ;; Only #inst and #uuid get read, by `default-data-readers`.
                    *data-readers* {}
                    *default-data-reader-fn* tagged-literal]
            (loop [forms []]
              (let [form (try (read {:read-cond :allow, :eof ::eof} reader)
                              (catch Exception _ ::eof)
                              ;; from something nested very deep
                              (catch StackOverflowError _ ::eof))]
                (if (identical? ::eof form)
                  forms
                  (recur (conj forms form)))))))))))

(defn- safe-resolve [ns sym]
  (try (ns-resolve ns sym)
       (catch Exception _)
       ;; from a class that doesn't load
       (catch LinkageError _)))

(defn- defmethod-forms
  "The `defmethod` forms of multimethod var `mm-var` in `form`, read in
  namespace object `ns`, at any depth short of a `comment` or a quoted form."
  [ns mm-var form]
  (filter (fn [x]
            (and (seq? x)
                 (symbol? (first x))
                 (= "defmethod" (name (first x)))
                 (nnext x)
                 (= #'clojure.core/defmethod (safe-resolve ns (first x)))
                 (= mm-var (safe-resolve ns (second x)))))
          (tree-seq #(and (coll? %)
                          (not (and (seq? %) ('#{comment quote} (first %)))))
                    seq
                    form)))

(defn- written-dispatch-value
  "The dispatch value that `form`, the one a `defmethod` in namespace object
  `ns` was written with, most likely evaluates to: what's quoted, the class a
  symbol names, and anything else as it is. Nothing gets evaluated, so a
  computed value isn't found."
  [ns form]
  (cond
    (and (seq? form) (= 'quote (first form))) (second form)
    (symbol? form) (let [resolved (safe-resolve ns form)]
                     (if (class? resolved) resolved form))
    (vector? form) (mapv #(written-dispatch-value ns %) form)
    :else form))

(defn- defmethod-locations
  "Map the dispatch values of the methods that namespace object `ns` wrote for
  multimethod var `mm-var` to the :file, :line and :column of their
  `defmethod` forms."
  [ns mm-var]
  (into {}
        (for [file (ns-source-files ns)
              form (read-source-forms ns file (name (symbol mm-var)))
              method (defmethod-forms ns mm-var form)]
          [(written-dispatch-value ns (nth method 2))
           (assoc (select-keys (meta method) [:line :column]) :file file)])))

(defn multimethod-impls
  "Return the methods of the multimethod var `m`, as maps with the
  :dispatch-value, rendered with `pr-str`, and the :file, :line and :column of
  its `defmethod`, sorted by dispatch value.

  Methods don't keep their location, so it comes from reading the sources of
  the namespaces that defined them, and is left out of a method that wasn't
  written as a `defmethod` with a literal dispatch value: one defined in a
  loop, by another macro, with `.addMethod`, or at the REPL only."
  {:added "0.49"}
  [m]
  (let [locations (memoize (fn [ns]
                             (try (defmethod-locations ns m)
                                  (catch Exception _))))]
    (->> (methods @m)
         (map (fn [[k f]]
                (merge {:dispatch-value (pr-str k)}
                       (some-> (defining-ns f) locations (get k)))))
         (sort-by :dispatch-value)
         vec)))

(defn- protocol-map?
  "True when `val` is a protocol map.
  Defensive: a keyword lookup on a sorted map with non-keyword keys throws, so
  guard the access - any var in any loaded namespace can hold such a value."
  [val]
  (and (map? val)
       (try (some? (:on-interface val)) (catch Exception _ false))))

(defn- loaded-protocols
  "Return a seq of [protocol-var protocol-map] for every loaded protocol."
  []
  (for [ns (all-ns)
        [_ v] (ns-publics ns)
        :let [val (try (deref v) (catch Throwable _ nil))]
        :when (protocol-map? val)]
    [v val]))

(defn type-protocols
  "Return the protocol vars implemented by class `c`.
  Covers both `extend`/`extend-type`/`extend-protocol` and inline
  `defrecord`/`deftype` implementations.  Only loaded code is visible."
  {:added "0.43"}
  [c]
  (when (class? c)
    (vec (for [[v proto] (loaded-protocols)
               :when (or (extends? proto c)
                         (.isAssignableFrom ^Class (:on-interface proto) ^Class c))]
           v))))

(defn protocols-with-method
  "Return the protocol vars declaring a method named `method-name` (a string).
  Only loaded code is visible."
  {:added "0.43"}
  [method-name]
  (vec (for [[v proto] (loaded-protocols)
             :when (some #(= method-name (name %)) (keys (:sigs proto)))]
         v)))
