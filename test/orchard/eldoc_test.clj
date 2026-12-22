(ns orchard.eldoc-test
  (:require
   [clojure.test :refer [deftest testing]]
   [matcher-combinators.matchers :as mc]
   [orchard.eldoc :as eldoc]
   [orchard.info :as info]
   [orchard.misc :as misc]
   [orchard.test.util :as util :refer [is+]]))

(def ^:private argnames?
  "Whether the arguments of the JDK's methods have their names, which come
  from its sources."
  (and (>= misc/java-api-version 11) util/jdk-sources-present?))

(deftest eldoc-test
  (testing "arglist extraction"
    (is+ {:eldoc '(["x"] ["x" "y"])}
         (eldoc/eldoc {:arglists '([x] [x y])}))
    (is+ {:eldoc '([] ["x"] ["x" "y" "z"])}
         (eldoc/eldoc {:candidates '{X {:arglists ([x])}
                                     Y {:arglists ([x] [x y z])}
                                     Z {:arglists ([])}}}))
    (is+ {:eldoc '([".instanceMember" "instance" "args*"]
                   [".instanceMember" "Classname" "args*"]
                   ["Classname/staticMethod" "args*"]
                   ["Classname/staticField"])}
         (eldoc/eldoc {:forms ['(.instanceMember instance args*)
                               '(.instanceMember Classname args*)
                               '(Classname/staticMethod args*)
                               'Classname/staticField]
                       :special-form true}))

    ;; sanity checks and special cases
    (is+ {:eldoc some?} (eldoc/eldoc (info/info 'clojure.core 'map)))
    (is+ {:eldoc some?} (eldoc/eldoc (info/info 'clojure.core '.toString)))
    (is+ {:eldoc some?} (eldoc/eldoc (info/info 'clojure.core '.)))
    (is+ {:eldoc mc/absent} (eldoc/eldoc (info/info 'clojure.core 'non-existing))))

  (testing "Clojure result structure"
    (is+ {:ns some?
          :name some?
          :type some?
          :eldoc some?
          :docstring some?}
         (eldoc/eldoc (info/info 'clojure.core 'map))))

  (testing "Clojure special form"
    (is+ {:type "special-form"}
         (eldoc/eldoc (info/info 'clojure.core 'if))))

  (testing "Clojure macro"
    (is+ {:type "macro"}
         (eldoc/eldoc (info/info 'clojure.core 'when))))

  (testing "Clojure function"
    (is+ {:type "function"}
         (eldoc/eldoc (info/info 'clojure.core 'inc))))

  (testing "Java result structure"
    (is+ {:class some?
          :member some?
          :type some?
          :eldoc some?}
         (eldoc/eldoc (info/info-java 'java.lang.String 'toLowerCase))))

  (testing "Java method without arguments"
    (is+ {:type "function"
          :eldoc [["this"]]}
         (eldoc/eldoc (info/info-java 'java.lang.String 'isEmpty))))

  (testing "Java field"
    (is+ {:class ["java.lang.Math"]
          :member "PI"
          :type "variable"
          :eldoc mc/absent}
         (eldoc/eldoc (info/info-java 'java.lang.Math 'PI)))))

;;;; eldoc datomic query
(deftest signature-test
  (testing "a function, its arglists the shortest first"
    (is+ {:ns "clojure.core"
          :name "map"
          :kind "function"
          :arglists (mc/prefix [["f"] ["f" "coll"]])
          :argtypes mc/absent
          :doc string?}
         (eldoc/signature (info/info 'clojure.core 'map)))
    (is+ {:arglists [["x"] ["x" "y"] ["x" "y" "&" "more"]]}
         (eldoc/signature {:name 'f :arglists '([x y & more] [x] [x y])})))

  (testing "a macro and a variable"
    (is+ {:kind "macro"} (eldoc/signature (info/info 'clojure.core 'when)))
    (is+ {:kind "variable" :arglists mc/absent}
         (eldoc/signature (info/info 'clojure.core '*out*))))

  (testing "a special form, without its name in the arglists"
    (is+ {:name "try"
          :kind "special-form"
          :ns mc/absent
          :arglists [["expr*" "catch-clause*" "finally-clause?"]]}
         (eldoc/signature (info/info 'clojure.core 'try)))
    (is+ {:name "catch"
          :kind "special-form"
          :arglists [["classname" "name" "expr*"]]}
         (eldoc/signature (info/info 'clojure.core 'catch)))
    (is+ {:name "finally"
          :arglists [["expr*"]]}
         (eldoc/signature (info/info 'clojure.core 'finally)))
    (is+ {:arglists (mc/embeds [["Classname/staticMethod" "args*"]])}
         (eldoc/signature (info/info 'clojure.core '.))))

  (testing "a static method, with the types that tell its overloads apart"
    (is+ {:class "java.lang.Integer"
          :classes mc/absent
          :name "parseInt"
          :kind "static-method"
          :arglists (if argnames?
                      (mc/prefix [["s"] ["s" "radix"]])
                      (mc/prefix [["String"] ["String" "int"]]))
          :argtypes (if argnames?
                      (mc/prefix [["String"] ["String" "int"]])
                      (mc/prefix [[""] ["" ""]]))}
         (eldoc/signature (info/info-java 'java.lang.Integer 'parseInt))))

  (testing "an instance method, called on an untyped this"
    (is+ {:kind "method"
          :arglists (if argnames?
                      [["this" "beginIndex"] ["this" "beginIndex" "endIndex"]]
                      [["this" "int"] ["this" "int" "int"]])
          :argtypes (if argnames?
                      [["" "int"] ["" "int" "int"]]
                      [["" ""] ["" "" ""]])}
         (eldoc/signature (info/info-java 'java.lang.String 'substring))))

  (testing "fields"
    (is+ {:name "MAX_VALUE" :kind "static-field" :arglists mc/absent}
         (eldoc/signature (info/info-java 'java.lang.Integer 'MAX_VALUE))))

  (testing "a constructor, named after its class"
    (is+ {:class "java.lang.String"
          :name "String"
          :kind "constructor"
          :arglists (if argnames?
                      (mc/prefix [[] ["original"]])
                      (mc/prefix [[]]))
          :argtypes (mc/prefix [[]])}
         (eldoc/signature (info/info-java 'java.lang.String 'java.lang.String))))

  (testing "a constructor nothing can call, without arglists"
    (is+ {:class "java.lang.Math"
          :name "Math"
          :kind "constructor"
          :arglists mc/absent
          :argtypes mc/absent}
         (eldoc/signature (info/info-java 'java.lang.Math 'java.lang.Math))))

  (testing "a var whose arglists aren't lists of arguments"
    (is+ {:kind "function" :arglists [["x"]]}
         (eldoc/signature {:name 'f :arglists '([x] oops)}))
    (is+ {:kind "function" :arglists [["x"]]}
         (eldoc/signature {:name 'f :arglists '(quote ([x]))}))
    (doseq [arglists ['(a b) "([x])" 42 '[x]]]
      (is+ {:kind "variable" :arglists mc/absent}
           (eldoc/signature {:name 'f :arglists arglists}))
      (is+ {:type "variable" :eldoc mc/absent}
           (eldoc/eldoc {:name 'f :ns 'user :arglists arglists}))))

  (testing "nothing, a namespace"
    (is+ nil (eldoc/signature nil))
    (is+ nil (eldoc/signature (info/info 'clojure.core 'no-such-thing)))
    (is+ {:name "clojure.string" :kind "namespace"}
         (eldoc/signature (info/info 'clojure.core 'clojure.string))))

  (testing "arguments named by their types, for want of the sources"
    (is+ {:arglists [["this" "Object"]]
          :argtypes [["" ""]]}
         (eldoc/signature {:class 'user.R :member 'valAt :argtypes '[java.lang.Object]
                           :arglists '[[this java.lang.Object]]
                           :arglists-types '[[this java.lang.Object]]})))

  (testing "a method that classes name the arguments of differently, once"
    (is+ {:arglists [["this" "csq"]]
          :argtypes [["" "CharSequence"]]}
         (eldoc/signature {:candidates
                           {'A {:class 'A :member 'append :argtypes '[java.lang.CharSequence]
                                :arglists '[[this csq]]
                                :arglists-types '[[this java.lang.CharSequence]]}
                            'B {:class 'B :member 'append :argtypes '[java.lang.CharSequence]
                                :arglists '[[this s]]
                                :arglists-types '[[this java.lang.CharSequence]]}}})))

  (testing "a class"
    (is+ {:class "java.lang.String" :name "String" :kind "class"}
         (eldoc/signature (info/info 'clojure.core 'String))))

  (testing "a member of more than one class"
    (is+ {:classes (mc/embeds ["java.lang.String" "java.lang.StringBuilder"])
          :class mc/absent
          :name "length"
          :kind "method"
          :arglists [["this"]]}
         (eldoc/signature (info/info 'clojure.core '.length)))))

(def testing-datomic-query '[:find ?x
                             :in $ ?name
                             :where
                             [?x :person/name ?name]])

(deftest datomic-query-test
  (testing "eldoc of inline datomic query"
    (is+ {:inputs '(["$" "%" "?person-id"])}
         (eldoc/datomic-query "user" "'[:find ?x :in $ % ?person-id]")))

  (testing "eldoc of inline datomic query as map"
    (is+ {:inputs '(["$" "%" "?person-id"])}
         (eldoc/datomic-query "user" "'{:find [?x] :in [$ % ?person-id]}")))

  (testing "eldoc of datomic query defined as symbol"
    (is+ {:inputs '(["$" "?name"])}
         (eldoc/datomic-query "orchard.eldoc-test" "testing-datomic-query")))

  (testing "eldoc of inline datomic query without :in"
    (is+ {:inputs '(["$"])}
         (eldoc/datomic-query "user" "'[:find ?x]")))

  (testing "eldoc of inline datomic query as map without :in"
    (is+ {:inputs '(["$"])}
         (eldoc/datomic-query "user" "'{:find ?x}"))))
