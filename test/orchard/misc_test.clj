(ns orchard.misc-test
  (:require
   [clojure.test :as test :refer [deftest is testing]]
   [orchard.misc :as misc]))

(deftest as-sym-test
  (is (= nil (misc/as-sym nil)))
  (is (= nil (misc/as-sym 1)))
  (is (= nil (misc/as-sym '())))
  (is (= nil (misc/as-sym [])))
  (is (= nil (misc/as-sym {})))
  (is (= nil (misc/as-sym :WAT)))
  (is (= 'WAT (misc/as-sym "WAT")))
  (is (= 'WAT (misc/as-sym 'WAT))))

(deftest parse-java-version-test
  (is (= (misc/parse-java-version "1.8.0") 8))
  (is (= (misc/parse-java-version "11") 11))
  (is (= (misc/parse-java-version "14") 14)))

(deftest macros-suffix-add-remove-test
  (testing "add-ns-macros"
    (is (nil? (misc/add-ns-macros nil)))
    (is (= 'mount.tools.macro$macros (misc/add-ns-macros 'mount.tools.macro))))

  (testing "remove-macros"
    (is (nil? (misc/remove-macros nil)) "it should return nil if input is nil")
    (is (= 'mount.tools.macro (misc/remove-macros 'mount.tools.macro)) "it should not change the input if no $macros")
    (is (= 'cljs.core.async/go (misc/remove-macros 'cljs.core.async$macros/go)) "it should remove $macros from a namespaced var")
    (is (= 'mount.tools.macro (misc/remove-macros 'mount.tools.macro$macros)) "it should remove $macros from a namespace")))

(deftest name-sym-test
  (is (nil? (misc/name-sym nil)))
  (is (= 'unqualified (misc/name-sym 'unqualified)))
  (is (= 'sym (misc/name-sym 'qualified/sym))))

(deftest namespace-sym-test
  (is (nil? (misc/namespace-sym nil)))
  (is (= 'unqualified (misc/namespace-sym 'unqualified)))
  (is (= 'qualified (misc/namespace-sym 'qualified/sym))))

(deftest file-ext?-test
  (is (misc/file-ext? (.toURL (java.net.URI. "file:/tmp/foo.jar")) ".jar"))
  (is (not (misc/file-ext? (.toURL (java.net.URI. "file:/tmp/foo.war")) ".jar")))
  (is (not (misc/file-ext? (.toURL (java.net.URI. "jar:file:/tmp/foo.jar!/BOOT-INF/lib/test.jar")) ".jar"))))

(deftest directory?-test
  (is (misc/directory? (.toURL (.toURI (java.io.File. ""))))))

(deftest call-when-resolved-test
  (let [f (misc/call-when-resolved 'clojure.core/identity)]
    (is (= 1 (f 1))))
  (let [f (misc/call-when-resolved 'com.example/unknown)]
    (is (nil? (f 1)))))
