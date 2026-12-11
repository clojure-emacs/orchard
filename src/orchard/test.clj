(ns orchard.test
  "Run `clojure.test` tests and collect structured results.

  The smallest unit of execution is the var (as created by `deftest`), which
  runs all the assertions defined within it. Results are indexed by namespace,
  var and assertion index within the var, and failures and errors carry
  pretty-printed expected/actual values, so a client can render them without
  evaluating anything else.

  The report says where each var that ran is defined, under `:locations`, by
  namespace and var as the results are: a map of `:file`, a URL when the file
  is found and the path the var has otherwise, and `:line`.

  An error thrown by a fixture or a `test-ns-hook` is filed under the name of
  the fixture or the hook, and has `:outside-test true`, since the tests it
  was to run didn't.

  Pass an `:on-event` function in the options of `run-var-query` or
  `run-namespaces` to be told about progress while the run is under way,
  instead of only getting the report at the end. It's called on the thread
  running the tests with one of:

  - `{:type :begin-ns, :ns ns-sym}` before a namespace's tests run.
  - `{:type :end-var, :ns ns-sym, :var var-sym, :results [...], :summary {...}}`
    after a test var completes, or a fixture or `test-ns-hook` throws.
    `:results` holds that var's assertion results and `:summary` the running
    totals of the run. It has the `:file` and `:line` the var is defined at
    too, when the var says.
  - `{:type :end-ns, :ns ns-sym, :elapsed-time {...}}` after a namespace's
    tests have run."
  {:added "0.45"}
  (:require
   [clojure.pprint :as pp]
   [clojure.string :as str]
   [clojure.test :as test]
   [clojure.walk :as walk]
   [orchard.info :as info]
   [orchard.meta :as m]
   [orchard.query :as query]
   [orchard.stacktrace :as stacktrace]))

;;; ## Test Results
;;
;; `clojure.test` allows extensible test reporting by rebinding the `report`
;; function. The implementation below does this to capture report events in the
;; atom bound to `*current-report*`.

(def ^:dynamic *current-report*
  "An atom holding the results of the test run in progress. Each run binds its
  own, so runs on different threads don't mix up their results."
  nil)

(def ^:dynamic *on-event*
  "The `:on-event` function of the run in progress, if any."
  nil)

(defn- new-report []
  {:summary {:ns 0
             :var 0
             :test 0
             :pass 0
             :fail 0
             :error 0}
   :results {}
   :locations {}
   :testing-ns nil
   :gen-input nil})

(defn- emit! [event]
  (when *on-event*
    ;; A failing callback (say, a client that went away mid-run) mustn't
    ;; change the outcome of the tests, so its errors are dropped.
    (try
      (*on-event* event)
      (catch Throwable _))))

;; In the case of test errors, line number is obtained by searching the
;; stacktrace for the originating function. The search target will be the
;; current test var's `:test` metadata (which holds the actual test function) if
;; present, or the deref'ed var function otherwise (i.e. test fixture errors).
;;
;; This approach is similar in use to `clojure.test/file-position`, but doesn't
;; assume a fixed position in the stacktrace, and therefore resolves the correct
;; frame when the error occurs outside of an `is` form.

(defn stack-frame
  "Search the stacktrace of exception `e` for the function `f` and return info
  describing the stack frame, including var, class, and line."
  [^Exception e f]
  (when-let [class-name (some-> f class .getName)]
    (when-let [analyzed-trace (:stacktrace (first (stacktrace/analyze e)))]
      (some #(when-let [frame-cname (:class %)]
               (when (and (string? frame-cname)
                          (str/starts-with? frame-cname class-name))
                 %))
            analyzed-trace))))

(defn- deep-sorted-maps
  "Recursively converts all nested maps to sorted maps."
  [m]
  (try
    (walk/postwalk
     (fn [x]
       (if (and (map? x) (not (record? x))) ;; Prevent records turning into maps
         (with-meta (into (sorted-map) x) (meta x))
         x))
     m)
    (catch Throwable _
      ;; Some objects can't be walked or sorted (e.g. non-comparable keys,
      ;; Datomic entities that throw AbstractMethodError). Return as-is.
      m)))

(defn print-object
  "Print `object` using println for matcher-combinators results and pprint
  otherwise. The matcher-combinators library uses a custom print-method
  which doesn't get picked up by pprint since it uses a different dispatch
  mechanism."
  [object]
  (let [matcher-combinators-result? (= (:type (meta object))
                                       :matcher-combinators.clj-test/mismatch)
        print-fn (if matcher-combinators-result?
                   prn
                   pp/pprint)
        ;; The output will contain sorted maps for better readability and diff comparisons.
        result (with-out-str (print-fn (deep-sorted-maps object)))]
    ;; Replace extra newlines at the end, as sometimes returned by matchers-combinators:
    (str/replace result #"\n\n+$" "\n")))

(defn- diffs-result
  "Pretty-print the `[actual [removed added]]` diffs attached to a failure."
  [diffs]
  (let [pprint-str #(with-out-str (pp/pprint %))]
    (map (fn [[a [removed added]]]
           [(pprint-str a)
            [(pprint-str removed) (pprint-str added)]])
         diffs)))

(def ^:dynamic *test-error-handler*
  "A function you can override via `binding`, or safely via `alter-var-root`.
  On test `:error`s, the related Throwable be invoked as the sole argument
  passed to this var.
  For example, you can use this to add an additional `println`,
  for pretty-printing Spec failures. Remember to `flush` if doing so."
  identity)

(def fallback-var-name
  "The pseudo var name which will be used when no var name can be found
  for a given test report."
  ::unknown)

(defn- var-name
  "The name results of test var `v` are filed under."
  [v]
  (or (:name (meta v)) fallback-var-name))

(defn test-result
  "Transform the result of a test assertion. Append ns, var, assertion index,
  and 'testing' context. Retain any exception. Pretty-print expected/actual or
  use its `print-method`, if applicable."
  [ns v m]
  (let [{:keys [actual diffs expected fault]
         t :type} m
        v-name (var-name v)
        c (when (seq test/*testing-contexts*) (test/testing-contexts-str))
        current (some-> *current-report* deref)
        i (count (get-in current [:results ns v-name]))
        gen-input (:gen-input current)]

    ;; Errors outside assertions (faults) do not return an :expected value.
    ;; Type :fail returns :actual value. Type :error returns :error and :line.
    (merge (dissoc m :expected :actual)
           {:ns ns, :var v-name, :index i, :context c}
           (when (and (#{:fail :error} t) (not fault))
             {:expected (print-object expected)})
           (when (and (#{:fail} t) gen-input)
             {:gen-input (print-object gen-input)})
           (when (#{:fail} t)
             {:actual (print-object actual)})
           (when diffs
             {:diffs (diffs-result diffs)})
           (when (#{:error} t)
             (let [e actual
                   f (or (:test (meta v)) (some-> v deref))] ; test fn or deref'ed fixture
               (*test-error-handler* e)
               {:error e
                :line (:line (stack-frame e f))})))))

(defn- var-location
  "Where var `v` is defined, as a map of `:file`, a URL when the file is found,
  and `:line`. Nil for a var that doesn't say."
  [v]
  (let [{:keys [file line]} (meta v)]
    (when (and file line)
      (assoc (select-keys (info/file-info file) [:file]) :line line))))

(defn- note-location!
  "File where var `v` of namespace `ns` is defined in the report, for a client
  to find the var without asking again."
  [ns v]
  (when-let [location (var-location v)]
    (swap! *current-report* assoc-in [:locations ns (var-name v)] location)))

(defn- emit-var-results! [ns v-name]
  (when *on-event*
    (let [{:keys [locations results summary]} @*current-report*]
      (emit! (merge {:type :end-var
                     :ns ns
                     :var v-name
                     :results (get-in results [ns v-name] [])
                     :summary summary}
                    (get-in locations [ns v-name]))))))

;;; ## test.check integration
;;
;; `test.check` generates random test inputs for property testing. We make the
;; inputs part of the report by parsing the respective calls to `report`:
;; `test.chuck`'s `checking` creates events of type
;; `:com.gfredericks.test.chuck.clojure-test/shrunk` with the minimal failing
;; input as determined by `test.check`. `test.check`'s own `defspec` does report
;; minimal inputs in recent versions, but for compatibility we also parse events
;; of type `:clojure.test.check.clojure-test/shrinking`, which `defspec`
;; produces to report failing input before shrinking it.

(defmulti report
  "Handle reporting for test events.

  This takes a test event map as an argument and updates the `*current-report*`
  atom to reflect test results and summary statistics."
  :type)

(defmethod report :default [_m])

(defmethod report :begin-test-ns
  [m]
  (let [ns (ns-name (get m :ns (:testing-ns @*current-report*)))]
    (swap! *current-report*
           #(-> %
                (assoc :testing-ns ns)
                (update-in [:summary :ns] inc)))
    (emit! {:type :begin-ns :ns ns})))

(defmethod report :begin-test-var
  [{v :var}]
  (swap! *current-report* update-in [:summary :var] inc)
  (when-let [n (some-> v meta :ns ns-name)]
    (note-location! n v)))

(defn- in-checking-block?
  "Determine whether the report being generated is for a test.chuck `checking` block."
  [m]
  (boolean (:com.gfredericks.test.chuck.clojure-test/testing-contexts m)))

(defn- report-final-status
  [{:keys [type] :as m}]
  (let [ns (ns-name (get m :ns (:testing-ns @*current-report*)))
        v (last test/*testing-vars*)
        gen-input (when (in-checking-block? m)
                    (:gen-input @*current-report*))]
    (swap! *current-report*
           #(-> %
                (update-in [:summary :test] inc)
                (update-in [:summary type] (fnil inc 0))
                (assoc :gen-input gen-input)
                (update-in [:results ns (var-name v)]
                           (fnil conj [])
                           (test-result ns v m))))))

(defmethod report :end-test-var
  [{:keys [var-elapsed-time]
    var-ref :var}]
  (let [n (or (some-> var-ref meta :ns ns-name)
              (:testing-ns @*current-report*))
        v (var-name var-ref)
        contexts-count (-> @*current-report*
                           (get-in [:results n v])
                           count)]
    (when var-elapsed-time
      ;; The timing info is only valid when the test var contained a single `is` assertion.
      ;; This is because timing works at var (`deftest`) granularity, not at `is` granularity.
      (when (= 1 contexts-count)
        (swap! *current-report*
               assoc-in
               [:results n v 0 :elapsed-time]
               var-elapsed-time))
      (swap! *current-report*
             assoc-in
             [:var-elapsed-time n v :elapsed-time]
             var-elapsed-time))
    (emit-var-results! n v)))

(defmethod report :end-test-ns
  [{:keys [ns-ref ns-elapsed-time]}]
  (let [n (or (some-> ns-ref ns-name)
              (:testing-ns @*current-report*))]
    (swap! *current-report*
           assoc-in
           [:ns-elapsed-time n]
           ns-elapsed-time)
    (emit! {:type :end-ns :ns n :elapsed-time ns-elapsed-time})))

(defmethod report :pass
  [m]
  (report-final-status m))

(defmethod report :fail
  [m]
  (report-final-status m))

(defmethod report :error
  [m]
  (report-final-status m))

(defmethod report :com.gfredericks.test.chuck.clojure-test/shrunk
  [m]
  (swap! *current-report* assoc :gen-input (-> m :shrunk :smallest)))

(defn- report-shrinking
  [{:keys [clojure.test.check.clojure-test/params]}]
  (swap! *current-report* assoc :gen-input params))

(defmethod report :clojure.test.check.clojure-test/shrinking
  [m]
  (report-shrinking m))

(defmethod report :clojure.test.check.clojure-test/shrunk
  [m]
  (report-shrinking m))

(defmethod report :matcher-combinators/mismatch
  [m]
  (report-final-status (assoc m
                              :type :fail
                              :actual (:markup m))))

(defn- report-uncaught-error
  "Report `e`, thrown outside of any test, as an error of var `v` in namespace
  object `ns`. The result has `:outside-test` set, which tells it from the
  error of a test that threw."
  [ns v e message]
  (note-location! (ns-name ns) v)
  (binding [test/*testing-vars* (if v (list v) ())]
    (report {:type :error, :fault true, :outside-test true, :expected nil
             :actual e, :message message}))
  (emit-var-results! (ns-name ns) (var-name v)))

(defn report-fixture-error
  "Delegate reporting for test fixture errors to the `report` function. This
  finds the erring test fixture in the stacktrace and binds it as the current
  test var."
  [ns fixture e]
  ;; Decrement test count to indicate that no tests were run.
  (swap! *current-report* update-in [:summary :test] dec)
  (let [v (if (var? fixture)
            fixture
            (some-> (class fixture) .getName m/resolve-munged-printed-var))]
    (report-uncaught-error ns v e "Uncaught exception in test fixture")))

(defmacro ^:private timing
  "Executes `body`, returns a vector of result and the time the execution took."
  {:style/indent 1}
  [& body]
  {:pre [(seq body)]}
  `(let [then# (System/currentTimeMillis)
         v# (do
              ~@body)
         took# (- (System/currentTimeMillis)
                  then#)]
     [v# {:ms took#
          :humanized (str "Completed in " took# " ms")}]))

;;; ## Test Execution
;;
;; These functions are based on the ones in `clojure.test`, updated to accept
;; a list of vars to test, use the report implementation above, and distinguish
;; between test errors and faults outside of assertions.

(defn test-var
  "If var `v` has a function in its `:test` metadata, call that function,
  with `clojure.test/*testing-vars*` bound to append `v`."
  [v]
  (when-let [t (:test (meta v))]
    (binding [test/*testing-vars* (conj test/*testing-vars* v)]
      (test/do-report {:type :begin-test-var :var v})
      (test/inc-report-counter :test)
      (let [[result time-info] (timing
                                (try
                                  (t)
                                  ::ok
                                  (catch Throwable e
                                    e)))]
        (when-not (= ::ok result)
          (test/do-report {:type :error
                           :fault true
                           :expected nil
                           :actual result
                           :message "Uncaught exception, not in assertion"}))
        (test/do-report {:type :end-test-var
                         :var v
                         :var-elapsed-time time-info})))))

(defn- current-run-failed? []
  (or (some-> @*current-report* :summary :fail pos?)
      (some-> @*current-report* :summary :error pos?)))

(defn- fixtured-runner [ns fixtures f]
  (if-let [[fixture & rst] (seq fixtures)]
    (try (fixture (fn [] (fixtured-runner ns rst f)))
         (catch Throwable e
           (report-fixture-error ns fixture e)))
    (f)))

(defn- test-vars
  "Call `test-var` on each var, with the fixtures defined for namespace object
  `ns`."
  [ns vars fail-fast?]
  (let [once-fixtures (::test/once-fixtures (meta ns))
        each-fixtures (::test/each-fixtures (meta ns))]
    (fixtured-runner ns once-fixtures
                     (fn []
                       (reduce (fn [_ v]
                                 (fixtured-runner ns each-fixtures
                                                  (fn [] (test-var v)))
                                 (when (and fail-fast? (current-run-failed?))
                                   (reduced nil)))
                               nil vars)))))

(defn- call-test-ns-hook
  "Call `hook`, the `test-ns-hook` var of namespace object `ns`. Anything it
  throws is filed as an error of the hook itself, so the rest of the run goes
  on."
  [ns hook]
  (try
    (hook)
    (catch Throwable e
      (report-uncaught-error ns hook e "Uncaught exception in test-ns-hook"))))

(defn- test-ns
  "Call `hook`, the `test-ns-hook` var of the namespace object, if there's
  one. Otherwise, test the specified vars."
  [ns vars hook fail-fast?]
  (binding [test/report report
            test/*report-counters* (ref test/*initial-report-counters*)]
    (test/do-report {:type :begin-test-ns, :ns ns})
    (let [[_ time-info] (timing
                         (if hook
                           (call-test-ns-hook ns hook)
                           (test-vars ns vars fail-fast?)))]
      (test/do-report {:type :end-test-ns
                       :ns ns
                       :ns-elapsed-time time-info}))))

(defn- only-tests
  "Narrow an `[ns vars picked?]` triple down to `[ns test-vars hook]`, or to
  nil when there's nothing to run. `hook` is the namespace's `test-ns-hook`,
  which runs in place of the vars, like in `clojure.test/test-ns`. Test vars
  that were `picked?` run without it, like in `clojure.test/test-vars`, so
  that picking a test doesn't run all the others the hook calls."
  [[ns vars picked?]]
  (let [vars (filter (comp :test meta) vars)
        hook (when-not (and picked? (seq vars))
               (ns-resolve ns 'test-ns-hook))]
    (when (or (seq vars) hook)
      [ns vars hook])))

(defn- run-corpus
  "Test each `[ns vars picked?]` triple of `corpus` and return the report.
  Only test vars are run, and namespaces with neither those nor a
  `test-ns-hook` are left out."
  [corpus {:keys [fail-fast? on-event]}]
  ;; Results are filed under the outermost testing var and carry the enclosing
  ;; `testing` strings, so start from none of either, even when the run itself
  ;; happens inside a test.
  (binding [*current-report* (atom (new-report))
            *on-event* on-event
            test/*testing-vars* (list)
            test/*testing-contexts* (list)]
    (let [[_ elapsed-time]
          (timing
           (reduce (fn [_ [ns vars hook]]
                     (test-ns ns vars hook fail-fast?)
                     (when (and fail-fast? (current-run-failed?))
                       (reduced nil)))
                   nil
                   (keep only-tests corpus)))]
      (assoc @*current-report* :elapsed-time elapsed-time))))

(defn- with-test-ns-hook-namespaces
  "Augment `corpus` (a map of namespace -> test vars) with namespaces matching
  `ns-query` that define a `test-ns-hook` but contribute no vars of their own.
  `clojure.test` runs such a namespace's tests entirely through the hook, so
  without this they would be silently skipped (reported as \"No assertions\").
  `:has-tests?` is cleared because a hook-only namespace has no test vars and
  would otherwise be filtered out. `ns-query` may name namespaces by symbol,
  while the keys of `corpus` are namespace objects."
  [corpus ns-query]
  (let [already-tested (set (keys corpus))]
    (into corpus
          (comp (map the-ns)
                (remove already-tested)
                (filter #(ns-resolve % 'test-ns-hook))
                (map (fn [ns] [ns nil])))
          (query/namespaces (assoc ns-query :has-tests? false)))))

(defn run-var-query
  "Run the tests found by `var-query` (see `orchard.query/vars`) and return
  the report. Only test vars are run, as if `:test?` was set. Unless it picks
  vars with `:exactly`, namespaces matching its `:ns-query` that run their
  tests through a `test-ns-hook` are included, and a namespace that has one
  runs it in place of its vars. Vars picked with `:exactly` run without the
  hook of their namespace.

  `opts` may contain:

  `:fail-fast?` Stop the run after the first failing or erring test var.
  `:on-event` A function called with progress events while the tests run
  (see the namespace docstring)."
  ([var-query]
   (run-var-query var-query {}))
  ([var-query opts]
   (let [picked? (boolean (:exactly var-query))
         corpus (cond-> (group-by (comp :ns meta)
                                  (query/vars var-query))
                  (not picked?)
                  (with-test-ns-hook-namespaces (:ns-query var-query)))]
     (run-corpus (for [[ns vars] corpus] [ns vars picked?])
                 opts))))

(defn run-namespaces
  "Run the tests in map `m`, whose keys are namespace symbols and values are
  the var symbols to test in that namespace (or `nil` to run all its tests),
  and return the report. A namespace's `test-ns-hook` runs in place of its
  tests when all of them are to run, or when none of the symbols names a
  test. `opts` is as for `run-var-query`."
  ([m]
   (run-namespaces m {}))
  ([m opts]
   (run-corpus (mapv (fn [[ns vars]]
                       (let [ns (the-ns ns)]
                         [ns
                          (if vars
                            ;; Results filed under the fallback name have
                            ;; no var to run again.
                            (keep (partial ns-resolve ns)
                                  (remove #{fallback-var-name} vars))
                            (vals (ns-interns ns)))
                          (some? vars)]))
                     m)
               opts)))
