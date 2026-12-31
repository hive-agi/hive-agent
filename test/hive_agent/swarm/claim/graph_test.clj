(ns hive-agent.swarm.claim.graph-test
  "The CallerSource port: one conformance suite, run against the stub
   (`map-source`), the live-refs adapter over a real fixture corpus, and the
   union. The fidelity test then proves the stub is FAITHFUL: on the fixture
   corpus, the stub's graph and the real refs adapter's graph are equal, so a
   test that hands `span` a map-source is testing what production computes.

   No with-redefs anywhere: sources are values, installed with `set-source!`
   and restored in a finally."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.claim.graph :as graph]
            [hive-agent.swarm.claim.span :as span]))

;; =============================================================================
;; Fixture corpus: real source on disk, read by real clj-kondo
;; =============================================================================

(def ^:private corpus
  {"app/core.clj"
   "(ns app.core (:require [app.util :as u]))
    (defn alpha [x] (u/helper x))
    (defn beta [x] (alpha (inc x)))
    (defn gamma [x] (alpha x) (beta x) (gamma x))
    (defn delta [] :nothing-calls-me)"
   "app/util.clj"
   "(ns app.util)
    (defn helper [x] x)
    (defn reuse [x] (helper x))"
   "app/other.cljc"
   "(ns app.other (:require [app.core :refer [alpha]]))
    (defn epsilon [] (alpha 1))"})

(def ^:private stub-graph
  "The call graph of `corpus`, written down by hand. A self-call (gamma)
   is not a caller; a :refer in an ns form is not a caller."
  {"app.core/alpha"  ["app.core/beta" "app.core/gamma" "app.other/epsilon"]
   "app.core/beta"   ["app.core/gamma"]
   "app.util/helper" ["app.core/alpha" "app.util/reuse"]})

(def ^:private probe-qns
  (concat (keys stub-graph)
          ["app.core/gamma" "app.core/delta" "app.other/epsilon" "no.such/thing"]))

(defn- write-corpus! []
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "claim-graph" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (doseq [[rel text] corpus]
      (let [f (io/file root "src" rel)]
        (io/make-parents f)
        (spit f text)))
    (str (io/file root "src"))))

(defn- kondo-analyze
  "The clj-kondo run carto's kondo-cache/analyze makes, or nil off-classpath."
  []
  (when-let [run! (try (requiring-resolve 'clj-kondo.core/run!) (catch Throwable _ nil))]
    (fn [paths]
      (let [{:keys [analysis]} (run! {:lint      (vec paths)
                                      :config    {:analysis true
                                                  :output   {:analysis {:var-usages true}}}
                                      :skip-lint true})]
        {:var-usages (:var-usages analysis [])}))))

(defn- fixture-refs-source
  [root]
  (graph/refs-source {:analyze  (kondo-analyze)
                      :paths-of (fn [_scope] [root])
                      :async?   false}))

;; =============================================================================
;; Conformance suite
;; =============================================================================

(defn- conforms
  "Every CallerSource law, checked on `src` over `qns`."
  [label src qns]
  (testing label
    (is (true? (graph/source-available? src)) "an adapter under test can answer")
    (doseq [qn qns]
      (let [a (graph/caller-qns src "fixture" qn)
            b (graph/caller-qns src "fixture" qn)]
        (is (vector? a) qn)
        (is (every? string? a) qn)
        (is (= a (distinct a)) (str qn " answers distinct callers"))
        (is (not-any? #{qn} a) (str qn " is never its own caller"))
        (is (= a b) (str qn " answers the same twice"))))
    (is (= [] (graph/caller-qns src "fixture" "no.such/thing")) "unknown qn -> []")))

(deftest the-stub-conforms
  (conforms "map-source" (graph/map-source stub-graph) probe-qns)
  (testing "even when the map itself lists a self-call or a duplicate"
    (is (= ["b/c"] (graph/caller-qns (graph/map-source {"a/b" ["a/b" "b/c" "b/c"]}) nil "a/b"))))
  (testing "nothing on the classpath is needed for the stub"
    (is (= ["app.core/gamma"]
           (graph/caller-qns (graph/map-source stub-graph) nil "app.core/beta")))))

(deftest the-live-refs-adapter-conforms
  (if-let [_ (kondo-analyze)]
    (conforms "refs-source over the fixture corpus"
              (fixture-refs-source (write-corpus!)) probe-qns)
    (is false "clj-kondo must be on the :test classpath for the real-adapter suite")))

(deftest the-union-conforms
  (let [root (write-corpus!)]
    (conforms "union of stub + refs"
              (graph/union-source [(graph/map-source stub-graph) (fixture-refs-source root)])
              probe-qns)))

;; =============================================================================
;; Fidelity: the stub IS what the real adapter computes
;; =============================================================================

(deftest the-stub-is-faithful-to-the-live-refs-adapter
  (let [real (fixture-refs-source (write-corpus!))
        stub (graph/map-source stub-graph)]
    (doseq [qn probe-qns]
      (is (= (set (graph/caller-qns stub "fixture" qn))
             (set (graph/caller-qns real "fixture" qn)))
          (str "stub and clj-kondo disagree on the callers of " qn)))))

;; =============================================================================
;; Union semantics: what the fix is for
;; =============================================================================

(defrecord ^:private Throwing []
  graph/CallerSource
  (source-available? [_] true)
  (caller-qns [_ _ _] (throw (ex-info "index exploded" {}))))

(defrecord ^:private Absent []
  graph/CallerSource
  (source-available? [_] false)
  (caller-qns [_ _ _] (throw (ex-info "must not be asked" {}))))

(deftest an-empty-edge-index-is-filled-by-refs
  (testing "the measured failure: edges know nothing, refs know the callers"
    (let [edges (graph/map-source {})
          refs  (graph/map-source stub-graph)
          u     (graph/union-source [edges refs])]
      (is (= [] (graph/caller-qns edges nil "app.core/alpha")))
      (is (= (get stub-graph "app.core/alpha")
             (graph/caller-qns u nil "app.core/alpha"))))))

(deftest the-union-only-adds
  (let [edges (graph/map-source {"app.core/alpha" ["stale.ns/only-edge"]})
        refs  (graph/map-source stub-graph)
        u     (graph/union-source [edges refs])]
    (doseq [qn probe-qns
            src [edges refs]]
      (is (every? (set (graph/caller-qns u nil qn)) (graph/caller-qns src nil qn))
          (str "the union drops a caller of " qn)))))

(deftest a-failing-or-absent-member-contributes-nothing
  (let [u (graph/union-source [(->Throwing) (->Absent) (graph/map-source stub-graph)])]
    (is (graph/source-available? u))
    (is (= ["app.core/gamma"] (graph/caller-qns u nil "app.core/beta"))))
  (is (false? (graph/source-available? (graph/union-source [(->Absent)])))
      "a union of absent sources is absent, so callers-fn stays nil"))

(deftest a-refs-index-that-fails-to-build-answers-empty
  (let [src (graph/refs-source {:analyze  (fn [_] {:error "kondo blew up"})
                                :paths-of (fn [_] ["/nowhere"])
                                :async?   false})]
    (is (= [] (graph/caller-qns src "s" "app.core/alpha")))))

;; =============================================================================
;; The installed source drives callers-fn, and therefore span
;; =============================================================================

(defn- with-source [src f]
  (let [prev (graph/set-source! src)]
    (try (f) (finally (graph/set-source! prev)))))

(deftest callers-fn-reads-the-installed-source
  (with-source (graph/map-source stub-graph)
    (fn []
      (let [cf (graph/callers-fn "fixture")]
        (is (fn? cf))
        (is (= ["app.core/gamma"] (cf "app.core/beta")))
        (testing "and the signature rule fires on a caller the edge index never had"
          (let [f   "/repo/src/app/core.clj"
                sig (span/form-span f "app.core/alpha" :signature)
                bod (assoc (span/form-span f "app.core/beta") :claim/slave "ling-1")]
            (is (seq (span/conflicts cf [bod] sig "ling-2")))))))))

(deftest callers-fn-is-nil-when-no-source-can-answer
  (with-source (graph/union-source [(->Absent)])
    (fn [] (is (nil? (graph/callers-fn "fixture"))))))

(deftest a-throwing-source-answers-empty-not-a-failed-claim
  (with-source (->Throwing)
    (fn [] (is (= [] ((graph/callers-fn "fixture") "app.core/alpha"))))))
