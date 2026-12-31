(ns hive-agent.tools.catalog-test
  "The drift gate.

   hive-agent advertises tools to the LLM; the HOST executor runs them. The
   pre-existing gate compared `defs/tool-names` with `bridge/available-tools`
   — two hand-maintained lists INSIDE hive-agent — so it stayed green while 14
   of 24 advertised tools were undispatchable and 13 dispatchable ones were
   never offered.

   These tests fix that in two ways:
   - the identity tests hold in ANY JVM and are false for a hardcoded list, so
     CI catches a re-introduced copy even with no server booted;
   - the live gate compares against the executor's own registry, reached
     independently of anything hive-agent caches, and runs only where a real
     host answers."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.set :as set]
            [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.test-catalog :as stub]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.definitions :as defs]
            [hive-agent.tools.profiles :as profiles]))

(defn- native-tool-names []
  (set (keys @#'bridge/native-handlers)))

(defn- executor-tool-names
  "Names the host executor can dispatch, read straight from its registry.

   Deliberately NOT routed through catalog/bridge/definitions: a gate that
   consults the thing under test cannot detect that thing drifting."
  []
  (when-let [list-tools (try (requiring-resolve 'hive-mcp.agent.registry/list-tools)
                             (catch Throwable _ nil))]
    (when-let [ensure! (try (requiring-resolve 'hive-mcp.agent.registry/ensure-registered!)
                            (catch Throwable _ nil))]
      (try (ensure!) (catch Throwable _ nil)))
    (set (list-tools))))

;; =============================================================================
;; Identity tests — true in any JVM, false for a hardcoded list
;; =============================================================================

(deftest advertised-set-is-exactly-native-plus-catalog
  (testing "definitions advertises the native tier plus the catalog, nothing else"
    (doseq [src [(stub/source-of #{"alpha" "beta"})
                 catalog/empty-source
                 (stub/source-of stub/profile-surface)]]
      (catalog/install-source! src)
      (try
        (is (= (set/union (native-tool-names) (catalog/delegated-names))
               (defs/tool-names))
            "advertised set drifted from native + catalog")
        (finally (catalog/uninstall-source!))))))

(deftest bridge-registry-is-exactly-native-plus-catalog
  (testing "the bridge reports as available exactly what it can dispatch"
    (doseq [src [(stub/source-of #{"alpha" "beta"}) catalog/empty-source]]
      (catalog/install-source! src)
      (try
        (is (= (set/union (native-tool-names) (catalog/delegated-names))
               (bridge/available-tools)))
        (finally (catalog/uninstall-source!))))))

(deftest catalog-tracks-its-source
  (testing "swapping the source changes what is advertised — projection, not a copy"
    ;; This is the assertion the old suite could not make: with the schemas
    ;; hardcoded, the advertised set is identical no matter what the host says.
    (catalog/install-source! (stub/source-of #{"alpha"}))
    (let [with-alpha (defs/tool-names)]
      (catalog/install-source! (stub/source-of #{"omega"}))
      (let [with-omega (defs/tool-names)]
        (catalog/uninstall-source!)
        (is (contains? with-alpha "alpha"))
        (is (not (contains? with-alpha "omega")))
        (is (contains? with-omega "omega"))
        (is (not (contains? with-omega "alpha")))))))

(deftest empty-source-advertises-native-tools-only
  (testing "with no host answering, only the native tier is offered"
    (catalog/install-source! catalog/empty-source)
    (try
      (is (empty? (catalog/delegated-schemas)))
      (is (= #{} (catalog/delegated-names)))
      (is (false? (catalog/populated?)))
      (is (= (native-tool-names) (defs/tool-names)))
      (finally (catalog/uninstall-source!)))))

(deftest a-name-is-offered-exactly-once-and-native-wins
  (testing "a host tool colliding with a native name does not duplicate the name"
    ;; Two schemas sharing a name is not a payload the wire accepts, and the
    ;; bridge would run the native handler regardless — so native must win.
    (catalog/install-source! (stub/source-of #{"bash" "solo"}))
    (try
      (let [schemas   (defs/tool-definitions)
            names     (map #(get-in % [:function :name]) schemas)
            named     (fn [coll n] (first (filter #(= n (get-in % [:function :name])) coll)))]
        (is (= (count names) (count (set names)))
            (str "duplicate advertised names: "
                 (->> names frequencies (filter #(< 1 (val %))) (into {}))))
        (is (contains? (set names) "solo"))
        (is (= (get-in (named defs/native-tool-schemas "bash") [:function :description])
               (get-in (named schemas "bash") [:function :description]))
            "the native bash schema must be the one advertised")
        (is (= :native (get-in (bridge/tool-registry) ["bash" :tier]))
            "the bridge must report bash as native, matching dispatch order"))
      (finally (catalog/uninstall-source!)))))

(deftest agent-id-attribution-follows-the-schema
  (testing "a tool declaring agent_id is attributed; one that does not is left alone"
    (catalog/install-source!
     (reify catalog/IToolCatalog
       (tool-schemas [_]
         [{:name "attributed" :description "takes an agent"
           :inputSchema {:type "object"
                         :properties {"command" {:type "string"}
                                      "agent_id" {:type "string"}}
                         :required ["command"]}}
          {:name "anonymous" :description "takes no agent"
           :inputSchema {:type "object"
                         :properties {"command" {:type "string"}}
                         :required ["command"]}}])))
    (try
      (is (true? (catalog/accepts-agent-id? "attributed")))
      (is (false? (catalog/accepts-agent-id? "anonymous")))
      (is (false? (catalog/accepts-agent-id? "not-a-tool-at-all")))
      (finally (catalog/uninstall-source!)))))

(deftest install-source-rejects-a-non-source
  (testing "the port refuses something that does not implement it"
    (is (thrown? clojure.lang.ExceptionInfo (catalog/install-source! {:not "a source"})))))

;; =============================================================================
;; Wire shape — the model must be able to parse what we project
;; =============================================================================

(deftest projected-schemas-are-wire-shaped
  (testing "every projected schema is a well-formed OpenRouter function"
    (catalog/install-source! (stub/source-of stub/profile-surface))
    (try
      (let [schemas (catalog/delegated-schemas)]
        (is (seq schemas) "fixture must supply a non-empty surface")
        (doseq [s schemas]
          (is (= "function" (:type s)))
          (is (string? (get-in s [:function :name])))
          (is (string? (get-in s [:function :description])))
          (is (map? (get-in s [:function :parameters])))
          (is (= "object" (get-in s [:function :parameters :type])))
          (is (vector? (get-in s [:function :parameters :required])))))
      (finally (catalog/uninstall-source!)))))

(deftest openrouter-adapter-fills-the-gaps
  (testing "a sparse host schema still yields a wire-legal function"
    (let [s (catalog/->openrouter {:name "sparse"})]
      (is (= "function" (:type s)))
      (is (= "sparse" (get-in s [:function :name])))
      (is (= "" (get-in s [:function :description]))
          "a nil description must not reach the wire as nil")
      (is (= "object" (get-in s [:function :parameters :type])))
      (is (= [] (get-in s [:function :parameters :required])))))

  (testing "a list-valued :required is normalized to a vector"
    (let [s (catalog/->openrouter {:name "n" :description "d"
                                   :inputSchema {:type "object"
                                                 :properties {}
                                                 :required '("command")}})]
      (is (vector? (get-in s [:function :parameters :required])))
      (is (= ["command"] (get-in s [:function :parameters :required])))))

  (testing "an existing inputSchema is preserved, not rebuilt"
    (let [props {"command" {:type "string"}}
          s     (catalog/->openrouter {:name "n" :description "d"
                                       :inputSchema {:type "object"
                                                     :properties props
                                                     :required ["command"]}})]
      (is (= props (get-in s [:function :parameters :properties]))))))

;; =============================================================================
;; Profile drift — mechanism here, real surface below
;; =============================================================================

(deftest unknown-profile-tools-reports-drift
  (testing "a host offering what the profiles ask for leaves nothing unknown"
    (catalog/install-source! (stub/source-of stub/profile-surface))
    (try
      (is (empty? (profiles/unknown-profile-tools)))
      (finally (catalog/uninstall-source!))))

  (testing "a host offering nothing reports every delegated profile tool as unknown"
    (catalog/install-source! catalog/empty-source)
    (try
      (let [unknown (profiles/unknown-profile-tools)]
        (is (seq unknown))
        (is (not-any? (native-tool-names) unknown)
            "native tools are advertised regardless and must never be reported"))
      (finally (catalog/uninstall-source!)))))

(deftest presets-stay-within-the-advertised-surface
  (testing "no preset can grant a tool that is not advertised"
    (catalog/install-source! (stub/source-of stub/profile-surface))
    (try
      (doseq [p (profiles/available-presets)]
        (is (set/subset? (profiles/preset-tool-names p) (defs/tool-names))
            (str "preset " p " escapes the advertised surface")))
      (is (= (defs/tool-names) (profiles/preset-tool-names :default))
          ":default must be the whole advertised surface")
      (finally (catalog/uninstall-source!)))))

;; =============================================================================
;; Live gate — only where a real host answers
;; =============================================================================

(deftest ^:integration every-advertised-tool-is-executable
  (testing "against a live host, nothing is offered that the executor cannot run"
    (let [executable (executor-tool-names)]
      (if (seq executable)
        (let [advertised (defs/tool-names)
              runnable   (set/union executable (native-tool-names))
              orphaned   (set/difference advertised runnable)]
          (is (empty? orphaned)
              (str "advertised but undispatchable: " (vec (sort orphaned))))
          (is (= executable (catalog/delegated-names))
              "the catalog must be the executor's registry, not a subset"))
        (is true "no booted host in this JVM — identity tests above cover the wiring")))))

(deftest an-open-schema-declares-extra-params
  (let [open   (catalog/->openrouter {:name "code"
                                      :inputSchema {:type "object"
                                                    :properties {"command" {:type "string"}}
                                                    :additionalProperties true}})
        closed (catalog/->openrouter {:name "x"
                                      :inputSchema {:type "object"
                                                    :properties {"a" {:type "string"}}}})]
    (is (= "object" (get-in open [:function :parameters :properties :extra_params :type])))
    (is (nil? (get-in closed [:function :parameters :properties :extra_params])))))
