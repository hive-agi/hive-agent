(ns hive-agent.loop.transcript.handlers-trifecta-test
  "Trifecta tests for transcript event handlers + MCP supertool.

   Unit:    Store registry lifecycle, event handler effects, MCP commands
   Property: Registry invariants, event data shape
   Golden:  MCP list/query/stats response shapes"
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :as golden]
            [hive-agent.loop.transcript.handlers :as th]
            [hive-mcp.tools.consolidated.transcript :as ct]
            [clojure.data.json :as json]
            [hive-agent.loop.init :as init]))

;; =============================================================================
;; Fixtures: isolate store registry
;; =============================================================================

(defn- isolate-registry [f]
  (let [saved @(deref (resolve 'hive-agent.loop.transcript.handlers/store-registry))]
    (try
      (reset! (deref (resolve 'hive-agent.loop.transcript.handlers/store-registry)) {})
      (f)
      (finally
        (reset! (deref (resolve 'hive-agent.loop.transcript.handlers/store-registry)) saved)))))

(use-fixtures :each isolate-registry)

;; =============================================================================
;; Unit Tests: Store Registry
;; =============================================================================

(deftest register-deregister-test
  (testing "register + get + deregister lifecycle"
    (let [mock-store (reify)]
      (th/register-store! "test-1" mock-store)
      (is (= mock-store (th/get-store "test-1")))
      (is (nil? (th/get-store "nonexistent")))
      (let [removed (th/deregister-store! "test-1")]
        (is (= mock-store removed))
        (is (nil? (th/get-store "test-1")))))))

(deftest register-transcript-store!-contract-test
  (testing "returns the store and publishes it under agent-id"
    (let [s (reify)]
      (is (identical? s (init/register-transcript-store! "reg-1" s)))
      (is (identical? s (th/get-store "reg-1")))))
  (testing "no-op on nil agent-id or nil store"
    (is (nil? (init/register-transcript-store! "reg-2" nil)))
    (is (nil? (th/get-store "reg-2")))
    (let [s (reify)]
      (init/register-transcript-store! nil s)
      (is (nil? (th/get-store nil)))))
  (testing "never clobbers a store already registered for that agent-id"
    (let [first-store  (reify)
          second-store (reify)]
      (init/register-transcript-store! "reg-3" first-store)
      (init/register-transcript-store! "reg-3" second-store)
      (is (identical? first-store (th/get-store "reg-3"))))))

(deftest loop-store-preempts-ensure-store-test
  (testing "ensure-store! reuses the loop's registered store — no second handle
            is opened on the same backing directory"
    (let [loop-store (reify)]
      (init/register-transcript-store! "dual-open-1" loop-store)
      (th/handle-transcript-ensure-store! {:agent-id "dual-open-1"})
      (is (identical? loop-store (th/get-store "dual-open-1"))))))

(defn- mcp-payload
  "Decode the MCP content-block envelope into its JSON data payload.
   Returns nil for error envelopes and non-JSON bodies."
  [{:keys [text isError]}]
  (when (and text (not isError))
    (try (json/read-str text :key-fn keyword)
         (catch Exception _ nil))))

(deftest deregister-missing-returns-nil-test
  (testing "deregister on missing key returns nil"
    (is (nil? (th/deregister-store! "no-such-agent")))))

;; =============================================================================
;; Unit Tests: Event Handler Effects
;; =============================================================================

(deftest entry-recorded-no-store-lazy-creates-test
  (testing "entry-recorded with no store registered produces ensure-store + re-dispatch"
    (let [effects (th/handle-entry-recorded
                    {}
                    [:transcript/entry-recorded
                     {:agent-id "lazy-1" :turn 1 :role :assistant :content "hi"}])]
      (is (contains? effects :transcript-ensure-store!))
      (is (contains? effects :dispatch))
      ;; The effect no longer names a backend: the store is built from config by
      ;; handle-transcript-ensure-store!, so re-stamping one here was a lie.
      (is (= "lazy-1" (get-in effects [:transcript-ensure-store! :agent-id]))))))

(deftest entry-recorded-with-store-appends-test
  (testing "entry-recorded with registered store produces transcript-append!"
    (th/register-store! "has-store" (reify))
    (let [effects (th/handle-entry-recorded
                    {}
                    [:transcript/entry-recorded
                     {:agent-id "has-store" :turn 2 :role :tool :content "result"}])]
      (is (contains? effects :transcript-append!))
      (is (= "has-store" (:agent-id (:transcript-append! effects)))))))

(deftest session-started-produces-ensure-store-test
  (testing "session-started produces transcript-ensure-store! carrying the session data"
    (let [effects (th/handle-session-started
                    {}
                    [:transcript/session-started
                     {:agent-id "sess-1" :model "kimi" :task "test"}])]
      (is (contains? effects :transcript-ensure-store!))
      (is (= "sess-1" (get-in effects [:transcript-ensure-store! :agent-id])))
      (is (nil? (get-in effects [:transcript-ensure-store! :backend]))
          "backend is chosen from config at effect time, never stamped into the event"))))

(deftest session-ended-produces-close-test
  (testing "session-ended produces transcript-close!"
    (let [effects (th/handle-session-ended
                    {}
                    [:transcript/session-ended
                     {:agent-id "sess-1" :turns 5 :outcome :outcome/completed}])]
      (is (contains? effects :transcript-close!))
      (is (= "sess-1" (get-in effects [:transcript-close! :agent-id]))))))

;; =============================================================================
;; Unit Tests: MCP Transcript Handler
;; =============================================================================

(deftest mcp-list-returns-map-test
  (testing "list payload carries {:transcripts [...] :count N} inside the MCP envelope"
    (let [result  (ct/handle-transcript {:command "list"})
          payload (mcp-payload result)]
      (is (= [:text :type] (vec (sort (keys result)))))
      (is (contains? payload :transcripts))
      (is (contains? payload :count))
      (is (vector? (:transcripts payload)))
      (is (= (count (:transcripts payload)) (:count payload))))))

(deftest mcp-unknown-command-test
  (testing "unknown command returns an MCP error envelope"
    (let [result (ct/handle-transcript {:command "bogus"})]
      (is (true? (:isError result)))
      (is (nil? (mcp-payload result))))))

(deftest mcp-query-missing-agent-test
  (testing "query with nonexistent agent-id returns an MCP error envelope"
    (let [result (ct/handle-transcript {:command "query" :agent-id "no-such-agent-xyz"})]
      (is (true? (:isError result))))))

(deftest mcp-param-alias-test
  (testing "agent_id and id aliases route to the same handler"
    (let [r1 (ct/handle-transcript {:command "query" :agent_id "alias-test"})
          r2 (ct/handle-transcript {:command "query" :id "alias-test"})]
      (is (= (:isError r1) (:isError r2)))
      (is (= (:text r1) (:text r2))))))

;; =============================================================================
;; Property Tests
;; =============================================================================

(def gen-agent-id
  (gen/fmap #(str "prop-agent-" %) (gen/such-that (complement empty?) gen/string-alphanumeric)))

(defspec registry-register-get-consistent 100
  (prop/for-all [id gen-agent-id]
    (let [mock (reify)]
      (th/register-store! id mock)
      (let [got (th/get-store id)]
        (th/deregister-store! id)
        (= mock got)))))

(defspec registry-deregister-removes 100
  (prop/for-all [id gen-agent-id]
    (th/register-store! id (reify))
    (th/deregister-store! id)
    (nil? (th/get-store id))))

(defspec session-started-always-carries-agent-id 100
  (prop/for-all [id gen-agent-id]
    (let [effects (th/handle-session-started
                    {}
                    [:transcript/session-started {:agent-id id :model "m" :task "t"}])]
      (= id (get-in effects [:transcript-ensure-store! :agent-id])))))

(defspec entry-recorded-without-store-always-lazy-creates 100
  (prop/for-all [id gen-agent-id]
    (let [effects (th/handle-entry-recorded
                    {}
                    [:transcript/entry-recorded {:agent-id id :turn 1 :role :assistant :content "x"}])]
      (and (contains? effects :transcript-ensure-store!)
           (contains? effects :dispatch)))))

(defspec list-always-returns-count 50
  (prop/for-all [_ (gen/return nil)]
    (let [payload (mcp-payload (ct/handle-transcript {:command "list"}))]
      (and (contains? payload :count)
           (= (count (:transcripts payload)) (:count payload))))))

;; =============================================================================
;; Golden Tests
;; =============================================================================

(deftest event-effects-shape-golden
  (golden/assert-golden
    "test/golden/transcript-event-effects.edn"
    {:session-started
     (th/handle-session-started
       {}
       [:transcript/session-started {:agent-id "golden-1" :model "test-model" :task "golden task"}])

     :session-ended
     (th/handle-session-ended
       {}
       [:transcript/session-ended {:agent-id "golden-1" :turns 10 :outcome :outcome/completed}])

     :entry-no-store
     (dissoc
       (th/handle-entry-recorded
         {}
         [:transcript/entry-recorded {:agent-id "golden-no-store" :turn 1 :role :assistant :content "hi"}])
       :dispatch)}))

(deftest mcp-list-shape-golden
  (golden/assert-golden
    "test/golden/transcript-mcp-list-shape.edn"
    (let [result  (ct/handle-transcript {:command "list"})
          payload (mcp-payload result)]
      {:envelope-keys   (vec (sort (keys result)))
       :has-transcripts (boolean (:transcripts payload))
       :has-count       (boolean (:count payload))
       :count-matches   (= (count (:transcripts payload)) (:count payload))})))