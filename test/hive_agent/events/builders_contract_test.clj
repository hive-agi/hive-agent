(ns hive-agent.events.builders-contract-test
  "Trifectas from the registered contracts of hive-agent.events.builders and
   hive-agent.loop.events.bridge, plus their coverage gates. Each builder must
   stamp ITS event id and taxonomy context; a builder that emits a sibling's
   id, or drops a field, is a mutant these facets kill."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.events.builders :as b]
            [hive-agent.events.taxonomy :as taxonomy]
            [hive-agent.loop.events.bridge :as bridge]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [malli.core :as m]))

(def ^:private Turn [:int {:min 0 :max 500}])

(deftrifecta-from-schema result-evidence
  hive-agent.events.builders/result-evidence
  {:in          [:maybe [:or [:string {:max 1200}] [:map [:result [:string {:max 1200}]]]]]
   :out         [:maybe b/ResultEvidence]
   :rel         (fn [r ev]
                  (if (nil? r)
                    (nil? ev)
                    (let [s (if (map? r) (:result r) r)]
                      (and (= s (:full-result ev))
                           (= (count s) (:result-chars ev))
                           (= (> (count s) b/preview-chars) (:preview-truncated? ev))))))
   :golden-path "test/golden/events/builders-result-evidence.edn"
   :num-tests   100})

(deftrifecta-from-schema budget-extension-decided
  hive-agent.events.builders/budget-extension-decided
  {:in          [:map [:agent-id :string] [:turn {:optional true} Turn]
                 [:requested {:optional true} Turn] [:granted {:optional true} Turn]
                 [:verdict [:enum :grant :deny]] [:rationale {:optional true} :string]
                 [:used {:optional true} Turn] [:limit {:optional true} Turn]]
   :out         [:tuple [:= :budget/extension-decided] :map]
   :rel         (fn [p [_ out]]
                  (and (= (:agent-id p) (:agent-id out))
                       (= (or (:granted p) 0) (:granted out))
                       (= (or (:requested p) 0) (:requested out))
                       (= (str (:rationale p)) (:rationale out))
                       (= :budget (:event/context out))))
   :golden-path "test/golden/events/builders-budget-extension-decided.edn"
   :num-tests   100})

(deftrifecta-from-schema llm-response-received
  hive-agent.events.builders/llm-response-received
  {:in          [:map [:agent-id :string] [:turn Turn] [:model :string]
                 [:response [:map [:content {:optional true} [:maybe [:string {:max 40}]]]
                             [:error {:optional true} :boolean]
                             [:tool_calls {:optional true} [:vector {:max 3} :map]]]]]
   :out         [:tuple [:= :llm/response-received] :map]
   :rel         (fn [{:keys [response]} [_ out]]
                  (and (= (boolean (:error response)) (:error? out))
                       (= (count (:tool_calls response)) (:tool-calls out))
                       (= (count (str (:content response))) (:content-len out))))
   :golden-path "test/golden/events/builders-llm-response-received.edn"
   :num-tests   100})

(deftrifecta-from-schema transcript-embed-pending
  hive-agent.events.builders/transcript-embed-pending
  {:in          [:map [:agent-id :string] [:project-id {:optional true} [:maybe :string]]
                 [:turn {:optional true} [:maybe Turn]] [:vec-storage-id :uuid]
                 [:content {:optional true} [:maybe :string]]
                 [:role {:optional true} [:maybe [:enum :user :assistant :tool]]]]
   :out         [:tuple [:= :transcript/embed-pending] :map]
   :rel         (fn [p [_ out]]
                  (and (= (or (:project-id p) "global") (:project-id out))
                       (= (str (:vec-storage-id p)) (:vec-storage-id out))
                       (= (long (or (:turn p) 0)) (:turn out))
                       (= (some-> (:role p) name) (:role out))))
   :golden-path "test/golden/events/builders-transcript-embed-pending.edn"
   :num-tests   100})

(def ^:private builder->bridge
  "Bridge verb -> the builder it forwards to."
  {#'bridge/turn-started!             'turn-started
   #'bridge/session-ended!            'session-ended
   #'bridge/outcome-finalized!        'outcome-finalized
   #'bridge/llm-request-failed!       'llm-request-failed
   #'bridge/kg-compression-requested! 'kg-compression-requested
   #'bridge/spawn-failed!             'headless-spawn-failed
   #'bridge/dispatch-timed-out!       'headless-dispatch-timed-out
   #'bridge/presence-departed!        'presence-departed})

(deftest every-bridge-verb-emits-its-builders-event
  (doseq [[verb builder] builder->bridge
          :let [payload {:agent-id "cov-probe" :peer-id "p" :turn 2 :timestamp 1}
                ev      (@verb payload)
                built   ((ns-resolve 'hive-agent.events.builders builder) payload)]]
    (testing (str verb)
      (is (= (first built) (first ev)) "the verb emits the builder's event id")
      (is (= (dissoc (second built) :timestamp) (dissoc (second ev) :timestamp)))
      (is (= (taxonomy/event-taxonomy (first ev)) (:event/context (second ev))))
      (is (m/validate (get-in (m/function-schemas) ['hive-agent.loop.events.bridge (:name (meta verb)) :schema])
                      (m/-instrument {:schema (get-in (m/function-schemas)
                                                      ['hive-agent.loop.events.bridge (:name (meta verb)) :schema])}
                                     @verb))))))

(deftest every-builder-contract-names-its-own-event
  (doseq [[sym {:keys [schema]}] (get (m/function-schemas) 'hive-agent.events.builders)
          :when (not (#{'event 'result-evidence} sym))
          :let [[_ out] (m/children schema)
                [id-schema] (m/children out)]]
    (is (contains? taxonomy/event-taxonomy (first (m/children id-schema))) (str sym))))

(deftest-contract-coverage builders-contract-coverage
  {:paths  ["src/hive_agent/events/builders.clj" "src/hive_agent/loop/events/bridge.clj"]
   :exempt {}})
