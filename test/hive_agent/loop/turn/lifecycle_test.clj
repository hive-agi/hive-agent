(ns hive-agent.loop.turn.lifecycle-test
  "The turn lifecycle FSM over stub ports: event order, the turn counter,
   compression as a transition, and failure at every port."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-agent.loop.turn.lifecycle :as lifecycle]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- stub-ports
  "Ports scripted by `scenario`: {:tools? b :compress? b :fail stage-or-nil}."
  [{:keys [tools? compress? fail]} events]
  {:call-llm (fn [_messages _turn]
               (if (= :llm-call fail)
                 {:error {:message "llm down"}}
                 {:response (cond-> {:role "assistant" :content "ok"}
                              tools? (assoc :tool_calls [{:id "t1" :name "read"}]))}))
   :exec-tools (fn [calls _turn]
                 (if (= :tool-exec fail)
                   {:error {:message "tool crashed"}}
                   {:results (mapv (fn [c] {:role "tool" :tool_call_id (:id c)}) calls)}))
   :compress? (fn [_data] (boolean compress?))
   :compress (fn [messages _turn]
               (if (= :compress fail)
                 (throw (ex-info "compressor died" {}))
                 {:messages [(last messages)]}))
   :emit! (fn [event] (swap! events conj event))})

(defn scenario->trace
  "Run one turn from turn 3 for `scenario`; the outcome and the event names."
  [scenario]
  (let [events (atom [])
        result (lifecycle/run-turn (stub-ports scenario events)
                                   {:turn 3 :messages [{:role "user" :content "go"}]})]
    {:outcome (:outcome result)
     :turn (:turn result)
     :events (mapv :event @events)}))

(deftrifecta turn-trace-contract
  hive-agent.loop.turn.lifecycle-test/scenario->trace
  {:golden-path "test/golden/loop/turn-lifecycle.edn"
   :cases {:final {:tools? false}
           :tools {:tools? true}
           :tools-compress {:tools? true :compress? true}
           :llm-fails {:fail :llm-call}
           :tool-fails {:tools? true :fail :tool-exec}
           :compress-fails {:tools? true :compress? true :fail :compress}}
   :gen (gen/hash-map :tools? gen/boolean
                      :compress? gen/boolean
                      :fail (gen/elements [nil :llm-call :tool-exec :compress]))
   :pred (fn [{:keys [outcome turn events]}]
           (and (= 4 turn)
                (= :turn/started (first events))
                (contains? #{:turn/ended :turn/failed} (peek events))
                (= (= :error outcome) (= :turn/failed (peek events)))))
   :num-tests 50
   :mutations [["never-fails" (fn [_] {:outcome :final :turn 4
                                       :events [:turn/started :turn/ended]})]
               ["counter-stuck" (fn [_] {:outcome :final :turn 1
                                         :events [:turn/started :turn/ended]})]]})

(deftest events-arrive-in-transition-order
  (is (= [:turn/started :turn/llm-responded :turn/tools-executed
          :turn/compressed :turn/ended]
         (:events (scenario->trace {:tools? true :compress? true})))))

(deftest a-text-reply-ends-the-loop-and-tools-continue-it
  (is (= :final (:outcome (scenario->trace {:tools? false}))))
  (is (= :continue (:outcome (scenario->trace {:tools? true})))))

(deftest the-turn-counter-is-monotonic-across-turns
  (let [ports (stub-ports {:tools? true} (atom []))
        turns (->> {:turn 0 :messages []}
                   (iterate #(lifecycle/run-turn ports %))
                   (drop 1)
                   (take 3)
                   (mapv :turn))]
    (is (= [1 2 3] turns))))

(deftest a-failing-port-fails-the-turn-at-its-stage
  (doseq [[scenario stage] [[{:fail :llm-call} :llm-call]
                            [{:tools? true :fail :tool-exec} :tool-exec]
                            [{:tools? true :compress? true :fail :compress} :compress]]]
    (let [result (lifecycle/run-turn (stub-ports scenario (atom []))
                                     {:turn 0 :messages []})]
      (testing (str stage)
        (is (= :error (:outcome result)))
        (is (= stage (:failed-stage result)))
        (is (string? (get-in result [:error :message])))))))

(deftest a-throwing-observer-never-changes-the-turn
  (let [ports (assoc (stub-ports {:tools? true} (atom []))
                     :emit! (fn [_] (throw (ex-info "observer died" {}))))]
    (is (= :continue (:outcome (lifecycle/run-turn ports {:turn 0 :messages []}))))))

(deftest compression-replaces-history
  (let [result (lifecycle/run-turn (stub-ports {:tools? true :compress? true} (atom []))
                                   {:turn 0 :messages [{:role "user"} {:role "user"}]})]
    (is (= 1 (count (:messages result))))))
