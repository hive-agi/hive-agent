(ns hive-agent.loop.exit-signal-contract-test
  "Trifectas from the registered contracts of hive-agent.loop.exit-signal and
   hive-agent.loop.time-budget, and their coverage gates."
  (:require [clojure.string :as str]
            [hive-agent.loop.exit-signal :as xs]
            [hive-agent.loop.time-budget :as tb]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

(def ^:private GenExit
  [:map
   [:termination {:optional true} xs/Termination]
   [:error/type {:optional true} [:enum :context-overflow :rate-limit :unknown]]
   [:killed-by {:optional true} [:enum :coordinator :session-registry :reaper]]
   [:error {:optional true} [:or [:string {:max 30}]
                             [:string {:gen/fmap #(apply str % (repeat 510 "e")) :gen/schema [:string {:max 10}]}]]]
   [:run-id {:optional true} [:string {:min 1 :max 8}]]
   [:awaiter-id {:optional true} [:string {:min 1 :max 8}]]])

(deftrifecta-from-schema exit-event
  hive-agent.loop.exit-signal/exit-event
  {:in          GenExit
   :out         xs/TerminalEvent
   :rel         (fn [exit ev]
                  (cond
                    (= :context-overflow (:error/type exit)) (= :context-death ev)
                    (and (= :aborted (:termination exit))
                         (not (contains? #{nil :coordinator} (:killed-by exit)))) (= :error ev)
                    :else (= ev (get xs/termination->event (:termination exit) :error))))
   :golden-path "test/golden/loop/exit-signal-exit-event.edn"
   :num-tests   200})

(deftrifecta-from-schema exit-data
  hive-agent.loop.exit-signal/exit-data
  {:in          GenExit
   :out         xs/ExitData
   :rel         (fn [exit d]
                  (and (= (:termination exit :completed) (:termination d))
                       (= (:run-id exit) (:run-id d))
                       (<= (count (str (:error d))) xs/error-text-max)
                       (= (:error/type d) (:error-type d))
                       (if (= :parked (xs/exit-event exit))
                         (= (:awaiter-id exit) (:awaiter-id d))
                         (not (contains? d :awaiter-id)))
                       (if (xs/failure? exit)
                         (or (nil? (:error exit)) (= (xs/short-error (:error exit)) (:error d)))
                         (not (contains? d :error-type)))))
   :golden-path "test/golden/loop/exit-signal-exit-data.edn"
   :num-tests   200})

(deftrifecta-from-schema result-termination
  hive-agent.loop.exit-signal/result->termination
  {:in          [:map-of (into [:enum] (map first xs/result-discriminators)) :boolean]
   :out         xs/Termination
   :rel         (fn [r t] (= t (or (some (fn [[k v]] (when (get r k) v)) xs/result-discriminators)
                                   :completed)))
   :golden-path "test/golden/loop/exit-signal-result-termination.edn"
   :num-tests   100})

(deftrifecta-from-schema short-error
  hive-agent.loop.exit-signal/short-error
  {:in          [:maybe [:or [:string {:max 40}]
                            [:string {:gen/fmap #(apply str % (repeat 520 "x")) :gen/schema [:string {:max 20}]}]]]
   :out         [:maybe [:string {:max 500}]]
   :rel         (fn [s out] (if (and s (<= (count s) 500)) (= s out)
                              (or (nil? s) (and (= 500 (count out)) (str/ends-with? out "…")))))
   :golden-path "test/golden/loop/exit-signal-short-error.edn"
   :num-tests   100})

(deftrifecta-from-schema time-budget-deadline
  hive-agent.loop.time-budget/deadline
  {:in          [:cat [:int {:min 0 :max 100000}] [:int {:min -5 :max 5000}]]
   :out         [:maybe [:int {:min 0}]]
   :rel         (fn [[start ms] d] (if (pos? ms) (= d (+ start ms)) (nil? d)))
   :golden-path "test/golden/loop/time-budget-deadline.edn"
   :num-tests   100})

(deftrifecta-from-schema time-budget-result-text
  hive-agent.loop.time-budget/result-text
  {:in          [:cat [:maybe [:string {:max 30}]] [:int {:min 1 :max 9999}]]
   :out         :string
   :rel         (fn [[c ms] s] (and (str/includes? s tb/marker) (str/includes? s (str ms))
                                    (if (seq c) (str/starts-with? s c) (str/starts-with? s tb/marker))))
   :golden-path "test/golden/loop/time-budget-result-text.edn"
   :num-tests   100})

(deftest-contract-coverage exit-signal-contract-coverage
  {:paths  ["src/hive_agent/loop/exit_signal.clj" "src/hive_agent/loop/time_budget.cljc"]
   :exempt {}})
