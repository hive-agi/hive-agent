(ns hive-agent.sixth-sense.classes-contract-test
  "Trifectas from the registered contracts of hive-agent.sixth-sense.classes,
   and its coverage gate. The predicates decide what a coordinator perceives,
   so each relation pins the reading a mutant would change."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

(def ^:private ET
  [:enum :completed :done "done" :Finished :error "failed" :progress "progress"
   :truncated :context-overflow :blocked "conversation/ask" :parked " " nil])

(def ^:private GenShout
  "Shouts across the event types and the fields the predicates read."
  [:map
   [:event-type {:optional true} ET]
   [:event_type {:optional true} ET]
   [:message {:optional true} [:maybe [:enum "FAILED: step 3" "  FAILED: x" "done?" "QUESTION: which"
                                       "tried X? no, continuing" "prompt is too long" "" "ok"]]]
   [:deliberate? {:optional true} [:maybe [:enum true false "true" "false"]]]
   [:data {:optional true}
    [:maybe [:map
             [:termination {:optional true} [:maybe [:enum :completed :done :max-turns "budget" :constraint-hit]]]
             [:error/type {:optional true} [:maybe [:enum :context-overflow "context-overflow" :auth]]]
             [:reason {:optional true} [:maybe [:enum :llm/backoff "llm/backoff" :llm/queued :other]]]
             [:status {:optional true} [:maybe [:enum 429 "429" " 429 " 500]]]]]]])

(defn- et [s] (classes/event-type s))

(deftrifecta-from-schema event-type
  hive-agent.sixth-sense.classes/event-type
  {:in          GenShout
   :out         [:maybe :keyword]
   :rel         (fn [s t]
                  (let [raw (classes/raw-event-type s)]
                    (cond (nil? raw) (nil? t)
                          (#{:done :Finished} raw) (= :completed t)
                          (= :failed raw) (= :error t)
                          (= :context-overflow raw) (= :context-death t)
                          :else (= raw t))))
   :golden-path "test/golden/sixth-sense/classes-event-type.edn"
   :num-tests   200})

(deftrifecta-from-schema truncated
  hive-agent.sixth-sense.classes/truncated?
  {:in          GenShout
   :out         :boolean
   :rel         (fn [s r]
                  (= r (or (= :truncated (et s))
                           (and (= :completed (et s))
                                (some? (get-in s [:data :termination]))
                                (not (#{:completed :done} (keyword (name (get-in s [:data :termination])))))))))
   :golden-path "test/golden/sixth-sense/classes-truncated.edn"
   :num-tests   200})

(deftrifecta-from-schema context-death
  hive-agent.sixth-sense.classes/context-death?
  {:in          GenShout
   :out         :boolean
   :rel         (fn [s r]
                  (cond (= :context-death (et s)) (true? r)
                        (not= :error (et s)) (false? r)
                        :else (= r (or (some? (#{:context-overflow "context-overflow"} (get-in s [:data :error/type])))
                                       (str/includes? (str (:message s)) "prompt is too long")))))
   :golden-path "test/golden/sixth-sense/classes-context-death.edn"
   :num-tests   200})

(deftrifecta-from-schema rate-limited
  hive-agent.sixth-sense.classes/rate-limited?
  {:in          GenShout
   :out         :boolean
   :rel         (fn [s r]
                  (let [{:keys [reason status]} (:data s)]
                    (= r (boolean (and (= :progress (et s))
                                       (or (= :llm/queued reason)
                                           (and (#{:llm/backoff "llm/backoff"} reason)
                                                (#{429 "429" " 429 "} status))))))))
   :golden-path "test/golden/sixth-sense/classes-rate-limited.edn"
   :num-tests   200})

(deftrifecta-from-schema question-progress
  hive-agent.sixth-sense.classes/question-progress?
  {:in          GenShout
   :out         :boolean
   :rel         (fn [s r]
                  (= r (boolean (and (= :progress (et s))
                                     (#{true "true"} (:deliberate? s))
                                     (#{"done?" "QUESTION: which"} (:message s))))))
   :golden-path "test/golden/sixth-sense/classes-question-progress.edn"
   :num-tests   200})

(deftrifecta-from-schema overlay
  hive-agent.sixth-sense.classes/overlay
  {:in          [:cat [:map-of [:enum :a :b :c] :int]
                 [:map-of [:enum :a :b :d] [:or :int [:= :hive-agent.sixth-sense.classes/removed]]]]
   :out         [:maybe :map]
   :rel         (fn [[base regs] out]
                  (every? (fn [k] (let [r (get regs k ::none)]
                                    (cond (= r :hive-agent.sixth-sense.classes/removed) (not (contains? out k))
                                          (= r ::none) (= (get base k) (get out k))
                                          :else (= r (get out k)))))
                          [:a :b :c :d]))
   :golden-path "test/golden/sixth-sense/classes-overlay.edn"
   :num-tests   200})

(deftest classify-under-the-builtin-registry
  (let [reg classes/default-registry]
    (testing "priority: context death beats the error it arrives as"
      (is (= :sense/context-death (classes/classify reg {:event-type "failed" :message "prompt is too long"})))
      (is (= :sense/error (classes/classify reg {:event-type :error :message "boom"}))))
    (testing "a limit beats a plain completion"
      (is (= :sense/truncated (classes/classify reg {:event-type :done :data {:termination :max-turns}})))
      (is (= :sense/completed (classes/classify reg {:event-type :done :data {:termination :completed}}))))
    (testing "telemetry progress is no sense; a deliberate question is an ask"
      (is (nil? (classes/classify reg {:event-type :progress :message "bb-ling turn 3"})))
      (is (= :sense/ask (classes/classify reg {:event-type :progress :deliberate? true :message "merge now?"})))
      (is (= :sense/progress (classes/classify reg {:event-type :progress :deliberate? true :message "halfway"})))
      (is (= :sense/error (classes/classify reg {:event-type :progress :deliberate? true :message "FAILED: x?"}))))
    (testing "a throwing predicate never classifies"
      (let [reg (classes/with-class {} {:sense/class :sense/boom :perceives? (fn [_] (throw (ex-info "x" {})))})]
        (is (nil? (classes/classify reg {:event-type :error})))))
    (testing "registry values"
      (is (contains? (classes/class-set reg) :sense/host-pressure))
      (is (= :sense.ask/question-progress
             (classes/registration-key (some #(when (:id %) %) classes/builtin-specs))))
      (is (thrown? clojure.lang.ExceptionInfo (classes/with-class {} {:sense/class :bad/x :perceives? any?})))
      (is (not (contains? (classes/without-class reg :sense/blocked) :sense/blocked))))))

(deftest live-registry-and-aliases
  (try
    (classes/register-alias! :yay :completed)
    (is (= :completed (classes/event-type {:event-type "YAY"})))
    (classes/unregister-alias! :done)
    (is (= :done (classes/event-type {:event-type :done})))
    (classes/register-class! {:sense/class :sense/yay :perceives? #(= "yay" (:message %))})
    (is (= :sense/yay (classes/classify (classes/registry) {:message "yay"})))
    (classes/unregister-class! :sense/completed)
    (is (not (contains? (classes/class-set (classes/registry)) :sense/completed)))
    (is (thrown? clojure.lang.ExceptionInfo (classes/register-alias! "x" :completed)))
    (finally
      (classes/reset-aliases!)
      (classes/reset-registry!)))
  (is (= :completed (classes/event-type {:event-type :done})))
  (is (contains? (classes/class-set (classes/registry)) :sense/completed)))

(deftest-contract-coverage classes-contract-coverage
  {:paths  ["src/hive_agent/sixth_sense/classes.clj"]
   :exempt {}})
