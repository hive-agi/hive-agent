(ns hive-agent.runtime.turn-limit-test
  "A member's :max-turns bounds a subscription run: the driver counts the tool
   steps its CLI reports and stops the run past the cap, and a driver that
   cannot count is refused rather than run uncapped."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-spi.addon.headless :as headless]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.substrate :as sub]
            [hive-agent.runtime.acp :as acp]
            [hive-agent.runtime.codex :as codex]
            [hive-agent.runtime.codex-driver :as codex-driver]
            [hive-agent.runtime.kimi-driver :as kimi-driver]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.native-control-test :as nc]
            [hive-agent.runtime.rpc-driver-test :as fixture]
            [hive-agent.runtime.worker :as worker]))

;;; ------------------------------------------------------------------- pure

(deftest the-gate-trips-only-past-the-cap
  (let [cancel (atom false)
        g (worker/turn-gate 2 #(deref cancel))]
    (dotimes [_ 2] ((:step! g)))
    (is (not ((:over? g))) "reaching the cap is allowed")
    (is (not ((:stop? g))))
    ((:step! g))
    (is ((:over? g)))
    (is ((:stop? g)))
    (is (= {:state :failed :error :run/turn-limit} (worker/capped g {:state :cancelled}))))
  (let [cancel (atom false)
        g (worker/turn-gate nil #(deref cancel))]
    (dotimes [_ 100] ((:step! g)))
    (is (not ((:stop? g))) "no cap, no limit")
    (reset! cancel true)
    (is ((:stop? g)) "cancellation still stops an uncapped run")
    (is (= {:state :cancelled} (worker/capped g {:state :cancelled})))))

(defrecord CappableStub [run-fn]
  worker/ITurnLimit
  (limit-turns [this n] (assoc this :max-turns n))
  worker/INativeExecution
  (execute! [this id task emit! cancelled?] (run-fn this id task emit! cancelled?)))

(deftest with-turn-limit-binds-refuses-or-leaves-alone
  (let [d (->CappableStub nil)]
    (is (identical? d (worker/with-turn-limit d nil)))
    (is (= 5 (:max-turns (worker/with-turn-limit d 5))))
    (is (= :worker/invalid-turn-limit
           (:error (ex-data (is (thrown? Exception (worker/with-turn-limit d 0)))))))
    (is (= :worker/turn-limit-unsupported
           (:error (ex-data (is (thrown? Exception
                                         (worker/with-turn-limit (nc/->DriverStub nil) 5))))))
        "a driver that cannot count steps is refused, never run uncapped")))

(deftest tool-steps-are-recognised-on-both-wires
  (let [tool-call {:method "session/update"
                   :params {:sessionId "owned" :update {:sessionUpdate "tool_call" :toolCallId "t1"}}}]
    (is (acp/tool-call-start? "owned" tool-call))
    (is (not (acp/tool-call-start? "other" tool-call)))
    (is (not (acp/tool-call-start? nil tool-call)))
    (is (not (acp/tool-call-start? "owned" (assoc-in tool-call [:params :update :sessionUpdate]
                                                     "tool_call_update")))
        "progress on a call already counted is not a new step"))
  (let [started (fn [type] {:method "item/started"
                            :params {:threadId "th" :turnId "tu" :item {:type type}}})]
    (is (codex/tool-step? "th" "tu" (started "commandExecution")))
    (is (codex/tool-step? "th" "tu" (started "fileChange")))
    (is (not (codex/tool-step? "th" "tu" (started "agentMessage"))))
    (is (not (codex/tool-step? "th" "other" (started "commandExecution"))))))

;;; ---------------------------------------------------------- native control

(defn- control [driver]
  (let [{:keys [sink release]} (nc/setup (fn [& _] {:state :succeeded}) false)]
    (deliver release true)
    (native/control :stub driver (fn [_] {:ok sink}))))

(def spec {:run/adapter :stub :run/agent-id "owned" :run/task "hello"})

(deftest a-cap-reaches-the-driver-or-the-run-is-refused
  (testing "a driver that can count gets the cap"
    (let [seen (promise)
          c (control (->CappableStub (fn [this & _] (deliver seen (:max-turns this)) {:state :succeeded})))
          h (:ok (run/submit! c (assoc spec :run/limits {:max-turns 7})))]
      (is h)
      (is (= 7 (deref seen 2000 ::timeout)))))
  (testing "a driver that cannot is refused at submit"
    (let [c (control (nc/->DriverStub (fn [& _] {:state :succeeded})))]
      (is (= :run/turn-limit-unsupported
             (:error (run/submit! c (assoc spec :run/limits {:max-turns 7})))))))
  (testing "a malformed cap is an unsupported spec"
    (let [c (control (->CappableStub (fn [& _] {:state :succeeded})))]
      (is (= :run/unsupported-spec (:error (run/submit! c (assoc spec :run/limits {:max-turns 0})))))
      (is (= :run/unsupported-spec (:error (run/submit! c (assoc spec :run/limits {:wall-ms 5}))))))))

(deftest the-oauth-backend-spec-with-a-cap-is-accepted
  (let [seen (promise)
        c (control (->CappableStub (fn [this & _] (deliver seen (:max-turns this)) {:state :succeeded})))
        backend (sub/oauth-backend c (constantly :stub))]
    (headless/headless-spawn! backend {:id "owned"} {:task "hello" :max-turns 3})
    (is (= 3 (deref seen 2000 ::timeout))
        "a wave member with :max-turns runs, and runs capped")))

;;; ----------------------------------------------------------------- drivers

(defn- kimi-runaway
  "A kimi peer whose prompt reports N tool calls and then never finishes."
  [n]
  (fn [method params callbacks]
    (if (= method "session/prompt")
      (do (dotimes [i n]
            ((:on-notification callbacks)
             {:method "session/update"
              :params {:sessionId "owned" :update {:sessionUpdate "tool_call" :toolCallId (str "t" i)}}}))
          [{:error :rpc/timeout}])
      (fixture/kimi-script method params callbacks))))

(deftest kimi-stops-a-run-past-its-cap
  (let [{:keys [factory exited]} (fixture/fixture (kimi-runaway 3))
        d (worker/with-turn-limit (kimi-driver/driver factory) 2)]
    (deliver exited true)
    (is (= {:state :failed :error :run/turn-limit}
           (deref (future (worker/execute! d "run" "hello" identity (constantly false))) 5000 ::hung)))))

(deftest kimi-under-its-cap-runs-to-completion
  (let [{:keys [factory exited]} (fixture/fixture fixture/kimi-script)
        d (worker/with-turn-limit (kimi-driver/driver factory) 2)]
    (deliver exited true)
    (is (= {:state :succeeded} (worker/execute! d "run" "hello" identity (constantly false))))))

(defn- codex-runaway
  "A codex peer whose turn starts N tool items and never completes."
  [n]
  (fn [method params callbacks]
    (if (= method "turn/start")
      (do ((:on-notification callbacks)
           {:method "item/started" :params {:threadId "thread" :turnId "turn" :item {:type "agentMessage"}}})
          (dotimes [_ n]
            ((:on-notification callbacks)
             {:method "item/started" :params {:threadId "thread" :turnId "turn" :item {:type "commandExecution"}}}))
          [{:ok {:turn {:id "turn" :status "inProgress"}}}])
      (fixture/codex-script method params callbacks))))

(deftest codex-stops-a-run-past-its-cap
  (let [{:keys [factory exited]} (fixture/fixture (codex-runaway 3))
        d (worker/with-turn-limit (codex-driver/driver factory) 2)]
    (deliver exited true)
    (is (= {:state :failed :error :run/turn-limit}
           (deref (future (worker/execute! d "run" "hello" identity (constantly false))) 5000 ::hung)))))

(deftest codex-counts-only-tool-items
  (let [{:keys [factory exited]} (fixture/fixture (codex-runaway 0))
        cancel (atom false)
        d (worker/with-turn-limit (codex-driver/driver factory) 1)
        job (future (worker/execute! d "run" "hello" identity #(deref cancel)))]
    (deliver exited true)
    (is (= ::pending (deref job 300 ::pending)) "an agent message is not a tool step")
    (reset! cancel true)
    (is (= {:state :cancelled} (deref job 5000 ::hung)))))
