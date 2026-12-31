(ns hive-agent.loop.liveness-test
  "A kill ends the loop at its next turn boundary at the latest, and a ling
   whose loop is still finishing a turn stays registered as :aborting until
   that loop has exited, so the kill can be retried. A kill also reaches a
   live loop the backend's own registry does not hold."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-contracts.agent.ports :as agentic]
            [hive-contracts.agent.session-state :as ss]
            [hive-spi.addon.headless :as headless]
            [hive-agent.loop.bb-agentic :as bb]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.liveness :as liveness]
            [hive-agent.loop.run-guard :as run-guard]))

(use-fixtures :each (fn [t]
                      (run-guard/reset-all!) (finished/reset-all!)
                      (try (t) (finally (run-guard/reset-all!) (finished/reset-all!)))))

(defn- wait-until [pred ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (cond (pred) true
            (> (System/currentTimeMillis) deadline) false
            :else (do (Thread/sleep 10) (recur))))))

(deftest kill-targets-are-distinct-by-identity
  (let [a (Object.) b (Object.)]
    (is (= [] (liveness/kill-targets nil nil)))
    (is (= [a] (liveness/kill-targets a nil)))
    (is (= [b] (liveness/kill-targets nil b)))
    (is (= [a] (liveness/kill-targets a a)))
    (is (= [a b] (liveness/kill-targets a b)))))

(deftest a-kill-answer-for-a-running-loop-is-not-a-kill
  (is (= {:killed? true :id "x"} (liveness/kill-answer "x" [{:aborted? true}] nil)))
  (let [a (liveness/kill-answer "x" [{:aborted? true}] (Object.))]
    (is (false? (:killed? a)))
    (is (= :aborting (:state a)))))

(defn- stub-loop
  "A loop whose thread is live while LIVE holds true; ABORTS counts aborts."
  [live aborts]
  (let [state (atom (ss/agent-session-state :session/idle))]
    (reify agentic/IAgenticLoop
      (session-state [_] @state)
      (start! [_ _] {:session-id "stub"})
      (send-message! [_ _] {:sent? false :reason :not-running})
      (collect-response! [_ _] {:timeout true})
      (abort! [_] (swap! aborts inc) (reset! state (ss/agent-session-state :session/aborted))
        {:aborted? true})
      (cost [_] {:total-cost-usd 0.0 :turns 0 :thread-live? @live})
      (transcript [_] []))))

(deftest a-loop-still-in-its-turn-stays-registered-until-it-exits
  (let [live    (atom true)
        aborts  (atom 0)
        backend (adapter/make-agentic-loop-backend (fn [_ _] (stub-loop live aborts)) :test #{})
        ctx     {:id "aborting-ling" :cwd "/wt"}]
    (headless/headless-spawn! backend ctx {})
    (let [first-kill (headless/headless-kill! backend ctx)]
      (is (false? (:killed? first-kill)) "not killed while the loop is still running")
      (is (= :aborting (:state first-kill)))
      (is (= 1 @aborts))
      (is (= :aborting (:slave/status (headless/headless-status backend ctx nil)))
          "still registered, as :aborting"))
    (reset! live false)
    (testing "a retried kill finishes it once the loop has exited"
      (is (true? (:killed? (headless/headless-kill! backend ctx))))
      (is (= 2 @aborts))
      (is (nil? (headless/headless-status backend ctx nil)) "deregistered"))))

(deftest a-kill-reaches-a-live-loop-the-registry-does-not-hold
  (let [aborts  (atom 0)
        loop    (stub-loop (atom false) aborts)
        backend (adapter/make-agentic-loop-backend (fn [_ _] (throw (ex-info "unused" {}))) :test #{})]
    (is (run-guard/claim! "wave-ling" loop (constantly true)))
    (is (true? (:killed? (headless/headless-kill! backend {:id "wave-ling"}))))
    (is (= 1 @aborts) "the run-guard's live loop was aborted")))

(deftest a-bb-run-killed-mid-call-makes-no-further-turn
  (let [gate    (promise)
        calls   (atom 0)
        llm-fn  (fn [_ _]
                  (swap! calls inc)
                  ;; A tool call that ignores interrupts: it returns only when
                  ;; the gate opens.
                  (loop []
                    (when-not (try (deref gate 20 nil)
                                   (catch InterruptedException _ignored-like-a-stuck-tool nil))
                      (recur)))
                  {:tool_calls [{:id "c1" :type "function"
                                 :function {:name "bash" :arguments "{}"}}]})
        backend (adapter/make-agentic-loop-backend
                 (fn [id cfg]
                   (bb/make-bb-agentic-loop
                    (assoc cfg :agent-id id :chat-points? false :stall-ms 0
                           :shout-fn (fn [_ _ _] nil) :llm-fn llm-fn)))
                 :test #{})
        ctx     {:id "bb-mid-call" :cwd "/tmp"}]
    (headless/headless-spawn! backend ctx {:task "work" :first-turn-grace-ms 0})
    (is (wait-until #(= 1 @calls) 5000) "the first turn is in flight")
    (let [k (headless/headless-kill! backend ctx)]
      (is (false? (:killed? k)))
      (is (= :aborting (:state k))))
    (is (= :aborting (:slave/status (headless/headless-status backend ctx nil)))
        "the run's own end does not unregister a loop whose thread still runs")
    (deliver gate true)
    (is (wait-until #(nil? (headless/headless-status backend ctx nil)) 5000)
        "unregistered once the loop thread has returned at its turn boundary")
    (is (= 1 @calls) "no turn after the kill: the thread has returned, so none can follow")))
