(ns hive-agent.loop.inbox-consumer-test
  "The InboxConsumerPort (hive-agent.loop.inbox-consumer) and the run's
   attachment through it (nats-inbox/attach-port!, bb-agentic start!).

   One case body runs against an in-test STUB held to the port contract and,
   when this JVM carries the host, against the REAL host consume!
   (hive-mcp.nats.inbox-consumer) driven by its own injected :source/:arm!
   ports, with no broker. The real half SKIPS by name when the host is
   absent. No var is redefined: every transport arrives as a port value."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.inbox :as inbox]
            [hive-agent.loop.inbox-consumer :as ic]
            [hive-agent.loop.nats-inbox :as ni]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-contracts.agent.ports :as agentic]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [malli.core :as m]))

(def ^:private ling "ling-port-1")

(use-fixtures :each (fn [t] (ni/forget! ling) (run-guard/reset-all!) (t)
                      (ni/forget! ling) (run-guard/reset-all!)))

(defn- await-until [pred]
  (loop [n 0] (cond (pred) true (> n 300) false :else (do (Thread/sleep 10) (recur (inc n))))))

;; =============================================================================
;; The stub: a durable of messages, held to the port contract
;; =============================================================================

(defn- stub-port
  "An InboxConsumerPort over MSGS (an atom of pending {:id :body :meta}).
   :ack drops the message, :nak keeps it for later, :stop keeps it and the
   rest and stops, calling :on-stop once. LOG records [verdict id]."
  [msgs log {:keys [live?] :or {live? true}}]
  {:live?    (constantly live?)
   :consume! (fn [inbox-id handler {:keys [on-stop]}]
               (swap! log conj [:consume inbox-id])
               (let [run? (atom true)
                     stop (fn [why] (when (compare-and-set! run? true false)
                                      (swap! log conj [:stopped why])
                                      (when (and on-stop (= :handler why)) (on-stop why))))]
                 (future
                   (loop []
                     (when @run?
                       (if-let [m (first @msgs)]
                         (let [v (try (handler m) (catch Throwable _ :nak))]
                           (swap! log conj [v (:id m)])
                           (case v
                             :ack  (do (swap! msgs #(vec (rest %))) (recur))
                             :nak  (do (Thread/sleep 5) (recur))
                             :stop (stop :handler)))
                         (do (Thread/sleep 5) (recur))))))
                 (fn [] (stop :stopped) nil)))})

;; =============================================================================
;; The real host, its own ports injected (no broker)
;; =============================================================================

(defn- host-port-over
  "The real host port, its consume! fed from MSGS through the host's own
   :source/:arm! ports, or nil when the host is absent."
  [msgs log]
  (when (ic/host-port)
    (let [source (fn [_id _opts]
                   (Thread/sleep 5)
                   (let [[before _] (swap-vals! msgs (constantly []))]
                     (mapv (fn [m] {:message m
                                    :ack! #(swap! log conj [:ack (:id m)])
                                    :nak! #(do (swap! log conj [:nak (:id m)])
                                               (swap! msgs conj m))})
                           before)))]
      (ic/host-port {:source source :arm! (fn [_] {}) :wait-ms 10 :retry-ms 10 :nak-ms 10}))))

;; =============================================================================
;; One case body, every port
;; =============================================================================

(defn- port-cases
  "The attachment contract over PORT-FN (fn [msgs log] -> port)."
  [label port-fn]
  (testing (str label ": a message reaches the loop's inbox once, and is acked")
    (let [box  (inbox/make)
          msgs (atom [{:id "p1" :body "one"} {:id "p2" :body "two"}])
          log  (atom [])
          port (port-fn msgs log)]
      (is (ic/port? port))
      (let [token (ni/attach-port! ling #(inbox/offer! box {:role "user" :content %}) port)]
        (is (some? token))
        (is (ni/attached? ling) "the host's delivery chain sees the port reader as attached")
        (is (await-until #(= 2 (:delivered (ni/status ling)))))
        (is (= ["one" "two"] (mapv :content (inbox/drain! box))))
        (testing "a redelivered id is acked and not offered again"
          (swap! msgs conj {:id "p1" :body "one"})
          (is (await-until #(= 1 (:duplicates (ni/status ling)))))
          (is (empty? (inbox/drain! box))))
        (is (true? (ni/detach! ling token)))
        (is (not (ni/attached? ling))))))
  (ni/forget! ling)
  (testing (str label ": a closed inbox stops the reader, the message stays for the next run")
    (let [box  (doto (inbox/make) inbox/close!)
          msgs (atom [{:id "c1" :body "late"}])
          log  (atom [])
          port (port-fn msgs log)
          _    (ni/attach-port! ling #(inbox/offer! box {:role "user" :content %}) port)]
      (is (await-until #(not (ni/attached? ling))) "the reader detached itself")
      (is (not (ni/seen? ling "c1")) "a refused id is not remembered")
      (is (= [{:id "c1" :body "late"}] (filterv #(= "c1" (:id %)) @msgs))
          "the message is still pending in the durable"))))

(deftest the-stub-port-honours-the-attachment-contract
  (port-cases "stub" (fn [msgs log] (stub-port msgs log {}))))

(deftest the-real-host-consumer-honours-the-attachment-contract
  ;; host-port soft-resolves (nil when the host is absent, never a throw):
  ;; the released hive-mcp the :test alias pins predates consume!, so a
  ;; cold run skips this half and a REPL carrying the host tree runs it.
  (if (ic/host-port)
    (port-cases "host" host-port-over)
    (do (println "SKIP the-real-host-consumer-honours-the-attachment-contract: hive-mcp.nats.inbox-consumer absent")
        (is (nil? (ic/host-port)) "an absent host soft-resolves to nil, never a throw"))))

;; =============================================================================
;; No host, no bus: nothing attaches, nothing throws
;; =============================================================================

(deftest no-host-or-no-bus-attaches-nothing
  (testing "the port shape"
    (is (not (ic/port? nil)))
    (is (not (ic/port? {:live? (constantly true)})))
    (is (true? (ic/live? {:consume! identity})) "no :live? counts as live")
    (is (false? (ic/live? {:consume! identity :live? #(throw (ex-info "boom" {}))}))))
  (testing "no port and no host connection (standalone): no reader at all"
    (is (nil? (ni/attach-live! ling (constantly true) nil)))
    (is (not (ni/attached? ling))))
  (testing "a port whose bus is down is never asked to consume"
    (let [log (atom [])]
      (is (nil? (ni/attach-live! ling (constantly true) (stub-port (atom []) log {:live? false}))))
      (is (empty? @log))
      (is (not (ni/attached? ling)))))
  (testing "a port that throws on consume! is a no-op, never an error"
    (is (nil? (ni/attach-live! ling (constantly true)
                               {:consume! (fn [& _] (throw (ex-info "no bus" {})))})))
    (is (not (ni/attached? ling)) "a consume! that never started leaves no attachment"))
  (testing "host-port off-host is nil; on-host it is a port"
    (let [p (ic/host-port)]
      (is (or (nil? p) (ic/port? p))))))

;; =============================================================================
;; The run: start! attaches through the port, finish-run! stops it
;; =============================================================================

(deftest a-run-reads-its-inbox-through-the-port-and-stops-it-at-the-end
  (let [msgs  (atom [])
        log   (atom [])
        port  (stub-port msgs log {})
        gate  (promise)
        seen  (atom [])
        loop* (bba/make-bb-agentic-loop
               {:agent-id ling :max-turns 20 :chat-points? false :stall-ms 0
                :shout-fn (fn [& _]) :reap-fn (fn [_]) :session-reap-fn (fn [_])
                :inbox-consumer port
                :llm-fn (fn [_ state]
                          (swap! seen conj (mapv :content (:budget/notices state)))
                          @gate
                          (if (some #(re-find #"over the bus" (str %)) (mapcat identity @seen))
                            {:content "done"}
                            {:tool_calls [{:id (str (count @seen)) :function {:name "x" :arguments "{}"}}]}))})]
    (agentic/start! loop* {:task "work"})
    (is (await-until #(ni/attached? ling)) "start! attached the port reader")
    (is (= [:consume (ni/inbox-id ling)] (first @log)))
    (swap! msgs conj {:id "bus-1" :body "nudge over the bus"})
    (is (await-until #(some #{[:ack "bus-1"]} @log)) "the run's inbox took it")
    (deliver gate :go)
    (is (await-until #(some (fn [ns] (some #{"nudge over the bus"} ns)) @seen))
        "the message rode the run's next turn")
    (is (= "done" (:result (agentic/collect-response! loop* {:timeout-ms 5000}))))
    (is (await-until #(some #{[:stopped :stopped]} @log)) "finish-run! stopped the consumer")
    (is (not (ni/attached? ling)))))

(deftest a-run-that-ends-before-its-attach-lands-is-detached-at-once
  (let [ended (promise)
        log   (atom [])
        port  {:live?    (constantly true)
               :consume! (fn [inbox-id _handler _opts]
                           (swap! log conj [:consume inbox-id])
                           (deref ended 5000 nil)
                           (swap! log conj :consume-returned)
                           (fn [] (swap! log conj :stopped) nil))}
        loop* (bba/make-bb-agentic-loop
               {:agent-id ling :max-turns 5 :chat-points? false :stall-ms 0
                :shout-fn (fn [_ e _] (when (= :completed e) (deliver ended true)))
                :reap-fn (fn [_]) :session-reap-fn (fn [_])
                :inbox-consumer port
                :llm-fn (fn [_ _] {:content "done"})})]
    (agentic/start! loop* {:task "work"})
    (is (true? (deref ended 0 nil)) "the run ended while consume! was still starting")
    (is (= "done" (:result (agentic/collect-response! loop* {:timeout-ms 5000}))))
    (is (= [[:consume (ni/inbox-id ling)] :consume-returned :stopped] @log)
        "start! stopped the reader its late attach started")
    (is (not (ni/attached? ling)) "no consumer outlives its run")))

(deftest-contract-coverage inbox-consumer-contract-coverage
  {:paths  ["src/hive_agent/loop/inbox_consumer.clj"]
   :exempt {}})

(deftest the-new-nats-inbox-fns-carry-contracts
  (let [schemas (get (m/function-schemas) 'hive-agent.loop.nats-inbox)]
    (doseq [f '[message-verdict attach-port! attach-live!]]
      (is (contains? schemas f) (str f " has an m/=>")))))
