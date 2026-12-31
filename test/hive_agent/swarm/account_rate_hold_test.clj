(ns hive-agent.swarm.account-rate-hold-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-agent.auth.oauth :as oauth]
            [hive-agent.auth.quota-account :as quota]
            [hive-agent.lifecycle.rate-limit-wake :as wake]
            [hive-agent.llm.anthropic :as anthropic]
            [hive-agent.llm.protocol :as llm]
            [hive-agent.llm.rate-limit-ledger :as ledger]
            [hive-agent.llm.request-fsm :as fsm]
            [hive-agent.loop.bb-provider :as bb]
            [hive-agent.loop.rate-limit-park :as park]
            [hive-agent.provider.spawn-route-test :as fixture]
            [hive-agent.swarm.spawn-gate :as gate]
            [hive-spi.agent.spawn-route :as spi]
            [hive-spi.agent.spawn-route.registry :as registry]))

(def ^:private a "aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa")
(def ^:private b "bbbbbbbb-bbbb-bbbb-bbbb-bbbbbbbbbbbb")
(def ^:private start 1800000000000)
(def ^:private hour 3600000)

(deftest the-wire-account-governs-both-admission-doors
  (let [creds (atom {:accessToken "synthetic-original" :accountUuid a})
        router (fixture/router true)
        one-spawn {:type "ling" :parent "coordinator:test" :provider "anthropic"
                   :model "claude-sonnet-5-5" :spawn_mode "headless"}
        resume (assoc one-spawn :resume {:run_id "r"})
        preflight #(spi/preflight router "anthropic")]
    (ledger/clear!)
    (try
      (binding [ledger/*now* (constantly start)
                quota/*active-id* (fn [v] (when (= v :anthropic) (oauth/quota-account-id @creds)))
                fsm/*http-post* (fn [_ _]
                                  {:status 429 :body "{}"
                                   :headers {"retry-after" "45"
                                             "anthropic-ratelimit-unified-status" "rejected"
                                             "anthropic-ratelimit-unified-reset" (str (quot (+ start hour) 1000))
                                             "anthropic-ratelimit-unified-representative-claim" "five_hour"}})]
        (with-redefs [oauth/read-credentials (fn [& _] @creds)
                      oauth/resolve-auth (fn [_] (oauth/auth-type :auth/oauth {:token (:accessToken @creds)}))
                      registry/route-spawn (fn [request] (spi/route-spawn router request))]
          (let [err (try (llm/chat-completion (anthropic/make-provider)
                                              {:model "claude-sonnet-5-5" :messages []})
                         (catch clojure.lang.ExceptionInfo e (bb/ex->error-detail e)))]
            (is (= {:vendor :anthropic :id a} (:rate-limit/account err)))
            (is (= #{[:anthropic a]} (set (keys (ledger/snapshot)))))
            (is (not (str/includes? (pr-str (ledger/snapshot)) "synthetic-original")))
            (is (= (+ start hour) (:opens-at-ms (preflight))))
            (is (= (:message (preflight)) (gate/gate :spawn one-spawn)))
            (is (str/includes? (:message (preflight)) "operator-clear!"))
            (swap! creds assoc :accessToken "synthetic-refreshed")
            (is (= :spawn-route/rate-limited (:error (preflight))))
            (is (string? (gate/gate :spawn one-spawn)))
            (swap! creds dissoc :accountUuid)
            (is (= :spawn-route/rate-limited (:error (preflight))))
            (is (string? (gate/gate :spawn one-spawn)))
            (swap! creds assoc :accountUuid b)
            (is (nil? (preflight)))
            (is (nil? (gate/gate :spawn one-spawn)))
            (is (nil? (gate/gate :spawn resume)))
            (is (nil? (gate/gate :batch-spawn {:operations [one-spawn]})))
            ;; A stale request must not be attributed to the new login.
            (is (nil? (oauth/request-quota-account-id nil "synthetic-original")))
            (swap! creds assoc :accountUuid a)
            (is (= (+ start hour) (:opens-at-ms (preflight))) "switching back still holds A"))))
      (finally (ledger/clear!)))))

(deftest the-durable-park-keeps-its-deadline-until-a-confirmed-eligible-switch
  (let [err {:status 429 :retry-after-ms hour :rate-limit/account {:vendor :anthropic :id a}}
        decision (park/decide err {} start)
        request (park/park-request decision err {:agent-id "parked" :cwd "/tmp"} {:stagger-window-ms 0})
        waiter (assoc request :id "await-1" :status :armed)
        old-hold (ledger/record {} :anthropic start hour 30000 {:account-id a})
        all-held (ledger/record old-hold :anthropic start hour)
        calls (atom [])
        tick (fn [row account holds now]
               (wake/wake-switches! [row] (constantly :anthropic) (constantly account) holds now
                                    (fn [id event] (swap! calls conj [id event]))))]
    (is (= (+ start hour) (:deadline waiter)))
    (is (= {:vendor :anthropic :id a} (get-in waiter [:owner :rate-limit/account])))
    (doseq [now (range start (+ start hour) 5000)]
      (tick waiter a old-hold now))
    (tick waiter nil old-hold start)
    (tick waiter b all-held start)
    (tick (assoc waiter :status :pending) b old-hold start)
    (is (empty? @calls) "an hour of checking does not hand a held park to the resumer")
    (tick waiter b old-hold (+ start 5000))
    (is (= [["await-1" {:type :manual :data {:to "parked" :reason :quota-account-changed}}]] @calls))))
