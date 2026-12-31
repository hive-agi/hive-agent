(ns hive-agent.swarm.wip-queue.host-test
  "The real ports of the line of waiting spawns, over stubbed vars of the
   hosting hive-mcp."
  (:require [clojure.test :refer [are deftest is testing]]
            [hive-agent.llm.rate-limit-ledger :as ledger]
            [hive-agent.loop.finished-runs :as finished]
            [hive-agent.swarm.spawn-gate :as gate]
            [hive-agent.swarm.card-claims :as claims]
            [hive-agent.swarm.wip-queue.host :as host]
            [hive-agent.tools.caller :as caller]
            [hive-dsl.resolve :as resolve]))

(defmacro with-host
  "Run `body` on a host that has only `vars` {symbol value}."
  [vars & body]
  `(with-redefs [resolve/try-resolve ~vars] ~@body))

(deftest the-grant-is-decided-by-the-rule-the-host-spawns-by
  (let [asked (atom nil)]
    (with-host {'hive-mcp.tools.agent.spawn/spawn-grant
                (fn [asked-by parent requested]
                  (reset! asked [asked-by parent requested])
                  {:grant {"tools" []} :depth 2 :data {:more 1}})}
      (is (= {:grant {"tools" []} :depth 2} (host/authority "lead" {:parent "coordinator:c" :grant {"tools" []}})))
      (is (= ["lead" "coordinator:c" {"tools" []}] @asked))
      (host/authority nil {:parent "lead"})
      (is (= ["" "lead" nil] @asked) "a caller nobody knows is the host's blank one")))
  (testing "a host that cannot say, or that throws, refuses"
    (doseq [vars [{} {'hive-mcp.tools.agent.spawn/spawn-grant (fn [& _] (throw (ex-info "broken" {})))}]]
      (with-host vars
        (is (string? (:refused (host/authority "lead" {}))))))))

(deftest the-registry-is-read-or-says-that-it-cannot-be
  (let [all 'hive-mcp.swarm.datascript/get-all-slaves]
    (with-host {all (constantly (list {:slave/id "r1"}))} (is (= [{:slave/id "r1"}] (host/rows))))
    (with-host {all (constantly nil)} (is (= [] (host/rows)) "no lings is an answer"))
    (with-host {all (fn [] (throw (ex-info "down" {})))} (is (nil? (host/rows))))
    (with-host {} (is (nil? (host/rows))))))

(deftest how-the-last-run-of-an-agent-ended
  (doseq [[termination end] {:aborted :killed, :completed :ended, :max-turns :ended, :parked nil}]
    (finished/record! "ling-e" {:termination termination})
    (is (= end (host/ended "ling-e")) (str termination)))
  (finished/forget! "ling-e")
  (is (nil? (host/ended "ling-e")) "it runs again, or never ran"))

(deftest a-card-is-taken-when-done-or-held-by-a-live-stranger
  (let [why (fn [card & [live]]
              (with-redefs [claims/host-ports (constantly {:read-card     (constantly card)
                                                           :holder-live?  (constantly (not (false? live)))
                                                           :same-session? =})]
                (host/card-taken {:id "x" :card "k" :parent "coordinator:c" :spawner "lead" :ancestors #{"lead" "coordinator:c"}})))]
    (is (= "the card k is done" (why {:status "done"})))
    (is (= "the card k is claimed by stranger" (why {:status "doing" :holder "stranger"})))
    (is (nil? (why {:status "doing" :holder "stranger"} false)) "a dead holder does not count")
    (doseq [own ["x" "lead" "coordinator:c" nil]]
      (is (nil? (why {:status "doing" :holder own})) (str own)))
    (is (nil? (why nil)) "a card nobody can find is the host's to judge"))
  (testing "no card, no claims, or a store that throws holds nobody back"
    (with-redefs [claims/host-ports (constantly {:read-card (fn [_] (throw (ex-info "down" {})))})]
      (is (nil? (host/card-taken {:id "x" :card "k"}))))
    (with-redefs [claims/host-ports (constantly nil)]
      (is (nil? (host/card-taken {:id "x" :card "k"}))))
    (is (nil? (host/card-taken {:id "x"})))))

(deftest a-start-the-provider-holds-back-may-be-tried-again
  (let [start (fn [text]
                (with-host {'hive-mcp.tools.consolidated.agent/handle-gated-spawn
                            (fn [_] {:type "text" :text text :isError true})
                            'hive-agent.swarm.spawn-gate/rate-limit-verdict gate/rate-limit-verdict}
                  (host/start! {:params {:type "ling" :model "gpt-6-sol"}})))]
    (ledger/clear!)
    (is (= {:error "no"} (start "no")))
    (ledger/record-429! :openai 600000)
    (try
      (let [{:keys [error retry-ms hold]} (start "rate-limited")]
        (is (= ["rate-limited" :rate-limit] [error hold]))
        (is (pos? retry-ms)))
      (finally (ledger/clear!)))))

(deftest who-calls-is-the-hosts-own-reading
  (with-host {'hive-mcp.tools.agent.spawn/spawner (fn [{:keys [verified _caller_id]}] (or verified _caller_id ""))}
    (testing "never the parent a call names"
      (are [params id] (= id (host/spawner params) (host/caller params))
        {:parent "lead"}                                   nil
        {:parent "lead" :_caller_id "coordinator:c"}       "coordinator:c"
        {:_caller_id "forged" :verified "coordinator:c"}   "coordinator:c"))
    (testing "a ling calls as itself, whatever request it was started in"
      (binding [caller/*ling-id* "r2"]
        (is (= "r2" (host/caller {:_caller_id "coordinator:c"}))))))
  (testing "a host that cannot say who calls knows nobody"
    (with-host {}
      (is (nil? (host/spawner {:_caller_id "coordinator:c"})))
      (is (nil? (host/caller {:_caller_id "coordinator:c"}))))))
