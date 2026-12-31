(ns hive-agent.swarm.owned-sessions-verb-test
  "`agent owned-sessions` is contributed under the agent root and answers the
   ledger read-only: owner, age and rss per session. Fake ports; no Emacs."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [clojure.data.json :as json]
            [hive-agent.swarm.owned-sessions :as owned]
            [hive-agent.swarm.owned-sessions-effect :as effect]
            [hive-agent.swarm.tools.agent.verbs :as verbs]))

(use-fixtures :each (fn [f] (owned/reset-all!) (try (f) (finally (owned/reset-all!)))))

(deftest the-verb-is-contributed-under-agent
  (is (contains? verbs/contributions :owned-sessions))
  (is (= verbs/owner (get-in verbs/contributions [:owned-sessions :owner]))))

(deftest the-verb-lists-rows-and-touches-nothing
  (owned/record! (owned/spawn-row "ling-a" {:name "s1" :port 7931} nil 1000 "i1"))
  (let [signals (atom 0)
        ports   {:process-table (constantly [])
                 :signal!       (fn [& _] (swap! signals inc))
                 :kill-session! (fn [& _] (swap! signals inc) {:ok true})
                 :list-sessions (fn [& _] (swap! signals inc) {:ok []})
                 :rss-kb        (constantly nil)
                 :now-ms        (constantly 4000)}
        prior   (effect/set-ports! ports)
        answer  (try (effect/handle-owned-sessions {})
                     (finally (effect/set-ports! prior)))
        body    (json/read-str (get-in answer [:content 0 :text]) :key-fn keyword)]
    (is (zero? @signals))
    (is (= 1 (:count body)))
    (is (= {:session "s1" :owner "ling-a" :port 7931 :age-ms 3000 :status "live"}
           (select-keys (first (:sessions body)) [:session :owner :port :age-ms :status])))))
