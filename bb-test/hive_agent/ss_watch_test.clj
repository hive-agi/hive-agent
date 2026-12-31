(ns hive-agent.ss-watch-test
  "The ss-watch poll fold, pure. Runs under babashka: `bb test:bb`."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.ss-watch :as ssw]))

(def ^:private a {"class" "ask" "agent" "l1" "text" "?"})
(def ^:private b {"class" "blocked" "agent" "l2" "text" "stuck"})

(deftest first-drain-positions-at-head-unless-from-start
  (let [{:keys [watch print]} (ssw/step (ssw/initial-watch {}) {:senses [a] :cursor 7 :epoch "e1"})]
    (is (= [] print) "skips the backlog")
    (is (= {:cursor 7 :epoch "e1" :skip? false} watch)))
  (let [{:keys [watch print]} (ssw/step (ssw/initial-watch {:from-start true}) {:senses [a] :cursor 7 :epoch "e1"})]
    (is (= [a] print))
    (is (= 7 (:cursor watch)))))

(deftest same-epoch-advances
  (let [w {:cursor 7 :epoch "e1" :skip? false}
        {:keys [watch print]} (ssw/step w {:senses [b] :cursor 9 :epoch "e1"})]
    (is (= [b] print))
    (is (= {:cursor 9 :epoch "e1" :skip? false} watch))))

(deftest an-unreachable-hive-ends-the-watch-with-a-failure
  (is (= {:misses 1 :exit nil} (ssw/miss {:misses 0} 3)))
  (is (= {:misses 3 :exit 1} (ssw/miss {:misses 2} 3)) "the limit-th miss exits 1")
  (is (= 0 (:misses (ssw/hit {:misses 2}))) "a reachable poll resets the count"))

(deftest epoch-change-debounces-and-resumes
  (let [drain (fn [epoch cursor senses] {:epoch epoch :cursor cursor :senses senses})
        w0 {:cursor 40 :epoch "A" :skip? false}
        {w1 :watch p1 :print} (ssw/step w0 (drain "B" 40 [b]))
        {w2 :watch p2 :print} (ssw/step w1 (drain "A" 40 []))
        {w3 :watch p3 :print} (ssw/step w2 (drain "B" 40 [b]))
        {w4 :watch p4 :print} (ssw/step w3 (drain "B" 40 [b]))
        {w5 :watch p5 :print} (ssw/step w4 (drain "B" 2 [a b]))
        {w6 :watch p6 :print} (ssw/step w5 (drain "A" 2 [a]))
        {w7 :watch p7 :print} (ssw/step w6 (drain "A" 2 [a]))
        {w8 :watch p8 :print} (ssw/step w7 (drain "A" 40 []))]
    (testing "A/B/A flap does not switch or print the stale B batch"
      (is (= [[] [] []] [p1 p2 p3]))
      (is (= 40 (:cursor w2)))
      (is (= "A" (:epoch w2))))
    (testing "stable restart drains B from 0 exactly once"
      (is (= [] p4))
      (is (= 0 (:cursor w4)))
      (is (= [a b] p5))
      (is (= 2 (:cursor w5))))
    (testing "return to A resumes its saved cursor without replay"
      (is (= [[] [] []] [p6 p7 p8]))
      (is (= 40 (:cursor w7)))
      (is (= "A" (:epoch w8))))))

(deftest drain-form-names-the-contract
  (is (re-find #"hive-agent.sixth-sense.api/drain-wire" (ssw/drain-form 3 {}))))

(deftest parent-defaults-to-the-calling-agent
  (let [env {"BB_MCP_SENSE_PARENT" "coordinator:s1" "CLAUDE_SWARM_SLAVE_ID" "ling-9"}]
    (testing "absent --parent: BB_MCP_SENSE_PARENT, then CLAUDE_SWARM_SLAVE_ID"
      (is (= "coordinator:s1" (:parent (ssw/parse-args env []))))
      (is (= "ling-9" (:parent (ssw/parse-args {"CLAUDE_SWARM_SLAVE_ID" "ling-9"} ["--class" "ask"]))))
      (is (= "ling-9" (:parent (ssw/parse-args {"BB_MCP_SENSE_PARENT" "" "CLAUDE_SWARM_SLAVE_ID" "ling-9"} []))) "blank is unset")
      (is (nil? (:parent (ssw/parse-args {} []))) "no env: no filter"))
    (testing "HIVE_COORDINATOR_ID is not a source (set nowhere; not the recorded parent)"
      (is (nil? (:parent (ssw/parse-args {"HIVE_COORDINATOR_ID" "coord"} [])))))
    (testing "an explicit --parent wins"
      (is (= "coordinator:s2" (:parent (ssw/parse-args env ["--parent" "coordinator:s2"])))))
    (testing "'*' or 'all' lifts the filter, from the flag or the env"
      (doseq [v ["*" "all"]]
        (is (nil? (:parent (ssw/parse-args env ["--parent" v]))) v)
        (is (nil? (:parent (ssw/parse-args {"BB_MCP_SENSE_PARENT" v "CLAUDE_SWARM_SLAVE_ID" "ling-9"} []))) v)
        (is (not (re-find #":parent" (ssw/drain-form 0 (ssw/parse-args env ["--parent" v])))))))
    (testing "the other args still parse"
      (is (= {:parent "coordinator:s1" :projects ["p"] :classes ["ask" "error"] :from-start true}
             (ssw/parse-args env ["--project" "p" "--class" "ask" "--from-start" "--class" "error"]))))))
