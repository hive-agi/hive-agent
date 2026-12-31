(ns hive-agent.swarm.wip-queue.unanswered-start-test
  "A start that never answers, or answers after the line gave up on it."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.wip-queue :as queue]
            [hive-agent.swarm.wip-queue.stub :refer [ask ends! full-host told waiting]]))

(def ^:private ten-minutes 600000)

(defn- x-starts
  "{:port :start}: the line has begun to start x, and (@start) lets it answer."
  []
  (let [start (atom nil)
        port  (assoc (full-host) :async! #(reset! start %))]
    (queue/admit! port [(ask "x")])
    (queue/admit! port [(ask "y")])
    (ends! port "r1")
    (queue/pump! port)
    {:port port :start start}))

(defn- wait! [{:keys [world]} ms] (swap! world update :now + ms))

(deftest a-start-that-never-answers-gives-its-place-to-the-next
  (let [{:keys [port]} (x-starts)]
    (wait! port (dec ten-minutes))
    (is (= [] (queue/pump! port)) "a slow start keeps its place")
    (wait! port 1)
    (is (= ["y"] (queue/pump! port)))
    (is (= ["y"] (map :id (vals (:reserved @(:state* port))))))
    (is (= [["x" :error]] (told port)))
    (is (str/includes? (:message (first (:shouts @(:world port)))) "has not answered for 10 min"))
    (testing "and the end of the line does not matter"
      (let [{:keys [port]} (x-starts)]
        (queue/cancel! port "coordinator:c" "y")
        (wait! port ten-minutes)
        (queue/pump! port)
        (is (= {} (:reserved @(:state* port))))))))

(deftest an-answer-that-comes-too-late-changes-no-place
  (doseq [[answer heard] {{:ok? true}                                [["x" :error] ["x" :progress]]
                          {:error "card is claimed"}                 [["x" :error]]
                          {:error "heap" :retry-ms 1000 :hold :heap} [["x" :error]]}]
    (testing (pr-str answer)
      (let [{:keys [port start]} (x-starts)
            answer-x             @start
            line                 #(select-keys @(:state* port) [:waiting :reserved])]
        (swap! (:world port) assoc-in [:answers "x"] answer)
        (wait! port ten-minutes)
        (queue/pump! port)
        (let [before (line)]
          (answer-x)
          (is (= before (line))))
        (is (= {} (:abandoned @(:state* port))) "nothing is remembered of it")
        (is (= [] (waiting port)))
        (is (= heard (told port)))))))

(deftest a-start-the-line-gave-up-on-gets-no-other-place
  (let [{:keys [port]} (x-starts)
        [ticket place] (first (:reserved @(:state* port)))
        its-gate       (assoc port :ticket (constantly ticket))]
    (is (= "x" (:id place)))
    (queue/cancel! port "coordinator:c" "y")
    (wait! port ten-minutes)
    (queue/pump! port)
    (swap! (:world port) assoc :rows [])
    (is (str/includes? (str (queue/admit! its-gate [(ask "x")])) "the line gave up on this start"))
    (is (nil? (queue/admit! its-gate [(ask "child-of-x")])) "that holds for x alone")
    (is (nil? (queue/admit! port [(ask "x")])) "and x may be asked for again by another call")))
