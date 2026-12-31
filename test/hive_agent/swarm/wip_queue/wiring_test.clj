(ns hive-agent.swarm.wip-queue.wiring-test
  "The line of waiting spawns as it runs in the host: the real ports, the real
   worker and the real spawn gate. Only the vars of hive-mcp are stubs."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.sixth-sense.host-pressure :as host-pressure]
            [hive-agent.swarm.spawn-gate :as gate]
            [hive-agent.swarm.wip-queue :as queue]
            [hive-agent.swarm.wip-queue.host :as host]
            [hive-dsl.resolve :as resolve]))

(def ^:private world (atom nil))

(def ^:private state* @#'queue/state*)

(defn- works! [id]
  (swap! world update :rows conj {:slave/id id :slave/spawned-by "coordinator:c" :slave/status :working}))

(defn- ends! [id] (swap! world update :rows (partial filterv #(not= id (:slave/id %)))))

(def ^:private host-vars
  {'hive-mcp.config.core/get-in-config
   (fn [path & [default]] (if (= host/config-key path) (:config @world) default))
   'hive-mcp.swarm.datascript/get-all-slaves     #(:rows @world)
   'hive-mcp.tools.agent.spawn/spawner           (fn [params] (or (:_caller_id params) ""))
   'hive-mcp.tools.agent.spawn/spawn-grant       (fn [_ _ _] {:grant nil :depth 1})
   'hive-mcp.tools.consolidated.agent/handle-gated-spawn
   (fn [{:keys [name] :as params}]
     (if-let [text (gate/gate :spawn params)]
       {:type "text" :text text :isError true}
       (do (works! name)
           {:type "text" :text "{\"success\":true}"})))
   'hive-mcp.hivemind.core/shout!                (fn [id event _] (swap! world update :shouts conj [id event]))})

(def ^:private an-hour 3600000)

(use-fixtures :each
  (fn [t]
    (reset! world {:config {:enabled? true :places {:ok 1}} :rows [] :shouts []})
    (let [before @state*]
      (try
        (reset! state* {:waiting [] :reserved {} :arrivals 0})
        (with-redefs [resolve/try-resolve   host-vars
                      host-pressure/current (constantly {:state :ok})
                      gate/*slave-rows*     #(:rows @world)
                      queue/tick-ms         an-hour
                      queue/after-run-ms    0]
          (t))
        (finally (queue/uninstall!)
                 (reset! state* before))))))

(defn- spawn! [id]
  (gate/gate :spawn {:type "ling" :name id :cwd "/tmp/x" :task "do it" :model "venice:qwen"
                     :parent "coordinator:c" :_caller_id "coordinator:c"}))

(defn- at-work? [id] (some #(= id (:slave/id %)) (:rows @world)))

(defn- soon?
  "Does (f) become true within three seconds?"
  [f]
  (loop [left 300]
    (cond (f) true, (zero? left) false, :else (do (Thread/sleep 10) (recur (dec left))))))

(def ^:private older-workers (atom #{}))

(defn- workers
  "The threads of the line that this test started."
  []
  (into #{} (filter #(and (= "swarm-wip-queue" (.getName ^Thread %)) (.isAlive ^Thread %)
                          (not (@older-workers %))))
        (keys (Thread/getAllStackTraces))))

(deftest the-end-of-a-run-frees-its-place-and-pumps-the-line
  (queue/install!)
  (testing "a holds its place by the reservation alone, the registry shows no row"
    (is (nil? (spawn! "a")))
    (is (str/starts-with? (spawn! "b") "QUEUED"))
    (Thread/sleep 50)
    (is (not (at-work? "b"))))
  (dispatch/emit! [:loop/turn-ended {:agent-id "a"}])
  (Thread/sleep 50)
  (is (not (at-work? "b")) "only the end of a run counts")
  (dispatch/emit! [:loop/session-ended {:agent-id "a"}])
  (is (soon? #(at-work? "b")))
  (is (soon? #(some #{["b" :progress]} (:shouts @world)))))

(deftest a-slow-ticker-looks-at-the-line-without-any-event
  (with-redefs [queue/tick-ms 20]
    (queue/install!)
    (works! "r1")
    (is (str/starts-with? (spawn! "b") "QUEUED"))
    (Thread/sleep 100)
    (is (not (at-work? "b")) "r1 has the only place")
    (ends! "r1")
    (is (soon? #(at-work? "b")))))

(deftest a-queued-answer-wakes-the-pump
  (queue/install!)
  (let [op   (fn [id] {:type "ling" :name id :cwd "/tmp/x" :task "do it" :model "venice:qwen"
                       :parent "coordinator:c" :_caller_id "coordinator:c"})
        text (gate/gate :batch-spawn {:operations [(op "a") (op "b")]})]
    (is (str/includes? text "a starts now"))
    (is (soon? #(at-work? "a")))
    (is (not (at-work? "b")))))

(deftest the-line-knows-who-really-asked
  (works! "r1")
  (spawn! "b")
  (is (= [["coordinator:c" "coordinator:c" #{"coordinator:c"}]]
         (map (juxt :spawner :swarm :ancestors) (:waiting @state*)))))

(deftest uninstall-stops-the-worker-and-keeps-the-line
  (reset! older-workers #{})
  (reset! older-workers (workers))
  (queue/install!)
  (works! "r1")
  (spawn! "b")
  (is (soon? #(seq (workers))))
  (queue/uninstall!)
  (is (soon? #(empty? (workers))))
  (ends! "r1")
  (dispatch/emit! [:loop/session-ended {:agent-id "r1"}])
  (Thread/sleep 50)
  (is (not (at-work? "b")))
  (is (= ["b"] (map :id (:waiting @state*))))
  (testing "the next install takes the line up again, with one worker"
    (queue/install!)
    (queue/install!)
    (dispatch/emit! [:loop/session-ended {:agent-id "r1"}])
    (is (soon? #(at-work? "b")))
    (is (soon? #(= 1 (count (workers)))))))
