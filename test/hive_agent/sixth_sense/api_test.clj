(ns hive-agent.sixth-sense.api-test
  "The receptor CONTRACT (api/drain) and the `ss` MCP tool, over the process
   sensorium fed directly (no host)."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.data.json :as json]
            [hive-addon.registry.commands :as cmds]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.schema :as schema]
            [hive-agent.sixth-sense.state :as state]))

(defn- feed! [& shouts]
  (doseq [s shouts] (state/sense! (state/default-sensorium) s)))

(defn- host-shouts
  "A restored log's worth of host-class senses: `n` host-pressure and `n`
   orphan-jvm state changes, spoken by agent host with no parent."
  [n]
  (mapcat (fn [i]
            [{:agent-id "host" :event-type :host-pressure :shout-id (str "hp-" i)
              :message (str "host-pressure tight " i)}
             {:agent-id "host" :event-type :orphan-jvm :shout-id (str "oj-" i)
              :message (str "orphan-jvm nrepl pid " i)}])
          (range n)))

(defn- isolated-sensorium
  "Every test here reads the process sensorium. Run it over a fresh,
   store-less one holding a backlog of host senses, never the snapshot
   restored from the real ~/.local/share/hive-agent/sixth-sense.edn, so a
   host-class sense can neither leak in nor go missing by accident."
  [f]
  (let [s (state/->sensorium {:project-fn (constantly nil)})]
    (doseq [sh (host-shouts 30)] (state/sense! s sh))
    (with-redefs [state/default-sensorium (constantly s)]
      (f))))

(use-fixtures :each isolated-sensorium)

(deftest host-class-senses-are-opt-in
  (let [call (fn [p] (json/read-str (:text (tool/handle-ss p))))
        tag  (str (random-uuid))]
    (feed! {:agent-id "t1" :event-type :blocked :message "stuck" :shout-id tag
            :project-id tag :parent-id "coord"})
    (testing "a new consumer scoped to a parent or project hears none of the 60 host senses"
      ;; from=oldest: a new consumer starts at the head, so the backlog this
      ;; test just fed is only read on request
      (is (= ["blocked"] (map #(get % "class") (get (call {:command "drain" :consumer (str "new-" tag) :parent "coord" :from "oldest"}) "senses"))))
      (is (= ["blocked"] (map #(get % "class") (get (call {:command "recent" :projects [tag]}) "senses")))))
    (testing "an unscoped receptor naming no class hears none either, and consumes them"
      (let [r (call {:command "drain" :consumer (str "open-" tag) :parent "*" :from "oldest"})]
        (is (= ["blocked"] (map #(get % "class") (get r "senses"))))))
    (testing "naming the class hears the host, whatever parent the receptor names"
      (let [r (call {:command "recent" :limit 100 :parent "coord" :classes ["host-pressure"]})]
        (is (= 30 (count (get r "senses"))))
        (is (every? #(= "host-pressure" (get % "class")) (get r "senses"))))
      (is (= 30 (count (get (call {:command "recent" :limit 100 :classes ["orphan-jvm"]}) "senses")))))))

(deftest drain-contract
  (let [start (:cursor (api/drain {:cursor nil :receptor nil}))
        tag   (str (random-uuid))]
    (feed! {:agent-id "c1" :event-type :completed :message "ok" :shout-id (str tag 1)
            :project-id tag :parent-id "coord" :timestamp 5}
           {:agent-id "c2" :event-type :progress :message "turn" :project-id tag}
           {:agent-id "c3" :event-type :ask :message "?" :ask-id (str tag 2) :project-id tag})
    (let [r (api/drain {:cursor start :receptor {:projects [tag]}})]
      (is (schema/valid-drained? r))
      (is (= [:sense/completed :sense/ask] (mapv :sense/class (:senses r))))
      (is (integer? (:cursor r)))
      (is (= #{:senses :cursor :epoch} (set (keys r))))
      (is (= (:epoch r) (state/epoch (state/default-sensorium))))
      (let [r2 (api/drain {:cursor (:cursor r) :receptor {:projects [tag]}})]
        (is (= [] (:senses r2)))
        (is (= (:epoch r) (:epoch r2)) "epoch stable across drains")))
    (testing "wire form"
      (is (= (:epoch (api/drain {})) (:epoch (api/drain-wire {}))))
      (let [[w] (:senses (api/drain-wire {:cursor start :receptor {:projects [tag] :classes ["completed"]}}))]
        (is (= {"id" (str tag 1) "class" "completed" "agent" "c1" "project" tag
                "parent" "coord" "text" "ok" "at" 5}
               (dissoc w "seq")))
        (is (integer? (get w "seq")) "the wire carries the log's stable sequence number")))))

(deftest ss-tool
  (let [call  (fn [p] (let [r (tool/handle-ss p)] [(boolean (:isError r)) (json/read-str (:text r))]))
        tag   (str (random-uuid))
        [_ {c0 "cursor" e0 "epoch"}] (call {:command "drain"})]
    (is (= (state/epoch (state/default-sensorium)) e0) "ss drain carries the epoch")
    (feed! {:agent-id "t1" :event-type :blocked :message "stuck" :shout-id tag :project-id tag})
    (let [[err? {:strs [senses cursor epoch pulse] :as body}] (call {:command "drain" :cursor c0 :projects [tag]})]
      (is (not err?))
      (is (= #{"senses" "cursor" "epoch" "pulse"} (set (keys body))))
      (is (= e0 epoch))
      (is (= ["blocked"] (map #(get % "class") senses)))
      (is (= [["t1" "blocked"]] (map (juxt #(get % "agent") #(get % "state")) pulse))
          "the blocked ling is alive under the same receptor")
      (is (> cursor c0)))
    (is (= ["stuck"] (map #(get % "text") (get (second (call {:command "recent" :limit 50 :projects [tag]})) "senses"))))
    (is (= {"receptor" {"parent" nil "projects" [tag] "classes" ["ask"]}}
           (second (call {:command "tune" :projects [tag] :classes ["ask"]}))))
    (is (= {"parent" nil "projects" nil "classes" nil}
           (get (second (call {:command "tune"})) "receptor")))
    (is (first (call {:command "nope"})))
    (is (first (call {:command "reply" :to "" :message "x"})))
    (is (= ["stuck"] (map #(get % "text") (get (second (call {:command "ss recent" :projects [tag]})) "senses")))
        "subdomain-qualified verb dispatches too")))

(deftest swarm-contribution-mounts-as-ss-subdomain
  (let [{:keys [handler params description]} (get tool/swarm-contribution "ss")]
    (is (= #{:_handler :help :tune :drain :wait :monitor :pulse :recent :reply :status :heavy :leases :grant :pack} (set (keys handler))))
    (is (every? fn? (vals handler)) "leaves are raw fns (the CLI leaf check is fn?)")
    (is (contains? params "cursor"))
    (is (not (contains? params "command")))
    (is (string? description))
    (testing "contribute! + retract-all! round trip through the hive-addon seam"
      (let [tool-name (str "ss-test-" (random-uuid))]
        (cmds/contribute! tool-name :hive-agent.sixth-sense tool/swarm-contribution)
        (is (= ["ss"] (keys (cmds/get-commands tool-name))))
        (let [[_ body] ((juxt :isError (comp json/read-str :text)) ((:drain handler) {:command "ss drain"}))]
          (is (integer? (get body "cursor"))))
        (cmds/retract-all! :hive-agent.sixth-sense)
        (is (empty? (cmds/get-commands tool-name)))))
    (testing "a throwing leaf answers an MCP error"
      (is (:isError ((:reply handler) {:to "" :message ""}))))))
