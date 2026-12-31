(ns hive-agent.swarm.owned-sessions-effect-contract-test
  "Trifectas from the registered contracts of
   hive-agent.swarm.owned-sessions-effect, and its coverage gate. `identify`
   is the ownership proof: a mutant that lets it name a process the row's
   marker is not on would let a reap signal someone else's JVM."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.owned-sessions :as owned]
            [hive-agent.swarm.owned-sessions-effect :as fx]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

(def ^:private Ids [:enum "r1" "r2"])

(def ^:private GenProc
  [:map
   [:pid [:int {:min 1 :max 4}]]
   [:argv [:vector {:max 4} [:enum "java" "-Dhive.owned-session=r1" "-J-Dhive.owned-session=r2"
                             "--port" "7001" "7002" "x"]]]
   [:started-at [:enum "t1" "t2"]]
   [:argv-complete? {:optional true} :boolean]])

(def ^:private GenRow
  [:map [:id Ids]
   [:session [:enum "s" "t"]]
   [:owner [:enum "ag" "bg"]]
   [:marked? :boolean]
   [:pid {:optional true} [:int {:min 1 :max 4}]]
   [:proc-start {:optional true} [:enum "t1" "t2"]]])

(defn- carries? [row p] (some (owned/marker-args (:id row)) (map str (:argv p))))

(deftrifecta-from-schema identify
  hive-agent.swarm.owned-sessions-effect/identify
  {:in          [:cat GenRow [:maybe [:vector {:max 4} GenProc]]]
   :out         fx/Identified
   :rel         (fn [[row procs] {:keys [proc gone unproven]}]
                  (let [marked (filter #(carries? row %) procs)]
                    (cond
                      (not (:marked? row)) (some? unproven)
                      (nil? procs)         (some? unproven)
                      proc  (and (= [proc] (vec marked)) (carries? row proc))
                      gone  (and (empty? marked) (not-any? #(false? (:argv-complete? %)) procs))
                      :else (or (> (count marked) 1) (empty? marked)))))
   :golden-path "test/golden/swarm/owned-sessions-effect-identify.edn"
   :num-tests   300})

(deftrifecta-from-schema process-port
  hive-agent.swarm.owned-sessions-effect/process-port
  {:in          GenProc
   :out         [:maybe :int]
   :rel         (fn [p port]
                  (let [argv (:argv p) i (.indexOf ^java.util.List argv "--port")]
                    (= port (when (>= i 0) (some-> (get argv (inc i)) parse-long)))))
   :golden-path "test/golden/swarm/owned-sessions-effect-process-port.edn"
   :num-tests   200})

(deftrifecta-from-schema emacs-entry-proves
  hive-agent.swarm.owned-sessions-effect/emacs-entry-proves?
  {:in          [:cat GenRow GenProc
                 [:map [:name [:enum "s" "t"]] [:agent-id [:enum "ag" "bg"]] [:port [:enum 7001 "7001" 7002]]]]
   :out         :boolean
   :rel         (fn [[row p e] r]
                  (if r
                    (and (= (:session row) (:name e)) (= (:owner row) (:agent-id e))
                         (= (fx/process-port p) (parse-long (str (:port e)))))
                    true))
   :golden-path "test/golden/swarm/owned-sessions-effect-emacs-entry-proves.edn"
   :num-tests   200})

(deftrifecta-from-schema marked-processes
  hive-agent.swarm.owned-sessions-effect/marked-processes
  {:in          [:cat GenRow [:vector {:max 4} GenProc]]
   :out         [:vector fx/Proc]
   :rel         (fn [[row procs] out]
                  (and (every? #(carries? row %) out)
                       (= (count out) (count (filter #(carries? row %) procs)))
                       (= out (sort-by :pid out))))
   :golden-path "test/golden/swarm/owned-sessions-effect-marked-processes.edn"
   :num-tests   200})

(deftest inert-ports-never-touch-anything
  (testing "inert ports: no table, so every row is unproven and nothing is signalled"
    (owned/reset-all!)
    (is (= fx/inert-ports (fx/current-ports)))
    (is (nil? (fx/pin-process! "nope")))
    (is (nil? (fx/pin-later! "nope")))
    (is (= {:id "x" :session "s" :port nil :outcome :unproven
            :reason "no identity marker in its argv (repl type not launched by the clojure CLI)"}
           (fx/stop-row! fx/inert-ports {:id "x" :session "s" :port nil})))
    (is (= {:stopped [] :gone [] :unproven [] :failed [] :handed-off []} (fx/reap-agent! "nobody")))
    (is (= {:stopped [] :gone [] :unproven [] :failed [] :handed-off []} @(fx/reap-agent-async! "nobody" [])))
    (is (true? (fx/await-reaps! 100)))
    (is (= [] (fx/sweep-orphans! fx/inert-ports)))
    (is (= [] (fx/status-rows)))
    (is (re-find #"\"count\":0" (-> (fx/handle-owned-sessions {}) :content first :text)))
    (is (false? (:installed? (fx/install!))) "the test alias keeps host ports out")
    (is (nil? (fx/uninstall!)))))

(deftest ports-and-host-identity
  (let [prev (fx/set-ports! {:now-ms (constantly 7)})]
    (try
      (is (= 7 ((:now-ms (fx/current-ports)))))
      (is (fn? (:signal! (fx/current-ports))) "merged over inert-ports")
      (finally (fx/set-ports! prev))))
  (is (every? fn? (vals (select-keys (fx/host-ports) [:list-sessions :kill-session! :process-table]))))
  (let [h (fx/host-id)]
    (is (string? (:hostname h)))
    (is (re-find #"owned-sessions/h_1/i.edn$" (fx/default-file {:hostname "h 1" :instance "i"})))
    (is (= {"a" {:x 1 :host h}} (fx/stamp-rows {"a" {:x 1}} h)))
    (is (= {} (fx/load-file-rows "/nonexistent/owned.edn" 0 h))))
  (is (or (nil? (fx/host-exec)) (ifn? (fx/host-exec)))))

(deftest-contract-coverage owned-sessions-effect-contract-coverage
  {:paths  ["src/hive_agent/swarm/owned_sessions_effect.clj"]
   :exempt {}})
