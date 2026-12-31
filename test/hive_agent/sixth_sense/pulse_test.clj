(ns hive-agent.sixth-sense.pulse-test
  "The pulse: who is alive and working, beside the senses. Pure fold first,
   then the sensorium and the `ss` verbs over an injected clock and the
   sense port (no host)."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.pulse :as pulse]
            [hive-agent.sixth-sense.state :as state]))

(defn- progress [agent turn & {:as more}]
  (merge {:agent-id agent :event-type :progress
          :message (str "bb-ling turn " turn " — tool_calls=[\"bash\" \"read_file\"]")
          :data {:parent-id "coordinator:1" :project-id "bookstore"
                 :task "Card 42: fix the alias rig"}}
         more))

(defn- shout [agent event-type message]
  {:agent-id agent :event-type event-type :message message
   :data {:parent-id "coordinator:1" :project-id "bookstore" :run-id (str agent "-run")}})

(defn- perceived [s] (core/perceive classes/default-registry core/open-receptor s 0))

(defn- hear
  "Fold `[shout at]` pairs into a pulse, perceiving each as the live path does."
  [pairs]
  (reduce (fn [p [s at]] (pulse/beat p (:agent-id s) s (perceived s) at))
          pulse/empty-pulse pairs))

(def ^:private mine {:receptor/parent "coordinator:1"})

;; =============================================================================
;; Pure fold
;; =============================================================================

(deftest a-progress-shout-is-a-working-beat
  (let [p (hear [[(progress "l1" 35) 1000]])]
    (is (= [{"agent" "l1" "state" "working" "idle-ms" 500 "turn" 35
             "tools" ["bash" "read_file"] "project" "bookstore"
             "task" "Card 42: fix the alias rig"}]
           (pulse/view p mine 1500)))
    (testing "an explicit :turn and :tools win over the rendered text"
      (is (= {"turn" 7 "tools" ["grep"]}
             (-> (hear [[(assoc-in (assoc-in (progress "l1" 35) [:data :turn] 7)
                                   [:data :tools] ["grep"]) 0]])
                 (pulse/view mine 0) first (select-keys ["turn" "tools"])))))))

(deftest the-receptor-scopes-the-pulse
  (let [p (hear [[(progress "l1" 1) 0]
                 [(assoc-in (progress "l2" 1) [:data :parent-id] "coordinator:2") 0]])]
    (is (= ["l1"] (mapv #(get % "agent") (pulse/view p mine 0))))
    (is (= ["l1" "l2"] (mapv #(get % "agent") (pulse/view p {} 0))))
    (is (= [] (pulse/view p {:receptor/parent "coordinator:1" :receptor/projects #{"other"}} 0)))))

(deftest a-beat-keeps-what-a-later-shout-does-not-say
  (let [p (hear [[(progress "l1" 4) 0]
                 [{:agent-id "l1" :event-type :progress :message "turn budget granted +20"} 10]])
        row (first (pulse/view p mine 10))]
    (is (= 4 (get row "turn")))
    (is (= "bookstore" (get row "project")))
    (is (= 0 (get row "idle-ms")))))

(deftest a-blocked-ling-reads-blocked-until-it-moves-again
  (let [blocked (hear [[(progress "l1" 4) 0] [(shout "l1" :blocked "no turn completed") 10]])]
    (is (= "blocked" (get (first (pulse/view blocked mine 10)) "state")))
    (is (= "working" (-> (pulse/beat blocked "l1" (progress "l1" 5) nil 20)
                         (pulse/view mine 20) first (get "state"))))))

(deftest a-terminal-sense-ends-the-beat
  (let [done (hear [[(progress "l1" 4) 0] [(shout "l1" :completed "all done") 10]])]
    (is (= [] (pulse/view done mine 10)))
    (testing "the run's trailing chatter does not bring it back"
      (is (= [] (-> (pulse/beat done "l1" (progress "l1" 5) nil (+ 10 (dec pulse/revive-ms)))
                    (pulse/view mine 20)))))
    (testing "a later shout is a new run: it belongs to the same parent, its turn is its own"
      (let [at  (+ 10 pulse/revive-ms)
            row (-> (pulse/beat done "l1" {:agent-id "l1" :event-type :progress :message "resumed"} nil at)
                    (pulse/view mine at) first)]
        (is (= "working" (get row "state")))
        (is (nil? (get row "turn")))
        (is (= "bookstore" (get row "project")))))))

(deftest a-killed-ling-leaves-the-pulse
  (testing "the :aborted exit shout of a killed run is no sense, yet it ends the beat"
    (let [killed (shout "l1" :aborted "Aborted by coordinator turns=7 tool-calls=6")]
      (is (nil? (perceived killed)) "precondition: no class perceives an abort")
      (let [p (hear [[(progress "l1" 7) 0] [killed 10]])]
        (is (= [] (pulse/view p mine 10)))
        (testing "the JSON spelling ends it too"
          (is (= [] (pulse/view (hear [[(progress "l1" 7) 0]
                                       [(assoc (dissoc killed :event-type) :event_type "aborted") 10]])
                                mine 10))))
        (testing "a late telemetry row from the dying loop does not revive it"
          (is (= [] (-> (pulse/beat p "l1" (progress "l1" 8) nil 20) (pulse/view mine 20)))))))))

(deftest a-dead-run-s-late-chatter-never-revives-it
  ;; Measured live 2026-11-23 (hcf-review63d): a kill ended the run, the
  ;; registry dropped its row, and the killed loop, stuck in a provider call,
  ;; shouted turn 9 and `aborted/threw` 107 s later. Past `revive-ms` those
  ;; read as a new run, so `ss pulse` showed a ling `agent status` could not
  ;; find. A shout naming the run that ended is that run's chatter however
  ;; late it comes.
  (let [run    {:run-id "r-dead"}
        late   (+ 10 pulse/revive-ms 47000)
        p      (hear [[(update (progress "l1" 8) :data merge run) 0]
                      [{:agent-id "l1" :event-type :error
                        :message "Agent l1 failed: Killed by coordinator"
                        :data {:parent-id "coordinator:1" :project-id "bookstore"}} 10]])]
    (is (= [] (pulse/view p mine 10)) "precondition: the kill ends the beat")
    (testing "the dead run's turn and its aborted/threw line stay ended"
      (let [p (-> p
                  (pulse/beat "l1" (update (progress "l1" 9) :data merge run) nil late)
                  (pulse/beat "l1" {:agent-id "l1" :event-type :progress :data run
                                    :message "bb-ling turn 10 — aborted/threw: :loop/aborted"}
                              nil (inc late)))]
        (is (= [] (pulse/view p mine (inc late))))))
    (testing "a run with another id after the window is a new run"
      (is (= ["l1"] (->> (pulse/beat p "l1" (update (progress "l1" 1) :data merge {:run-id "r-new"}) nil late)
                         (#(pulse/view % mine late))
                         (mapv #(get % "agent"))))))
    (testing "a started shout opens a run even when it reuses the id"
      (is (= ["l1"] (->> (pulse/beat p "l1" {:agent-id "l1" :event-type :started :data run} nil 20)
                         (#(pulse/view % mine 20))
                         (mapv #(get % "agent"))))))))

(deftest a-kill-note-on-a-stuck-loop-reads-aborting
  (testing "an aborting note keeps the row, now aborting, with what it knew"
    (let [p   (hear [[(progress "l1" 7) 0]])
          p   (pulse/beat p "l1" {:agent-id "l1" :event-type :aborting} nil 10)
          row (first (pulse/view p mine 10))]
      (is (= "aborting" (get row "state")))
      (is (= 7 (get row "turn")))
      (is (= "bookstore" (get row "project")))))
  (testing "an aborted note after it ends the beat"
    (let [p (-> (hear [[(progress "l1" 7) 0]])
                (pulse/beat "l1" {:agent-id "l1" :event-type :aborting} nil 10)
                (pulse/beat "l1" {:agent-id "l1" :event-type :aborted} nil 20))]
      (is (= [] (pulse/view p mine 20))))))

(deftest note-beats-the-sensorium-pulse-without-storing-a-sense
  (let [s (state/->sensorium {:clock (constantly 0) :project-fn (constantly nil)})]
    (state/sense! s (progress "l1" 3))
    (state/note! s {:agent-id "l1" :event-type :aborting})
    (is (= "aborting" (get (first (state/beats s mine)) "state")))
    (state/note! s {:agent-id "l1" :event-type :aborted})
    (is (= [] (state/beats s mine)))))

(deftest a-silent-ling-is-forgotten-and-the-pulse-is-bounded
  (let [p (hear [[(progress "l1" 1) 0]])]
    (is (= 1 (count (pulse/view p mine pulse/default-ttl-ms))))
    (is (= [] (pulse/view p mine (inc pulse/default-ttl-ms)))))
  (let [p (reduce (fn [p i] (pulse/beat p (str "l" i) (progress (str "l" i) 1) nil i 3))
                  pulse/empty-pulse (range 10))]
    (is (= #{"l7" "l8" "l9"} (set (keys p))) "the longest idle are dropped first")))

(deftest endings-never-evict-a-ling-at-work
  ;; a burst of never-started (or completed) senses adds :ended markers; they
  ;; are the first to go, and the pulse stays within capacity on every path
  (let [live   (reduce (fn [p i] (pulse/beat p (str "w" i) (progress (str "w" i) 1) nil i 4))
                       pulse/empty-pulse (range 3))
        ghost  (fn [p i] (let [s {:agent-id (str "g" i) :event-type :never-started :message "x"
                                  :parent-id "coordinator:1"}]
                           (pulse/beat p (str "g" i) s (perceived s) (+ 10 i) 4)))
        burst  (reduce ghost live (range 50))]
    (is (<= (count burst) 4))
    (is (= ["w0" "w1" "w2"] (mapv #(get % "agent") (pulse/view burst mine 60))))
    (is (= ["w0" "w1" "w2" "w3"]
           (mapv #(get % "agent")
                 (pulse/view (pulse/beat burst "w3" (progress "w3" 1) nil 61 4) mine 61))))))

(deftest an-ending-shout-says-whose-ling-it-was
  ;; first heard at its terminal sense: the next run must still be seen by
  ;; its parent's default scope
  (let [done {:agent-id "a" :event-type :completed :message "done"
              :data {:parent-id "coordinator:1" :project-id "bookstore" :task "T1"}}
        p    (pulse/beat pulse/empty-pulse "a" done (perceived done) 0)
        at   (inc pulse/revive-ms)
        row  (-> (pulse/beat p "a" {:agent-id "a" :event-type :progress :message "bb-ling turn 1"} nil at)
                 (pulse/view mine at) first)]
    (is (= [] (pulse/view p mine 0)))
    (is (= {"agent" "a" "state" "working" "turn" 1 "project" "bookstore" "task" "T1"}
           (dissoc row "idle-ms")))))

(deftest a-shout-without-an-agent-changes-nothing
  (is (= pulse/empty-pulse (pulse/beat pulse/empty-pulse nil {:message "x"} nil 0))))

(def ^:private gen-event
  (gen/tuple (gen/elements ["l1" "l2" "l3"])
             (gen/elements [:progress :progress :progress :blocked :completed :error :truncated])))

(defspec an-ended-ling-is-never-shown-as-alive 200
  (prop/for-all [events (gen/vector gen-event 0 40)]
    (let [pairs     (map-indexed (fn [i [a e]] [(if (= :progress e) (progress a i) (shout a e "x")) i]) events)
          shown     (set (map #(get % "agent") (pulse/view (hear pairs) {} (count events))))
          terminal? #{:completed :error :truncated}
          of        (fn [a] (map second (filter #(= a (first %)) events)))
          ;; every event is within revive-ms of the last, so only a SENSE
          ;; after an end (news of its own) brings an agent back
          ended?    (fn [a] (terminal? (last (remove #{:progress} (of a)))))]
      (and (every? #(not (ended? %)) shown)
           (every? #(or (ended? %) (contains? shown %)) (set (map first events)))))))

;; =============================================================================
;; Sensorium + verbs
;; =============================================================================

(defn- sensorium [clock*]
  (state/->sensorium {:clock #(deref clock*) :project-fn (constantly nil)}))

(defn- answer [r] (json/read-str (:text r)))

(deftest an-empty-drain-still-says-who-is-working
  (let [clock (atom 1000)
        s     (sensorium clock)
        port  (api/sense-port s)]
    (is (nil? (state/sense! s (progress "s13-triage" 38))) "progress is still no sense")
    (state/sense! s (assoc-in (progress "other" 2) [:data :parent-id] "coordinator:2"))
    (reset! clock 4000)
    (let [r (answer (tool/handle-drain port {:_caller_id "coordinator:1" :from "oldest"}))]
      (is (= [] (get r "senses")))
      (is (= [{"agent" "s13-triage" "state" "working" "idle-ms" 3000 "turn" 38
               "tools" ["bash" "read_file"] "project" "bookstore"
               "task" "Card 42: fix the alias rig"}]
             (get r "pulse"))
          "the caller hears its own lings' pulse, not coordinator:2's"))
    (testing "`ss pulse` reads it alone and consumes nothing"
      (let [before (state/consumer-cursors s)]
        (is (= {"coordinator:1" 0} before) "the drain above made the only cursor")
        (is (= ["other" "s13-triage"]
               (mapv #(get % "agent") (get (answer (tool/handle-pulse port {:parent "*"})) "pulse"))))
        (is (= before (state/consumer-cursors s)))))
    (testing "a completion ends the beat and is delivered as a sense"
      (state/sense! s (shout "s13-triage" :completed "done"))
      (let [r (answer (tool/handle-drain port {:_caller_id "coordinator:1" :from "oldest"}))]
        (is (= ["completed"] (mapv #(get % "class") (get r "senses"))))
        (is (not (contains? r "pulse")))))))

(deftest a-ling-that-never-started-is-not-alive
  (let [s    (sensorium (atom 0))
        port (api/sense-port s)]
    (state/sense! s {:agent-id "ghost" :event-type :never-started :message "ling ghost never started"
                     :parent-id "coordinator:1"})
    (let [r (answer (tool/handle-drain port {:_caller_id "coordinator:1" :from "oldest"}))]
      (is (= ["never-started"] (mapv #(get % "class") (get r "senses"))))
      (is (not (contains? r "pulse")) "the sense is delivered; no beat says it is working"))))

(deftest the-pulse-task-is-a-label-not-a-brief
  (let [brief (str "RULE ZERO: never push.\n" (apply str (repeat 3000 "x")) "\nCard 42: fix")
        row   (-> (hear [[(assoc-in (progress "l1" 1) [:data :task] brief) 0]])
                  (pulse/view mine 0) first)]
    (is (<= (count (get row "task")) 161))
    (is (not (clojure.string/starts-with? (get row "task") "RULE ZERO")))))

(deftest a-beat-is-situated-as-its-sense-is
  ;; the host stamps its own lines "global"; the sense is situated from the
  ;; registry, so the beat must be too, or one receptor admits the sense and
  ;; hides the ling that sent it
  (let [s    (state/->sensorium {:clock (constantly 0) :project-fn (constantly "hive-agent")})
        port (api/sense-port s)]
    (state/sense! s {:agent-id "l1" :event-type :blocked :message "stuck" :project-id "global"
                     :data {:parent-id "coordinator:1"}})
    (let [r (answer (tool/handle-drain port {:parent "coordinator:1" :projects ["hive-agent"] :from "oldest"}))]
      (is (= ["hive-agent"] (mapv #(get % "project") (get r "senses"))))
      (is (= [["l1" "hive-agent"]] (mapv (juxt #(get % "agent") #(get % "project")) (get r "pulse")))))
    (testing "a later \"global\" stamp does not overwrite the project a beat knows"
      (state/sense! s {:agent-id "l1" :event-type :progress :message "turn 2" :project-id "global"})
      (is (= ["hive-agent"] (mapv #(get % "project") (state/beats s {})))))))

(deftest an-ended-ling-re-dispatched-at-once-keeps-its-new-task
  (let [done  (hear [[(progress "l1" 4) 0] [(shout "l1" :completed "done") 10]])
        again (pulse/beat done "l1" (assoc-in (progress "l1" 1) [:data :task] "second task") nil 5000)]
    (is (= [] (pulse/view again mine 5000)) "still within the trailing-chatter window")
    (is (= "second task" (-> (pulse/beat again "l1" {:agent-id "l1" :event-type :progress :message "go"} nil
                                         (+ 10 pulse/revive-ms))
                             (pulse/view mine (+ 10 pulse/revive-ms)) first (get "task")))
        "but what the window heard is not lost")
    (is (= ["l1"] (mapv #(get % "agent")
                        (-> (pulse/beat done "l1" {:agent-id "l1" :event-type :started :message "run 2"} nil 5000)
                            (pulse/view mine 5000))))
        "a `started` shout opens a new run at once")))

(deftest a-wait-that-times-out-carries-the-pulse
  (let [clock (atom 0)
        s     (sensorium clock)
        port  (assoc (api/sense-port s)
                     :now-ms #(deref clock)
                     :sleep-ms (fn [ms] (swap! clock + ms)))]
    (state/sense! s (progress "l1" 3))
    (let [r (answer (tool/handle-wait port {:consumer "w" :timeout_s 2 :_caller_id "coordinator:1"}))]
      (is (true? (get r "timeout")))
      (is (= ["l1"] (mapv #(get % "agent") (get r "pulse")))))))

(deftest a-sensorium-from-before-these-cells-shares-them-with-its-upgrade
  ;; a collector sink bound before a hot reload keeps feeding the OLD
  ;; instance, and a reader may still hold it: what either writes must be
  ;; what the upgraded instance reads. The legacy cells are process-wide by
  ;; design, hence the unique names.
  (let [old    (dissoc (into {} (sensorium (atom 0))) :pulse* :tunings*)
        up     (state/upgrade-sensorium old)
        ling   (str "legacy-" (random-uuid))
        reader (str "reader-" (random-uuid))]
    (is (not (state/current-sensorium? old)))
    (is (state/current-sensorium? up))
    (state/sense! old (progress ling 9))
    (is (some #(= ling (get % "agent")) (state/beats up {}))
        "a sink still bound to the old instance beats where the upgraded one reads")
    (state/tune-for! old reader {:receptor/parent "c:9"})
    (is (= {:receptor/parent "c:9"} (state/tuning up reader)))
    (state/tune-for! up reader nil)
    (is (nil? (state/tuning old reader)) "and clearing through either clears both")))
