(ns hive-agent.swarm.pack.facts-test
  "Every kind of fact about a child against every other one. The rule: a pack
   never says that a child is better off than the newest fact shows."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.state :as state]
            [hive-agent.swarm.pack :as pack]))

(def ^:private now 100000000)

(defn- ago [minutes] (- now (* 60000 minutes)))

(defn- shout [event-type]
  (fn [minutes run]
    {:heard [minutes state/sense! (cond-> {:agent-id "k" :event-type event-type :message "said"
                                           :data (cond-> {:parent-id "lead"} run (assoc :run-id run))}
                                    ;; the id of an ask is the id of its sense, and the log keeps one of each
                                    (= :ask event-type) (assoc :ask-id "a1"))]}))

(defn- finished [termination timed?]
  (fn [minutes run]
    {:runs {"k" (cond-> {:termination termination}
                  timed? (assoc :ended-at (ago minutes))
                  run    (assoc :run-id run))}}))

(def ^:private kinds
  "Kind of fact -> (fn [minutes-ago run-id] facts)."
  {:completed       (shout :completed)
   :error           (shout :error)
   :parked          (shout :parked)
   :never-started   (shout :never-started)
   :blocked         (shout :blocked)
   :ask             (shout :ask)
   :started         (shout :started)
   :words           (shout :progress)
   :kill            (fn [minutes _] {:heard [minutes state/note! {:agent-id "k" :event-type :aborted}]})
   :run-completed   (finished :completed true)
   :run-failed      (finished :error true)
   :run-without-time (finished :completed false)
   :lease           (constantly {:leases [{:agent "k" :used 3 :granted 40}]})
   :queue           (constantly {:queue [{:id "k" :parent "lead" :place 1 :waiting-s 60}]})
   :dead-row        (constantly {:dead {"k" "zombie"}})})

(defn- outcome
  "The group of the child of which only `facts` are known."
  [& facts]
  (let [clock (atom now)
        ears  (state/->sensorium {:clock #(deref clock) :project-fn (constantly nil)})]
    (doseq [[minutes hear! shout] (sort-by (comp - first) (keep :heard facts))]
      (reset! clock (ago minutes))
      (hear! ears shout))
    (->> (apply merge {:lead "lead" :now now :parents {"k" "lead"}
                       :senses (state/recent ears {} 99) :beats (state/raw-beats ears)}
                (map #(dissoc % :heard) facts))
         pack/summary :children first :outcome)))

(def ^:private alone
  {:completed :completed, :error :failed, :parked :parked, :never-started :never-started
   :blocked :running, :ask :running, :started :running, :words :running, :kill :killed
   :run-completed :completed, :run-failed :failed, :run-without-time :completed
   :lease :running, :queue :never-started, :dead-row :unknown})

(def ^:private ends #{:completed :error :parked :never-started :run-completed :run-failed})

(def ^:private live #{:blocked :ask :started :words})

(defn- allowed
  "The groups a child may be in when `older` was followed by `newer`, of the same
   run or not."
  [older newer same-run?]
  (let [pair    #{older newer}
        at-work #{:running :unknown}
        over?   (or (ends older) (= :run-without-time older))]
    (cond
      (pair :lease)               #{:running}
      (pair :queue)               #{:never-started}
      ;; a dead row decides nothing, whichever came first
      (= :dead-row newer)         (if (live older) at-work #{(alone older)})
      (= :dead-row older)         (if (live newer) at-work #{(alone newer)})
      ;; the record of a failure closes its run, whatever was heard last
      (ends newer)                (cond-> #{(alone newer)}
                                    (and same-run? (= :run-failed older)) (conj :failed))
      ;; the clean-up of a ling that had ended is no kill
      (= :kill newer)             (if over? #{(alone older)} #{:killed})
      ;; it could be of any time, so it covers nothing but words of its own run
      (= :run-without-time newer) (cond
                                    (not (live older))                  #{(alone older)}
                                    (and same-run? (= :words older))    (conj at-work :completed)
                                    :else                               at-work)
      ;; late words of a run that is over change nothing, but a question after a
      ;; completion does
      (and over? (not= :started newer) (or same-run? (= :parked older)))
      (if (and (#{:ask :blocked} newer) (= :completed (alone older)))
        at-work
        (conj at-work (alone older)))
      :else                       at-work)))

(deftest each-fact-alone
  (is (= alone (into {} (map (fn [[kind fact]] [kind (outcome (fact 5 "r1"))])) kinds)))
  (is (= :unknown (outcome {}))))

(deftest a-pack-is-never-better-than-the-newest-fact
  (doseq [[before after] [[20 5] [90 45]]
          run            ["r1" "r2" nil]]
    (testing (str "from " before " and " after " minutes ago, runs r1 and " (pr-str run))
      (is (= {}
             (into {}
                   (for [[older a] kinds, [newer b] kinds
                         :when (and (not= older newer)
                                    ;; one record per ling, so there are never two
                                    (not (every? #{:run-completed :run-failed :run-without-time} [older newer]))
                                    (not= [:kill :run-without-time] [older newer]))
                         :let  [got (outcome (a before "r1") (b after run))]
                         :when (not ((allowed older newer (= "r1" run)) got))]
                     [[older newer] got])))))))
