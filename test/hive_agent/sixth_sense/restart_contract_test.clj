(ns hive-agent.sixth-sense.restart-contract-test
  "Trifectas from the registered contracts of hive-agent.sixth-sense.restart,
   and its coverage gate. A host restart must tell a parent about exactly the
   lings it cut off mid-run, once: the relations pin which rows are restored,
   which are orphans, and that the shout id is agent + last REAL event."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.restart :as restart]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]])
  (:import [java.util Date]))

(def ^:private St [:maybe [:enum :working :idle :zombie :dead "working" ":zombie" "terminated" " " ""]])

(def ^:private GenRow
  [:map
   [:slave/restored-at {:optional true} [:maybe [:enum 50000 0]]]
   [:slave/restored-status {:optional true} St]
   [:slave/last-event-at {:optional true} [:maybe [:enum 41000 7]]]
   [:slave/status {:optional true} St]
   [:slave/alive? {:optional true} [:maybe :boolean]]])

(defn- kw [v] (cond (keyword? v) v
                    (and (string? v) (not (str/blank? v))) (keyword (str/replace (str/trim v) #"^:" ""))))

(deftrifecta-from-schema restore-facts
  hive-agent.sixth-sense.restart/restore-facts
  {:in          GenRow
   :out         restart/RestoreFacts
   :rel         (fn [row out]
                  (if-let [at (:slave/restored-at row)]
                    (and (= at (:restored-at out))
                         (= (:retired? out)
                            (boolean (or (false? (:slave/alive? row))
                                         (contains? restart/retired-statuses (kw (:slave/status row))))))
                         (= (kw (:slave/restored-status row)) (:restored-status out))
                         (= (:slave/last-event-at row) (:last-event-at out)))
                    (= {} out)))
   :golden-path "test/golden/sixth-sense/restart-restore-facts.edn"
   :num-tests   200})

(def ^:private GenSpawn
  [:map
   [:agent {:optional true} [:maybe [:enum "w2-a" "l"]]]
   [:parent {:optional true} [:maybe [:enum "coordinator:71152" "" " "]]]
   [:cwd {:optional true} [:maybe [:enum "/wt/w2-a"]]]
   [:project {:optional true} [:maybe [:enum "hive-agent"]]]
   [:restored-at {:optional true} [:maybe [:enum 50000]]]
   [:restored-status {:optional true} [:maybe [:enum :working :blocked :idle :zombie]]]
   [:last-event-at {:optional true} [:maybe [:enum 41000]]]
   [:retired? {:optional true} [:maybe :boolean]]])

(deftrifecta-from-schema orphaned
  hive-agent.sixth-sense.restart/orphaned?
  {:in          GenSpawn
   :out         :boolean
   :rel         (fn [s r]
                  (= r (boolean (and (some? (:restored-at s))
                                     (true? (:retired? s))
                                     (#{:working :blocked} (:restored-status s))
                                     (not (str/blank? (:parent s)))))))
   :golden-path "test/golden/sixth-sense/restart-orphaned.edn"
   :num-tests   200})

(deftrifecta-from-schema orphan-shout
  hive-agent.sixth-sense.restart/orphan-shout
  {:in          [:cat GenSpawn [:enum 60000]]
   :out         restart/OrphanShout
   :rel         (fn [[s now] out]
                  (and (= (str "host-restart:" (:agent s) "@" (or (:last-event-at s) "unknown")) (:shout-id out))
                       (= (:parent s) (:parent-id out))
                       (= (:project s) (:project-id out))
                       (= now (:timestamp out))
                       (= (:restored-at s) (get-in out [:data :restored-at]))
                       (= (:last-event-at s) (get-in out [:data :last-event-at]))
                       (= (:cwd s) (get-in out [:data :cwd]))
                       (str/includes? (:message out) (str "ling " (:agent s) " stopped"))))
   :golden-path "test/golden/sixth-sense/restart-orphan-shout.edn"
   :num-tests   200})

(deftest epoch-ms-and-restored
  (is (= 5 (restart/epoch-ms 5)))
  (is (= 5 (restart/epoch-ms 5.7)))
  (is (= 1234 (restart/epoch-ms (Date. 1234))))
  (is (nil? (restart/epoch-ms "1234")))
  (is (nil? (restart/epoch-ms nil)))
  (is (restart/restored? {:restored-at 0}))
  (is (not (restart/restored? {}))))

(deftest a-date-restore-time-reads-as-epoch-ms
  (testing "rows restored with Date stamps"
    (is (= {:restored-at 50000 :retired? true :restored-status :working :last-event-at 41000}
           (restart/restore-facts {:slave/restored-at (Date. 50000) :slave/restored-status ":working"
                                   :slave/last-event-at (Date. 41000) :slave/status "zombie"})))))

(deftest-contract-coverage restart-contract-coverage
  {:paths  ["src/hive_agent/sixth_sense/restart.clj"]
   :exempt {}})
