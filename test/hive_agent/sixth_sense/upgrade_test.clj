(ns hive-agent.sixth-sense.upgrade-test
  "A sensorium kept across a hot reload (defonce) may be of an earlier
   Sensorium shape. `upgrade-sensorium` turns it into a current one that
   keeps what was heard; `default-sensorium` does so once and shares it."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.classes]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.state :as state]
            [hive-agent.sixth-sense.store :as sstore]))

(defrecord OldSensorium [log* receptor* registry-fn clock])

(defrecord RecordingStore [saved* calls*]
  sstore/ISenseStore
  (load-snapshot [_] (swap! calls* conj :load) @saved*)
  (save-snapshot! [_ snap] (swap! calls* conj :save) (reset! saved* snap) nil))

(defn- sense [i cls]
  {:sense/id (str "old" i) :sense/class cls :sense/agent "a" :sense/project "p"
   :sense/parent "c" :sense/text (str "old" i) :sense/at i})

(defn- old-log [n]
  (reduce slog/append (dissoc (slog/empty-log "pre-epoch") :epoch) (map #(sense % :sense/completed) (range 1 (inc n)))))

(defn- old-record [n]
  (->OldSensorium (atom (old-log n)) (atom core/open-receptor)
                  hive-agent.sixth-sense.classes/registry (constantly 0)))

(defn- old-map [n]
  {:log* (atom (old-log n)) :receptor* (atom core/open-receptor)
   :registry-fn hive-agent.sixth-sense.classes/registry :clock (constantly 0)})

(defn- texts [b] (mapv :sense/text (:senses b)))

(defn- exercise-upgraded [old]
  (let [s (state/upgrade-sensorium old)]
    (is (state/current-sensorium? s))
    (is (not (state/current-sensorium? old)))
    (testing "a pre-epoch log gains an epoch in its own cell, kept thereafter"
      (is (string? (state/epoch s)))
      (is (= (state/epoch s) (:epoch (state/drain s nil))))
      (is (identical? s (state/upgrade-sensorium s))))
    (testing "the heard log, receptor, registry and clock are the old ones"
      (is (identical? (:log* old) (:log* s)))
      (is (identical? (:receptor* old) (:receptor* s)))
      (is (= #'hive-agent.sixth-sense.classes/registry (:registry-fn s))
          "a registry fn pinned to the old code is replaced by the var")
      (is (identical? (:clock old) (:clock s))))
    (testing "drain-for! is consume-once per consumer and consumers are disjoint"
      (is (= ["old1" "old2" "old3"] (texts (state/drain-for! s "coord" 0 nil nil))))
      (is (= [] (texts (state/drain-for! s "coord" nil nil nil))))
      (is (= ["old1" "old2"] (texts (state/drain-for! s "ling" 0 nil 2))))
      (is (= ["old3"] (texts (state/drain-for! s "ling" nil nil 2)))))
    (testing "sense! appends, recent sees old and new"
      (is (some? (state/sense! s {:agent-id "l9" :event-type :blocked :message "new" :shout-id "n1"})))
      (is (= ["old1" "old2" "old3" "new"] (mapv :sense/text (state/recent s nil 20))))
      (is (= ["new"] (texts (state/drain-for! s "coord" nil nil nil)))))
    (testing "attach-store! persists through the upgraded instance"
      (let [st (->RecordingStore (atom nil) (atom []))]
        (is (= 0 (state/attach-store! s st)))
        (is (= 4 (count (:entries (:log @(:saved* st))))))
        (is (= {"coord" 4 "ling" 3} (:cursors @(:saved* st))))
        (state/sense! s {:agent-id "l9" :event-type :failed :message "after" :shout-id "n2"})
        (is (= 5 (count (:entries (:log @(:saved* st))))))))
    s))

(deftest an-old-record-upgrades-keeping-its-senses
  (exercise-upgraded (old-record 3)))

(deftest an-old-map-upgrades-keeping-its-senses
  (exercise-upgraded (old-map 3)))

(deftest a-sink-still-bound-to-the-old-instance-feeds-the-upgraded-one
  (let [old (old-record 1)
        s   (state/upgrade-sensorium old)]
    (is (some? (state/sense! old {:agent-id "l1" :event-type :error :message "via-old" :shout-id "o1"}))
        "sense! on a store-less old instance does not throw")
    (is (= ["old1" "via-old"] (mapv :sense/text (state/recent s nil 20))))))

(deftest upgrade-is-idempotent-and-leaves-a-current-sensorium-alone
  (let [cur (state/->sensorium {:clock (constantly 0) :epoch "kept"})]
    (is (identical? cur (state/upgrade-sensorium cur)))
    (is (= "kept" (state/epoch (state/upgrade-sensorium (into {} cur)))) "upgrade keeps the epoch"))
  (let [once (state/upgrade-sensorium (old-record 2))]
    (is (identical? once (state/upgrade-sensorium once))))
  (testing "a current-class record with a missing field is filled, not kept"
    (let [broken (assoc (state/->sensorium {}) :cursors* nil)
          fixed  (state/upgrade-sensorium broken)]
      (is (not (state/current-sensorium? broken)))
      (is (state/current-sensorium? fixed))
      (is (identical? (:log* broken) (:log* fixed)))))
  (testing "nil upgrades to a fresh sensorium"
    (is (state/current-sensorium? (state/upgrade-sensorium nil)))))

(deftest default-sensorium-upgrades-a-stale-value-once-and-shares-it
  (let [cell  @#'state/current*
        prior @cell
        old   (old-record 2)]
    (try
      (reset! cell old)
      (let [a (state/default-sensorium)
            b (state/default-sensorium)]
        (is (state/current-sensorium? a))
        (is (identical? a b) "one upgraded instance for every caller")
        (is (identical? (:log* old) (:log* a)))
        (testing "cursors are not reset per call"
          (let [port (api/sense-port)]
            (is (= ["old1" "old2"] (texts ((:drain! port) {:consumer "coord" :cursor 0}))))
            (is (= [] (texts ((:drain! port) {:consumer "coord"})))))))
      (finally (reset! cell prior)))))

(deftest cold-remount-restores-before-publishing-its-epoch
  (let [cell @#'state/current*
        prior @cell
        snapshot (sstore/snapshot (slog/append (slog/empty-log "restored-epoch")
                                               (sense 1 :sense/completed)) {})
        seen (atom [])
        store (reify sstore/ISenseStore
                (load-snapshot [_]
                  (swap! seen conj @cell)
                  snapshot)
                (save-snapshot! [_ snap]
                  (swap! seen conj (:epoch (:log snap)))))]
    (try
      (reset! cell nil)
      (with-redefs-fn {#'sstore/default-store (constantly store)
                       #'state/default* (delay (state/->sensorium))}
        (fn []
          (let [s (state/default-sensorium)]
            (try
              (is (= [nil "restored-epoch"] @seen)
                  "no newly minted epoch is visible while the snapshot loads")
              (is (identical? s @cell))
              (is (= "restored-epoch" (state/epoch s)))
              (is (= ["old1"] (texts (state/drain s 0))))
              (is (= 0 (state/attach-store! s store)) "startup must not restore twice")
              (is (= ["old1"] (texts (state/drain s 0))))
              (is (identical? s (state/default-sensorium)))
              (is (= [nil "restored-epoch"] @seen) "restore happens only once")
              (finally (reset! (:store* s) nil))))))
      (finally (reset! cell prior)))))

(deftest a-remount-refreshes-the-class-set-the-sensorium-perceives-with
  ;; an earlier bug report: a sensorium preserved across a remount
  ;; held the class registry as a fn OBJECT from the old code, so the new
  ;; :never-started class was never perceived and the sense was dropped.
  (let [stale  (reduce dissoc (hive-agent.sixth-sense.classes/registry)
                       [:sense/never-started :sense/truncated])
        pinned hive-agent.sixth-sense.classes/registry
        old    (assoc (old-map 0) :registry-fn pinned)
        s      (state/upgrade-sensorium old)]
    (is (state/pinned-registry-fn? pinned))
    (is (not (state/pinned-registry-fn? #'hive-agent.sixth-sense.classes/registry)))
    (is (not (state/pinned-registry-fn? (constantly stale))) "an injected registry is honoured")
    (is (not (state/current-sensorium? (state/map->Sensorium (merge (into {} (state/->sensorium))
                                                                   {:registry-fn pinned}))))
        "a current-shaped sensorium with a pinned registry fn is upgraded too")
    (is (contains? (hive-agent.sixth-sense.classes/class-set (state/class-registry s)) :sense/never-started)
        "reads through the var")
    (is (= :sense/never-started
           (:sense/class (state/sense! s {:agent-id "l1" :event-type :never-started
                                          :shout-id "ns1" :message "never started"}))))))
