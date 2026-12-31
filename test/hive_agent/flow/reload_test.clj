(ns hive-agent.flow.reload-test
  "The process-wide flow survives a reload of hive-agent.flow: a flow an
   earlier load built, missing a key this load needs, is rebuilt once and
   keeps its subscribers (the 2026-12-21 Carto Flow mount failure: a flow
   built before :sub-queue-cap existed made subscribe! throw on (int nil))."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.flow :as flow]
            [hive-agent.flow.reload :as reload])
  (:import (java.util.concurrent CountDownLatch)))

(def ^:private cell (delay nil))

(defn- cell-holding! [x]
  (alter-var-root #'cell (constantly (delay x))))

(deftest stale-means-a-missing-key
  (is (reload/stale? {:a 1} #{:a :b}))
  (is (not (reload/stale? {:a 1 :b nil} #{:a :b}))))

(deftest a-stale-value-is-replaced-once
  (cell-holding! {:a 1})
  (let [built (atom 0)
        adopted (atom [])
        build #(do (swap! built inc) {:a 2 :b 2})
        adopt! (fn [fresh old] (swap! adopted conj [fresh old]))]
    (is (= {:a 2 :b 2} (reload/current! #'cell #{:a :b} build adopt!)))
    (is (= [[{:a 2 :b 2} {:a 1}]] @adopted))
    (testing "a current value is answered as it is"
      (is (= {:a 2 :b 2} (reload/current! #'cell #{:a :b} build adopt!)))
      (is (= 1 @built))
      (is (= 1 (count @adopted))))))

(deftest concurrent-callers-adopt-once-and-agree
  (cell-holding! {:a 1})
  (let [adopted (atom 0)
        start (CountDownLatch. 1)
        calls (doall (for [_ (range 16)]
                       (future
                         (.await start)
                         (reload/current! #'cell #{:a :b}
                                          (fn [] {:a 2 :b (random-uuid)})
                                          (fn [_ _] (swap! adopted inc))))))]
    (.countDown start)
    (let [answers (set (map deref calls))]
      (is (= 1 @adopted))
      (is (= 1 (count answers)))
      (is (= (first answers) @cell)))))

(defn- with-flow-holding
  "Run F with the process-wide flow replaced by STALE, then restore it and
   its event observer."
  [stale f]
  (let [root @#'flow/default-flow
        observer (get @@#'dispatch/observers* :hive-agent.flow/flow)]
    (try
      (alter-var-root #'flow/default-flow (constantly (delay stale)))
      (f)
      (finally
        (flow/uninstall!)
        (alter-var-root #'flow/default-flow (constantly root))
        (when observer (dispatch/observe! :hive-agent.flow/flow observer))))))

(deftest subscribe-on-a-flow-an-earlier-load-built
  (let [stale {:rings* (atom {}) :subs* (atom {::carried {:f identity}})
               :ring-size 200 :max-failures 3}]
    (with-flow-holding stale
      (fn []
        (is (= ::probe (flow/subscribe! ::probe identity))
            "subscribe! no longer throws on the stale shape")
        (let [fl (flow/flow)]
          (is (pos-int? (:sub-queue-cap fl)))
          (is (not (identical? (:subs* fl) (:subs* stale))))
          (is (= #{::carried ::probe} (flow/subscribers)))
          (is (every? :exec (vals @(:subs* fl)))
              "every subscriber runs on a live worker of the fresh flow")
          (is (identical? fl (flow/flow)) "rebuilt once"))
        (flow/unsubscribe! ::probe)
        (flow/unsubscribe! ::carried)
        (is (empty? (flow/subscribers)))))))

(deftest unsubscribe-stops-the-worker
  (let [fl (flow/make-flow {})]
    (flow/subscribe! fl ::w identity)
    (let [exec (:exec (get @(:subs* fl) ::w))]
      (flow/unsubscribe! fl ::w)
      (is (.isShutdown ^java.util.concurrent.ExecutorService exec)))))
