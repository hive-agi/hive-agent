(ns hive-agent.loop.chat-point-gc-lock-test
  "A maintenance pass whose datahike GC stalls must not hold the store lock
   that every append takes. On 2026-11-17 a GC over a 14G store held it for
   ~10 minutes and every ling on the host stopped completing turns."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.chat-point.datahike :as cpd])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- tmp-dir []
  (str (Files/createTempDirectory "cp-gc-lock" (into-array FileAttribute []))))

(defn- stalled-gc
  "A gc-fn whose result arrives only when RELEASE is delivered."
  [release calls]
  (fn [_conn _remove-before _opts]
    (swap! calls inc)
    (future @release [])))

(deftest a-stalled-gc-never-holds-the-store-lock
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [dir     (tmp-dir)
          store   (cpd/open-store {:dir dir})
          release (promise)
          calls   (atom 0)
          opts    {:gc-fn (stalled-gc release calls) :gc-lock-budget-ms 200 :gc-min-age-ms 0}
          pass    (future (cpd/maintain! store opts))
          _       (Thread/sleep 50)
          write   (future (#'cpd/call-locked dir false (fn [] :wrote)))]
      (try
        (is (= :wrote (deref write 5000 :blocked))
            "an append gets the store lock while the GC is still running")
        (is (= :background (:gc-status (deref pass 5000 :blocked)))
            "the pass reports the GC it left running")
        (testing "single flight: the next pass does not start a second GC"
          (is (= :still-running (:gc-status (cpd/maintain! store opts))))
          (is (= 1 @calls)))
        (finally (deliver release true))))))

(deftest a-quick-gc-is-reported-done
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [store (cpd/open-store {:dir (tmp-dir)})
          r     (cpd/maintain! store {:gc-fn (fn [_ _ _] [:a :b]) :gc-min-age-ms 0})]
      (is (= :done (:gc-status r)))
      (is (= 2 (:gc-removed r))))))
