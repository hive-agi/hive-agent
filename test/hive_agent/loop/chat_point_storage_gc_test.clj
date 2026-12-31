(ns hive-agent.loop.chat-point-storage-gc-test
  "Storage GC of the chat-point store, through
   the store port on a datahike file store in a temp dir.

   The GC runs in-process (so it always matches the writer's datahike
   version, which the sidecar did not), at most once per `:gc-interval-ms`
   by a stamp file, and fail-soft: a GC that throws is reported, never thrown,
   and the store keeps working."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.config :as config]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.chat-point.datahike :as cpd])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- tmp-dir []
  (str (Files/createTempDirectory "cp-storage-gc" (into-array FileAttribute []))))

(defn- write-run! [store run-id n]
  (cp/put-run! store {:run/id run-id :run/task "gc probe"})
  (dotimes [i n]
    (cp/append-messages! store run-id [{:seq i :turn i
                                        :message {:role "user" :content (str "turn " i)}}])))

(def ^:private day (* 24 60 60 1000))

(deftest a-pass-collects-once-per-interval-and-keeps-the-store-readable
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          store (cpd/open-store {:dir dir :gc-interval-ms day :gc-keep-days 0})
          opts  {:gc-min-age-ms 0 :blob-min-age-ms 0}]
      (write-run! store "r1" 6)
      (let [r (cpd/maintain! store opts)]
        (is (= :done (:gc-status r)) (pr-str r))
        (is (pos? (:gc-removed r)) "superseded index nodes are collected")
        (is (.exists (cpd/gc-stamp-file dir)) "the pass is stamped"))
      (testing "inside the interval, a second pass (a restart) does not collect again"
        (write-run! store "r2" 3)
        (is (= :not-due (:gc-status (cpd/maintain! store opts)))))
      (testing "a stale stamp collects again"
        (spit (cpd/gc-stamp-file dir) "0")
        (is (= :done (:gc-status (cpd/maintain! store opts)))))
      (testing "every message survives the GC"
        (is (= 6 (count (cp/run-messages store "r1"))))
        (is (= 3 (count (cp/run-messages store "r2"))))
        (write-run! store "r3" 1)
        (is (= 1 (count (cp/run-messages store "r3")))))
      (cpd/stop-maintenance! store))))

(deftest a-failing-gc-is-reported-not-thrown
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (doseq [[label gc-fn] [["throws at once" (fn [_ _ _] (throw (ex-info "disk on fire" {})))]
                           ["fails while deref'd" (fn [_ _ _] (future (throw (ex-info "late fire" {}))))]]]
      (testing label
        (let [store (cpd/open-store {:dir (tmp-dir) :gc-fn gc-fn})
              r     (cpd/maintain! store {:gc-min-age-ms 0})]
          (is (= :error (:gc-status r)) (pr-str r))
          (write-run! store "after" 2)
          (is (= 2 (count (cp/run-messages store "after"))) "the store keeps working"))))))

(deftest a-disabled-gc-never-runs
  (if-not (cpd/available?)
    (is true "datahike not on the classpath")
    (let [calls (atom 0)
          dir   (tmp-dir)
          store (cpd/open-store {:dir dir :gc-enabled? false
                                 :gc-fn (fn [_ _ _] (swap! calls inc) [])})
          r     (cpd/maintain! store {:gc-min-age-ms 0})]
      (is (= :disabled (:gc-status r)))
      (is (zero? @calls))
      (is (not (.exists (cpd/gc-stamp-file dir)))))))

(deftest the-host-policy-is-bounded-and-hourly
  (let [p (with-redefs [config/config-edn-value (fn [_] nil)]
            (config/resolve-chat-point-gc))]
    (is (boolean? (:gc-enabled? p)))
    (is (nat-int? (:gc-keep-days p)))
    (is (nat-int? (:gc-min-age-ms p)))
    (is (= (/ day 24) (:gc-interval-ms p)) "hourly since the 2026-11-25 disk incident")))
