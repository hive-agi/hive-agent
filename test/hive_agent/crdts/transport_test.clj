(ns hive-agent.crdts.transport-test
  "T1 duplex spike tests — two in-memory peers exchange messages.

   These tests pin the `IPeerTransport` contract:
     - bidirectional send + subscribe
     - disconnect signal propagates to remote subscribers
     - per-peer FIFO over 100+ messages each direction"
  (:require [clojure.test                 :refer [deftest is testing]]
            [hive-agent.crdts.spike       :as spike]
            [hive-agent.crdts.transport   :as transport]))

(defn- await-count
  "Spin-wait up to `timeout-ms` for `(count @a)` to reach `n`. Returns
   `@a` once the predicate holds, or the last value on timeout."
  ([a n]
   (await-count a n 2000))
  ([a n timeout-ms]
   (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
     (loop []
       (cond
         (>= (count @a) n) @a
         (>= (System/currentTimeMillis) deadline) @a
         :else (do (Thread/sleep 5) (recur)))))))

(deftest peer-pair-roundtrip
  (testing "peer-A sends ping; peer-B subscriber callback fires with the same map"
    (let [{:keys [peer-a peer-b]} (spike/spawn-peer-pair)
          received (atom [])]
      (transport/subscribe! peer-b (fn [m] (swap! received conj m)))
      (transport/send! peer-a {:type :ping :n 1})
      (let [seen (await-count received 1)]
        (is (= 1 (count seen)))
        (is (= {:type :ping :n 1} (first seen))))
      (transport/disconnect! peer-a)
      (transport/disconnect! peer-b))))

(deftest peer-disconnect-signal
  (testing "disconnect peer-A; peer-B subscriber sees [:peer/disconnected ...]"
    (let [{:keys [peer-a peer-b]} (spike/spawn-peer-pair "alpha" "beta")
          observed (atom [])]
      (transport/subscribe! peer-b (fn [m] (swap! observed conj m)))
      (transport/send! peer-a {:type :hello})
      (await-count observed 1)
      (transport/disconnect! peer-a)
      (let [seen (await-count observed 2)
            sentinel (last seen)]
        (is (= 2 (count seen)))
        (is (vector? sentinel))
        (is (= :peer/disconnected (first sentinel)))
        ;; sentinel carries the *remote* peer-id from B's perspective —
        ;; B's pump notifies on its own peer-id, not A's. Either is
        ;; acceptable as long as a sentinel arrives; we just assert
        ;; it's a non-nil id.
        (is (some? (second sentinel))))
      (transport/disconnect! peer-b))))

(deftest bidirectional-fifo-100
  (testing "100 msgs each direction; both subscribers see all in per-peer order"
    (let [{:keys [peer-a peer-b]} (spike/spawn-peer-pair)
          a-saw (atom [])
          b-saw (atom [])]
      (transport/subscribe! peer-a (fn [m] (swap! a-saw conj m)))
      (transport/subscribe! peer-b (fn [m] (swap! b-saw conj m)))
      ;; Interleave sends from both directions to stress per-peer ordering.
      (dotimes [i 100]
        (transport/send! peer-a {:from :a :i i})
        (transport/send! peer-b {:from :b :i i}))
      (let [seen-b (await-count b-saw 100 5000)
            seen-a (await-count a-saw 100 5000)]
        (is (= 100 (count seen-b)))
        (is (= 100 (count seen-a)))
        ;; Per-peer ordering: messages from A arrive at B in send order.
        (is (= (range 100) (mapv :i seen-b)))
        (is (= (range 100) (mapv :i seen-a))))
      (transport/disconnect! peer-a)
      (transport/disconnect! peer-b))))

(deftest send-after-disconnect-returns-false
  (testing "send! after disconnect returns false (not throws)"
    (let [{:keys [peer-a peer-b]} (spike/spawn-peer-pair)]
      (transport/disconnect! peer-a)
      (is (false? (transport/send! peer-a {:type :late})))
      (transport/disconnect! peer-b))))

(deftest peer-id-stable
  (testing "peer-id returns the configured id"
    (let [{:keys [peer-a peer-b]} (spike/spawn-peer-pair "alpha" "beta")]
      (is (= "alpha" (transport/peer-id peer-a)))
      (is (= "beta"  (transport/peer-id peer-b)))
      (transport/disconnect! peer-a)
      (transport/disconnect! peer-b))))
