(ns hive-agent.loop.inbox-order-test
  "Ling-sequence ordering across the two inbox routes. The falsifying case is
   a NATS blip: m1 was published to the ling's NATS inbox, the bus blipped,
   the host fell back to the in-process :headless-ling route for m2, and m2
   reached the loop before the consumer fetched m1. With the stamps, m2 waits
   for m1; without them (an unstamped dispatch) it overtakes it."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.inbox :as inbox]
            [hive-agent.loop.inbox-order :as order]
            [hive-agent.loop.nats-inbox :as ni]))

(def ^:private ling "ling-order-1")

(use-fixtures :each (fn [t] (ni/forget! ling) (t) (ni/forget! ling)))

(def ^:private ordered-step
  "The headless route's ordering wrapper (private in the adapter)."
  @#'adapter/ordered-step)

(defn- nats-msg
  [log id body ling-seq]
  {:id id :body body :meta (when ling-seq {:ling-seq ling-seq})
   :ack! #(swap! log conj [:ack id])
   :nak! #(swap! log conj [:nak id])})

(defn- headless-dispatch
  "The in-process route of task TASK-OPTS: the step runs on its own thread,
   as headless-dispatch!'s future does, and hands the task to BOX."
  [box task-opts]
  (future
    (ordered-step ling task-opts
                  (fn []
                    (inbox/offer! box {:role "user" :content (:task task-opts)})
                    (order/release! ling task-opts)
                    :handed-off))))

(defn- contents [box] (mapv :content (:msgs @box)))

(defn- await-until [pred]
  (loop [n 0] (cond (pred) true (> n 300) false :else (do (Thread/sleep 10) (recur (inc n))))))

(deftest stamps-are-read-from-task-opts-and-meta
  (let [s {:epoch "e" :seq 2 :after 1}]
    (is (= s (order/stamp {:task "x" :ling-seq s})))
    (is (= s (order/stamp s)))
    (is (nil? (order/stamp {:task "x"})))
    (is (nil? (order/stamp nil)))
    (is (nil? (order/stamp {:ling-seq {:seq "2"}})) "an invalid stamp is no stamp")))

(deftest a-blip-cannot-reorder-the-inbox
  (testing "m1 went to NATS, the blip sent m2 in-process: m2 waits for m1"
    (let [box (inbox/make)
          log (atom [])
          m1  {:epoch "host-1" :seq 1 :after nil}
          m2  {:epoch "host-1" :seq 2 :after 1}
          ;; The fallback route gets m2 while m1 still sits in the stream.
          f2  (headless-dispatch box {:task "two" :ling-seq m2})]
      (Thread/sleep 150)
      (is (= [] (contents box)) "m2 is held: its predecessor m1 was not handed off")
      (is (not (realized? f2)))
      ;; The consumer re-fetches after the blip and hands m1 off.
      (is (= :ok (ni/deliver-batch! ling [(nats-msg log "t1" "one" m1)]
                                    #(inbox/offer! box {:role "user" :content %})
                                    (atom {}))))
      (is (= :handed-off (deref f2 3000 ::stuck)))
      (is (= ["one" "two"] (contents box)) "the inbox keeps send order")
      (is (= [[:ack "t1"]] @log))))

  (testing "control: unstamped, the fallback overtakes the NATS message"
    (let [box (inbox/make)
          f2  (headless-dispatch box {:task "two"})]
      (is (= :handed-off (deref f2 3000 ::stuck)))
      (ni/deliver-batch! ling [(nats-msg (atom []) "u1" "one" nil)]
                         #(inbox/offer! box {:role "user" :content %}) (atom {}))
      (is (= ["two" "one"] (contents box)) "this is the reorder the stamps prevent"))))

(deftest the-nats-route-waits-for-an-in-process-predecessor
  (let [box   (inbox/make)
        stats (atom {})
        m1    {:epoch "host-2" :seq 1 :after nil}
        m2    {:epoch "host-2" :seq 2 :after 1}
        ;; m2 came over NATS first; m1 is still on its way in-process.
        f     (future (ni/deliver-batch! ling [(nats-msg (atom []) "t2" "two" m2)]
                                         #(inbox/offer! box {:role "user" :content %}) stats))]
    (Thread/sleep 150)
    (is (= [] (contents box)))
    @(headless-dispatch box {:task "one" :ling-seq m1})
    (is (= :ok (deref f 3000 ::stuck)))
    (is (= ["one" "two"] (contents box)))
    (is (= 1 (:delivered @stats)))))

(deftest a-failed-predecessor-does-not-hold-the-next-message
  (let [box (inbox/make)
        m1  {:epoch "host-3" :seq 1 :after nil}
        m2  {:epoch "host-3" :seq 2 :after 1}]
    (is (thrown? Exception (ordered-step ling {:task "one" :ling-seq m1}
                                         #(throw (ex-info "refused" {})))))
    (is (order/released? ling "host-3" 1) "a refused dispatch still releases its seq")
    (is (= :handed-off (deref (headless-dispatch box {:task "two" :ling-seq m2}) 3000 ::stuck)))))

(deftest a-lost-predecessor-is-given-up-after-the-hold
  (binding [order/*hold-ms* 100]
    (let [stats (atom {})
          box   (inbox/make)
          lost  {:epoch "host-4" :seq 7 :after 6}]
      (is (= :ok (ni/deliver-batch! ling [(nats-msg (atom []) "t7" "seven" lost)]
                                    #(inbox/offer! box {:role "user" :content %}) stats)))
      (is (= ["seven"] (contents box)) "liveness wins over order")
      (is (= 1 (:out-of-order @stats))))))

(deftest a-duplicate-still-releases-its-seq
  (let [box (inbox/make)
        m1  {:epoch "host-5" :seq 1 :after nil}
        offer #(inbox/offer! box {:role "user" :content %})]
    (ni/deliver-batch! ling [(nats-msg (atom []) "d1" "one" m1)] offer (atom {}))
    (order/forget! ling)
    (ni/deliver-batch! ling [(nats-msg (atom []) "d1" "one" m1)] offer (atom {}))
    (is (order/released? ling "host-5" 1))
    (is (= ["one"] (contents box)))))

(deftest seqs-beyond-the-window-collapse-into-a-floor
  (dotimes [i 600] (order/release! ling {:epoch "host-6" :seq (inc i)}))
  (is (order/released? ling "host-6" 1))
  (is (order/released? ling "host-6" 600))
  (is (not (order/released? ling "host-6" 601)))
  (is (await-until #(order/ready? ling {:epoch "host-6" :seq 601 :after 600}))))
