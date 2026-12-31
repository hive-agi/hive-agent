(ns hive-agent.loop.nats-inbox-test
  "The per-loop NATS inbox consumer, driven by scripted fetches (no broker):
   it feeds the loop's inbox, acks after the hand-off, drops a redelivered
   message id (also across a re-attach, the resume case), naks and stops when
   the inbox is closed, and says whether it is attached."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.host.ports :as host]
            [hive-agent.loop.inbox :as inbox]
            [hive-agent.loop.nats-inbox :as ni]))

(def ^:private ling "ling-nats-1")

(use-fixtures :each (fn [t] (ni/forget! ling) (t) (ni/forget! ling)))

(defn- msg
  [log id body]
  {:id id :body body
   :ack! #(swap! log conj [:ack id])
   :nak! #(swap! log conj [:nak id])})

(defn- await-until [pred]
  (loop [n 0] (cond (pred) true (> n 200) false :else (do (Thread/sleep 10) (recur (inc n))))))

(deftest inbox-ids-match-the-host-encoding
  (is (= "ling-1" (ni/inbox-id "ling-1")))
  (is (= "coordinator-12" (ni/inbox-id "coordinator:12")))
  (is (nil? (ni/inbox-id "a b")))
  (is (nil? (ni/inbox-id nil)))
  (is (= "hive.v1.inbox.ling-1" (ni/subject "ling-1"))))

(deftest decode-reads-the-host-envelope
  (let [env (json/write-str {:id "m1" :to "ling-1" :body "do it" :ts 1})]
    (is (= {:id "m1" :body "do it"} (ni/decode (.getBytes env "UTF-8")))))
  (is (= {:body "raw"} (ni/decode (.getBytes "raw" "UTF-8")))))

(deftest a-batch-feeds-the-inbox-and-acks-after-the-hand-off
  (let [box   (inbox/make)
        log   (atom [])
        stats (atom {})
        out   (ni/deliver-batch! ling [(msg log "m1" "one") (msg log "m2" "two")]
                                 #(inbox/offer! box {:role "user" :content %}) stats)]
    (is (= :ok out))
    (is (= ["one" "two"] (mapv :content (inbox/drain! box))))
    (is (= [[:ack "m1"] [:ack "m2"]] @log))
    (is (= 2 (:delivered @stats)))))

(deftest a-redelivered-message-id-is-ignored
  (let [box   (inbox/make)
        log   (atom [])
        stats (atom {})
        offer #(inbox/offer! box {:role "user" :content %})]
    (ni/deliver-batch! ling [(msg log "m1" "one")] offer stats)
    (testing "the same id again, as JetStream redelivers an unacked message"
      (is (= :ok (ni/deliver-batch! ling [(msg log "m1" "one") (msg log "m3" "three")] offer stats)))
      (is (= ["one" "three"] (mapv :content (inbox/drain! box))) "m1 queued once")
      (is (= 1 (:duplicates @stats)))
      (is (= [[:ack "m1"] [:ack "m1"] [:ack "m3"]] @log) "the duplicate is acked so it stops"))
    (testing "across a resume: a new run's inbox under the same ling id"
      (let [box2 (inbox/make)]
        (ni/deliver-batch! ling [(msg log "m3" "three")]
                           #(inbox/offer! box2 {:role "user" :content %}) stats)
        (is (empty? (inbox/drain! box2)))))
    (testing "forget! (the ling was killed) clears the memory"
      (ni/forget! ling)
      (is (not (ni/seen? ling "m1"))))))

(deftest a-closed-inbox-naks-the-rest-and-stops
  (let [box (inbox/make)
        log (atom [])]
    (inbox/close! box)
    (is (= :closed (ni/deliver-batch! ling [(msg log "m1" "one") (msg log "m2" "two")]
                                      #(inbox/offer! box {:role "user" :content %}) (atom {}))))
    (is (= [[:nak "m1"] [:nak "m2"]] @log))
    (is (not (ni/seen? ling "m1")) "a nak'd id is not remembered: the next run gets it")))

(deftest attach-reads-until-detached-and-reports-attachment
  (let [box     (inbox/make)
        log     (atom [])
        batches (atom [[(msg log "a1" "first")] [(msg log "a1" "first") (msg log "a2" "second")]])
        fetch   (fn [_conn _id _n _wait]
                  (let [[b] (swap-vals! batches #(vec (rest %)))]
                    (or (first b) (do (Thread/sleep 5) []))))
        token   (ni/attach! ling #(inbox/offer! box {:role "user" :content %})
                            {:fetch-fn fetch :conn-fn (constantly :conn)})]
    (is (some? token))
    (is (ni/attached? ling))
    (is (await-until #(= 2 (:delivered (ni/status ling)))))
    (is (= ["first" "second"] (mapv :content (inbox/drain! box))))
    (is (= 1 (:duplicates (ni/status ling))))
    (is (true? (ni/detach! ling token)))
    (is (not (ni/attached? ling)))
    (is (nil? (ni/detach! ling token)) "a second detach is a no-op")))

(deftest the-reader-long-polls
  (testing "each pull waits 5-30 s, never the 1 s jnats minimum that misses heartbeats"
    (let [waits (atom [])
          fetch (fn [_conn _id _n wait-ms]
                  (swap! waits conj wait-ms)
                  (Thread/sleep 5)
                  [])
          token (ni/attach! ling (constantly true) {:fetch-fn fetch :conn-fn (constantly :conn)})]
      (is (await-until #(seq @waits)))
      (ni/detach! ling token)
      (is (every? #(<= 5000 % 30000) @waits) (pr-str @waits))
      (is (= ni/fetch-wait-ms (first @waits)))))
  (testing "a detach interrupts a pull that is waiting, so stopping stays prompt"
    (let [started  (promise)
          stopped  (promise)
          fetch    (fn [_conn _id _n wait-ms]
                     (deliver started wait-ms)
                     (try (Thread/sleep (long wait-ms)) []
                          (catch InterruptedException e (deliver stopped true) (throw e))))
          token    (ni/attach! ling (constantly true) {:fetch-fn fetch :conn-fn (constantly :conn)})]
      (is (= ni/fetch-wait-ms (deref started 2000 ::none)))
      (ni/detach! ling token)
      (is (true? (deref stopped 2000 false)))
      (is (not (ni/attached? ling)))))
  (testing ":wait-ms overrides the default"
    (let [seen  (promise)
          token (ni/attach! ling (constantly true)
                            {:wait-ms 7000 :conn-fn (constantly :conn)
                             :fetch-fn (fn [_ _ _ w] (deliver seen w) (Thread/sleep 5) [])})]
      (is (= 7000 (deref seen 2000 ::none)))
      (ni/detach! ling token))))

(deftest a-reader-that-hits-a-closed-inbox-detaches-itself
  (let [box   (inbox/make)
        log   (atom [])
        _     (inbox/close! box)
        token (ni/attach! ling #(inbox/offer! box {:role "user" :content %})
                          {:fetch-fn (fn [& _] [(msg log "c1" "late")])
                           :conn-fn  (constantly :conn)})]
    (is (some? token))
    (is (await-until #(not (ni/attached? ling))))
    (is (= [:nak "c1"] (first @log)))))

(deftest no-bus-no-attachment
  (with-redefs [host/live-nats-connection (constantly nil)]
    (is (nil? (ni/attach-live! ling (constantly true))) "standalone: no host connection")
    (is (not (ni/attached? ling)))))
