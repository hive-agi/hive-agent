(ns hive-agent.swarm.ling-wave-fallback-test
  "A wave member may name its own fallback models, and a collect asked to
   return on failure answers as soon as one member is dead instead of holding
   the parent until every member ends. Fake backend: no provider call."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.swarm.ling-wave :as lw]
            [hive-agent.swarm.wave-params :as wp]
            [hive-spi.addon.headless]))

(def ^:private fake-backend
  (reify hive-spi.addon.headless/IHeadlessBackend
    (headless-spawn! [_ ctx _] (:id ctx))
    (headless-dispatch! [_ _ _] true)))

(deftest a-member-names-its-fallback-models
  (is (= [] (wp/member-fallbacks {})))
  (is (= ["m-b"] (wp/member-fallbacks {:fallback_models "m-b"})))
  (is (= ["m-b" "m-c"] (wp/member-fallbacks {"fallback_models" ["m-b" " " "m-c"]})))
  (is (thrown? clojure.lang.ExceptionInfo (wp/member-fallbacks {:fallback_models 7})))
  (is (= ["m-b"] (:fallback-models (wp/normalize-provider {:provider "venice" :fallback_models ["m-b"]}))))
  (is (not (contains? (wp/normalize-provider {:provider "venice"}) :fallback-models))))

(deftest a-members-fallbacks-reach-its-spawn-ctx
  (let [ctxs (atom [])
        backend (reify hive-spi.addon.headless/IHeadlessBackend
                  (headless-spawn! [_ ctx _] (swap! ctxs conj ctx) (:id ctx))
                  (headless-dispatch! [_ _ _] true))
        w (lw/->ling-wave backend)]
    (try
      (lw/launch! w {:task "t" :providers [{:provider :venice :fallback-models ["m-b"]}
                                           {:provider :venice}]})
      (is (= [["m-b"] nil] (mapv :fallback-models @ctxs)))
      (finally (lw/dispose! w)))))

(deftest return-on-failure-answers-at-the-first-dead-member
  (let [w (lw/->ling-wave fake-backend)]
    (try
      (let [h  (lw/launch! w {:task "t" :providers [{:provider :venice} {:provider :venice}]})
            [a b] (mapv :ling-id (:members h))]
        (swap! (:results-atom w) assoc a {:status :failed :error-message "no answer within 270000 ms"})
        (let [t0 (System/currentTimeMillis)
              c  (lw/wave-collect! w (:wave-id h) {:timeout-ms 30000 :poll-ms 20 :return-on :failure})]
          (is (< (- (System/currentTimeMillis) t0) 5000) "did not wait out the live member")
          (is (= :failed (:status (first c))))
          (is (= "no answer within 270000 ms" (:error-message (first c))))
          (is (= :pending (:status (second c))) "the live member is still pending")
          (is (= b (:ling-id (second c))))))
      (finally (lw/dispose! w)))))

(deftest without-return-on-a-collect-still-waits-for-every-member
  (let [w (lw/->ling-wave fake-backend)]
    (try
      (let [h (lw/launch! w {:task "t" :providers [{:provider :venice} {:provider :venice}]})
            a (get-in h [:members 0 :ling-id])]
        (swap! (:results-atom w) assoc a {:status :failed :error-message "dead"})
        (let [t0 (System/currentTimeMillis)
              c  (lw/wave-collect! w (:wave-id h) {:timeout-ms 400 :poll-ms 20})]
          (is (>= (- (System/currentTimeMillis) t0) 350) "held to its deadline")
          (is (= [:failed :pending] (mapv :status c)))))
      (finally (lw/dispose! w)))))
