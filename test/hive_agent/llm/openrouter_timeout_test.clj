(ns hive-agent.llm.openrouter-timeout-test
  "A provider that accepts the connection and then says nothing used to hang the
   agent forever: the loop reads its abort flag only BETWEEN turns, so nothing
   downstream could rescue a blocked socket. These tests use a real server that
   accepts and never answers, because that is the failure that happened."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.openrouter :as or])
  (:import [java.net ServerSocket]))

(defn- silent-server
  "A socket that accepts one connection and never writes a byte. Answers
   {:port n :close (fn [])}."
  []
  (let [ss     (ServerSocket. 0)
        keeper (atom [])
        t      (doto (Thread.
                      (fn []
                        (try
                          (while (not (.isClosed ss))
                            (swap! keeper conj (.accept ss)))
                          (catch Exception _ nil))))
                 (.setDaemon true)
                 (.start))]
    {:port  (.getLocalPort ss)
     :close (fn []
              (.interrupt t)
              (doseq [s @keeper] (try (.close s) (catch Exception _ nil)))
              (.close ss))}))

(deftest resolve-timeouts-layers-request-over-registry-over-default
  (testing "defaults apply when nobody says otherwise"
    (is (= or/default-timeouts (or/resolve-timeouts {} {}))))
  (testing "a deployment can set them per provider, a caller per request"
    (is (= 3000 (:conn-timeout (or/resolve-timeouts {:timeouts {:conn-timeout 3000}} {}))))
    (is (= 5000 (:socket-timeout (or/resolve-timeouts {:timeouts {:socket-timeout 9000}}
                                                      {:timeouts {:socket-timeout 5000}})))))
  (testing "the unbounded behaviour stays reachable, but has to be asked for"
    (is (= {} (or/resolve-timeouts {} {:timeouts {:conn-timeout 0 :socket-timeout nil}})))))

(deftest a-server-that-never-answers-times-out-instead-of-hanging
  (let [{:keys [port close]} (silent-server)]
    (try
      (let [timed-request @(resolve 'hive-agent.llm.openrouter/timed-request)
            t0   (System/nanoTime)
            [resp ms cause] (timed-request (str "http://127.0.0.1:" port "/v1/chat/completions")
                                           {"Content-Type" "application/json"}
                                           {:model "m" :messages []}
                                           false
                                           {:conn-timeout 2000 :socket-timeout 1500})
            wall (quot (- (System/nanoTime) t0) 1000000)]
        (is (nil? resp))
        (is (some? cause) "the read deadline surfaces as a network exception")
        (is (< wall 15000) (str "returned in " wall "ms, so the call is bounded"))
        (is (>= ms 1000) "and it waited for the deadline rather than failing instantly"))
      (finally (close)))))

(deftest an-unbounded-read-is-what-the-default-prevents
  (testing "the shipped default sets both deadlines"
    (is (pos? (:conn-timeout or/default-timeouts)))
    (is (pos? (:socket-timeout or/default-timeouts)))
    (is (<= (:conn-timeout or/default-timeouts) (:socket-timeout or/default-timeouts))
        "connecting is fast; generating tokens is not, so the read deadline is the generous one")))
