(ns hive-agent.runtime.event-stream-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.event-stream :as stream]
            [hive-agent.runtime.process :as process]
            [hive-agent.runtime.process-test :as fixture])
  (:import [java.nio.charset StandardCharsets]))

(deftest events-drain-before-eof
  (let [{:keys [child writer exited]} (fixture/child-stub)
        calls (atom [])
        events (atom [])
        entered (promise)
        release (promise)
        ended (promise)
        client (process/connect-owned!
                 (fixture/->LauncherStub calls child) {}
                 {:on-event (fn [event]
                              (swap! events conj event)
                              (when (= "assistant" (:type event))
                                (deliver entered true) @release))
                  :on-disconnect #(deliver ended %)}
                 stream/connect-process!)]
    (try
      (.write writer (.getBytes
                       "{\"type\":\"assistant\"}\n{\"type\":\"result\",\"is_error\":false}\n"
                       StandardCharsets/UTF_8))
      (.flush writer)
      (is (true? (deref entered 1000 false)))
      (deliver exited 0)
      (.join ^Thread (:thread (first @calls)) 1000)
      (deliver release true)
      (is (= {:reason :stream/eof :execution :unknown} (deref ended 1000 nil)))
      (is (= ["assistant" "result"] (mapv :type @events)))
      (is (= {:error :stream/disconnected :execution :not-started}
             (stream/send-message! client {:type "user"})))
      (finally (deliver release true) (stream/close! client)))))

(deftest invalid-event-fails-closed-without-payload
  (let [{:keys [child writer destroyed]} (fixture/child-stub)
        ended (promise)
        events (atom [])
        client (stream/connect-process! child
                 {:on-event #(swap! events conj %)
                  :on-disconnect #(deliver ended %)})]
    (try
      (.write writer (.getBytes "[\"private-token\"]\n" StandardCharsets/UTF_8))
      (.flush writer)
      (is (= {:reason :stream/read-failed :execution :unknown} (deref ended 1000 nil)))
      (is (empty? @events))
      (is @destroyed)
      (finally (stream/close! client)))))

(deftest callback-failure-closes-once
  (let [{:keys [child writer]} (fixture/child-stub)
        ended (promise)
        calls (atom [])
        client (stream/connect-process! child
                 {:on-event (fn [_] (throw (ex-info "private payload" {})))
                  :on-disconnect (fn [event] (swap! calls conj event)
                                   (deliver ended true))})]
    (try
      (.write writer (.getBytes "{\"type\":\"assistant\"}\n" StandardCharsets/UTF_8))
      (.flush writer)
      (is (true? (deref ended 1000 false)))
      (stream/close! client)
      (is (= [{:reason :stream/read-failed :execution :unknown}] @calls))
      (finally (stream/close! client)))))
