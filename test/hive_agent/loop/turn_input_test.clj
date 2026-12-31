(ns hive-agent.loop.turn-input-test
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.turn-input :as turn-input]))

(deftest user-message-coerces-content
  (is (= {:role "user" :content "42"}
         (turn-input/user-message 42))))

(deftest prepare-drains-queue-and-records-transcript
  (testing "queued messages append to history and transcript"
    (let [ch (async/chan 4)
          transcript (atom [])
          messages [{:role "system" :content "s"}]]
      (async/>!! ch "a")
      (async/>!! ch "b")
      (is (= {:messages [{:role "system" :content "s"}
                         {:role "user" :content "a"}
                         {:role "user" :content "b"}]
              :injected ["a" "b"]}
             (turn-input/prepare! {:messages messages
                                   :message-queue ch
                                   :transcript-log transcript
                                   :turn 1})))
      (is (= [{:role "user" :content "a"}
              {:role "user" :content "b"}]
             @transcript)))))
