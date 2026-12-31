;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-agent.sixth-sense.wait-inbox-test
  "`ss wait` woken by inbox mail addressed to the caller. The host mailbox
   is a stub :mail port (a queue plus a monitor), the clock is real but the
   bound short; no with-redefs."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [clojure.data.json :as json]))

(def me "coordinator:ef0b5cd5")

(defn- mailbox
  "A stub host mailbox: send! queues a message for `me` and wakes a parked
   reader; take! hands each message once."
  []
  (let [q   (atom [])
        mon (Object.)]
    {:send! (fn [body]
              (swap! q conj {"seq" (inc (count @q)) "id" "m-1" "from" "coordinator-bc9c6e20"
                             "time" 7 "body" body "inbox" "coordinator-ef0b5cd5"
                             "reply" "reply: swarm inbox send to=coordinator-bc9c6e20 body=..."})
              (locking mon (.notifyAll mon)))
     :port  {:take! (fn [caller]
                      (if (= caller me)
                        (let [[old _] (reset-vals! q [])] old)
                        []))
             :park! (fn [_ ms]
                      (locking mon (when (empty? @q) (.wait mon (long ms))))
                      (boolean (seq @q)))}}))

(defn- empty-drain [_] {:senses [] :cursor 0 :epoch "e"})

(defn- real-clock []
  {:now-ms #(System/currentTimeMillis) :sleep-ms #(Thread/sleep (long %))})

(deftest a-parked-wait-is-woken-by-a-send
  (let [{:keys [send! port]} (mailbox)
        p  (merge (real-clock) {:drain! empty-drain :mail port})
        t0 (System/currentTimeMillis)
        w  (future (tool/poll-wait p {:consumer me :receptor {:parent me}} 8000 me))]
    (Thread/sleep 150)
    (send! "merge A then B")
    (let [r (deref w 3000 ::timeout)]
      (is (not= ::timeout r))
      (is (< (- (System/currentTimeMillis) t0) 3000) "woken, not run to its 8 s bound")
      (let [s (first (get r "senses"))]
        (is (= "inbox" (get s "class")))
        (is (= "merge A then B" (get s "text")))
        (is (= "coordinator-bc9c6e20" (get s "agent")))
        (is (= "merge A then B" (get-in s ["detail" "inbox" "body"])))
        (is (re-find #"swarm inbox send to=coordinator-bc9c6e20" (get-in s ["detail" "reply"])))))))

(deftest mail-passes-a-narrow-receptor
  (testing "classes tuned to completed only, and a parent filter elsewhere"
    (let [{:keys [send! port]} (mailbox)
          seen (atom nil)
          p    {:drain! (fn [opts] (reset! seen opts) {:senses [] :cursor 3})
                :mail port :now-ms (constantly 0) :sleep-ms (fn [_] nil)
                :receptor (fn [_] {:receptor/classes #{:sense/completed}
                                   :receptor/parent "someone-else"})}]
      (send! {"order" 1})
      (let [r (json/read-str (:text (tool/handle-wait p {:_caller_id me :timeout_s 1})))]
        (is (= ["inbox"] (mapv #(get % "class") (get r "senses"))))
        (is (= {"order" 1} (get-in r ["senses" 0 "detail" "inbox" "body"])))
        (is (= "someone-else" (get-in @seen [:receptor :parent])) "the receptor itself is untouched")))))

(deftest mail-is-taken-once
  (let [{:keys [send! port]} (mailbox)
        p {:drain! empty-drain :mail port :now-ms (constantly 0) :sleep-ms (fn [_] nil)}]
    (send! "once")
    (is (= 1 (count (get (tool/poll-wait p {} 0 me) "senses"))))
    (is (= {"timeout" true} (tool/poll-wait p {} 0 me)) "not handed over twice")))

(deftest mail-rides-with-senses-that-matched
  (let [{:keys [send! port]} (mailbox)
        sense {:sense/id "s1" :sense/class :sense/completed :sense/agent "ling"
               :sense/parent me :sense/text "done" :sense/at 1}
        p {:drain! (fn [_] {:senses [sense] :cursor 4 :epoch "e"})
           :mail port :now-ms (constantly 0) :sleep-ms (fn [_] nil)}]
    (send! "also this")
    (is (= ["inbox" "completed"] (mapv #(get % "class") (get (tool/poll-wait p {} 0 me) "senses"))))))

(deftest without-a-caller-or-a-mail-port-wait-is-unchanged
  (let [{:keys [send! port]} (mailbox)
        slept (atom 0)
        p {:drain! empty-drain :mail port :now-ms (let [t (atom 0)] #(swap! t + 400))
           :sleep-ms (fn [_] (swap! slept inc))}]
    (send! "for me")
    (is (true? (get (tool/poll-wait p {} 1000 nil) "timeout")) "no caller: mail is not taken")
    (is (pos? @slept) "and the wait sleeps on the clock port")
    (is (true? (get (tool/poll-wait (dissoc p :mail) {} 0 me) "timeout")))))

(deftest mail->sense-shape
  (is (= {"id" "inbox-coordinator-x-3" "class" "inbox" "agent" "a" "parent" me
          "text" "{\"k\":1}" "at" 9
          "detail" {"inbox" {"seq" 3 "inbox" "coordinator-x" "from" "a" "time" 9 "body" {"k" 1}}
                    "reply" nil}}
         (tool/mail->sense me {"seq" 3 "inbox" "coordinator-x" "from" "a" "time" 9 "body" {"k" 1}}))))
