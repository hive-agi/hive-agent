(ns hive-agent.sixth-sense.collect-test
  "The collect adapters against STUB host ports (DIP): a stub delivery
   protocol + registry stands in for hive-mcp's IDeliveryChannel, and a plain
   atom stands in for its pending-asks."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.state :as state]))

;; A stand-in for hive-mcp.protocols.delivery-channel: same method names,
;; same registry shape, no host.
(defprotocol StubDeliveryChannel
  (channel-id [this])
  (available? [this])
  (deliver! [this event]))

(defn- stub-port []
  (let [channels (atom {})]
    {:channels    channels
     :port        {:protocol    StubDeliveryChannel
                   :register!   (fn [ch] (swap! channels assoc (channel-id ch) ch))
                   :unregister! (fn [id] (swap! channels dissoc id))}
     :fanout!     (fn [event]
                    (doseq [ch (vals @channels) :when (available? ch)]
                      (deliver! ch event)))}))

(defn- clock [] 777)

(deftest delivery-channel-source-perceives-fanned-out-shouts
  (let [{:keys [channels port fanout!]} (stub-port)
        s   (state/->sensorium {:clock clock})
        src (collect/delivery-channel-source (constantly port))]
    (collect/attach! src (partial state/sense! s))
    (is (= [:sixth-sense] (keys @channels)))
    (fanout! {:agent-id "l1" :event-type :progress :message "turn 3"})
    (fanout! {:agent-id "l1" :event-type :blocked :message "need creds" :shout-id "x1"
              :parent-id "coord" :project-id "hive"})
    (fanout! {:tool-name :memory-add :agent-id "l1" :event-type :completed})
    (fanout! {:agent-id "l2" :event-type :completed :message "done" :shout-id "x2"})
    (let [{:keys [senses cursor]} (state/drain s nil)]
      (is (= [:sense/blocked :sense/completed] (mapv :sense/class senses)) "chatter and tool notes dropped")
      (is (= 2 cursor))
      (is (= 777 (:sense/at (second senses))) "clock stands in for a missing timestamp"))
    (testing "a sink failure never reaches the host fanout"
      (let [bad (collect/delivery-channel-source (constantly port))]
        (collect/attach! bad (fn [_] (throw (ex-info "boom" {}))))
        (is (nil? (fanout! {:agent-id "l3" :event-type :error :message "x"})))))
    (collect/detach! src)
    (is (empty? @channels))))

(deftest no-host-attaches-nothing
  (let [src (collect/delivery-channel-source (constantly nil))]
    (is (= src (collect/attach! src identity)))
    (is (= src (collect/detach! src)))))

(deftest pending-ask-source-hears-asks
  (let [asks (atom {})
        s    (state/->sensorium {:clock clock})
        src  (collect/pending-ask-source (constantly asks) clock)]
    (collect/attach! src (partial state/sense! s))
    (swap! asks assoc "ask-1" {:agent-id "l1" :question "delete 50 files?" :options ["yes" "no"]})
    (swap! asks dissoc "ask-1")
    (let [[sense :as senses] (:senses (state/drain s nil))]
      (is (= 1 (count senses)))
      (is (= {:sense/id "ask-1" :sense/class :sense/ask :sense/agent "l1"
              :sense/text "delete 50 files? [options: yes | no]"}
             (select-keys sense [:sense/id :sense/class :sense/agent :sense/text]))))
    (collect/detach! src)
    (swap! asks assoc "ask-2" {:agent-id "l1" :question "again?"})
    (is (= 1 (count (:senses (state/drain s nil)))) "detached")))

(deftest a-pending-ask-keeps-its-askers-parent
  (testing "pure: ask->shout carries :parent-id/:project-id only when stored"
    (is (= {:parent-id "coord" :project-id "hive"}
           (select-keys (collect/ask->shout "a" {:agent-id "l1" :question "q" :parent-id "coord" :project-id "hive"} 1)
                        [:parent-id :project-id])))
    (is (not-any? #(contains? (collect/ask->shout "a" {:agent-id "l1" :question "q"} 1) %)
                  [:parent-id :project-id])))
  (let [asks (atom {})
        s    (state/->sensorium {:clock clock})
        src  (collect/pending-ask-source (constantly asks) clock)]
    (collect/attach! src (partial state/sense! s))
    (swap! asks assoc "ask-p" {:agent-id "l1" :question "ship it?" :parent-id "coord" :project-id "hive"})
    (swap! asks assoc "ask-o" {:agent-id "l2" :question "other?" :parent-id "someone-else"})
    (let [senses (:senses (state/drain s nil {:receptor/parent "coord"} nil))]
      (is (= ["ask-p"] (mapv :sense/id senses)) "a receptor tuned to the asker's parent hears the ask")
      (is (= ["coord" "hive"] ((juxt :sense/parent :sense/project) (first senses)))))
    (collect/detach! src)))

(deftest epoch-stable-per-log-new-per-log
  (let [s (state/->sensorium {:clock clock})
        e (:epoch (state/drain s nil))]
    (is (string? e))
    (is (uuid? (parse-uuid e)) "minted as a uuid string")
    (state/sense! s {:agent-id "a" :event-type :blocked :message "x" :shout-id "ep1"})
    (is (= e (:epoch (state/drain s nil)) (:epoch (state/drain s 1)) (state/epoch s))
        "stable across drains and appends of one log")
    (is (not= e (:epoch (state/drain (state/->sensorium {:clock clock}) nil)))
        "a fresh log (restart / reset) has a new epoch")
    (is (= "fixed" (state/epoch (state/->sensorium {:epoch "fixed"}))) "creator may supply it")))

(deftest tuned-receptor-filters-on-drain-not-on-intake
  (let [s (state/->sensorium {:clock clock})]
    (state/sense! s {:agent-id "a" :event-type :blocked :shout-id "1" :parent-id "c1"})
    (state/sense! s {:agent-id "b" :event-type :blocked :shout-id "2" :parent-id "c2"})
    (state/tune! s {:receptor/parent "c2"})
    (is (= ["b"] (map :sense/agent (:senses (state/drain s nil)))))
    (state/tune! s nil)
    (is (= ["a" "b"] (map :sense/agent (:senses (state/drain s nil)))))
    (is (thrown? clojure.lang.ExceptionInfo (state/tune! s {:receptor/parent 7})))))

(deftest reply-routing
  (let [calls (atom [])
        port  {:pending-ask? #{"ask-1"}
               :respond!     (fn [id m] (swap! calls conj [:respond id m]) {:ok true :routed :respond})
               :nudge!       (fn [id m] (swap! calls conj [:nudge id m]) {:ok true :routed :nudge})}]
    (is (= :respond (:routed (api/reply! port {:to "ask-1" :message "yes"}))))
    (is (= :nudge (:routed (api/reply! port {:to "ling-7" :message "status?"}))))
    (is (false? (:ok (api/reply! port {:to "" :message "x"}))))
    (is (= [[:respond "ask-1" "yes"] [:nudge "ling-7" "status?"]] @calls))))
