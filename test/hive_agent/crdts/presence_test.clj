(ns hive-agent.crdts.presence-test
  "T8 presence registry tests.

   Coverage:
     - peer-A announce → peer-B (after merge-remote!) discovers peer-A
     - subscribe-changes! receives :presence/announced + :presence/departed
     - hive-events :presence/announced + :presence/departed dispatched
       (verified via with-redefs of dispatch/emit!)
     - tombstone propagation: A departs, B sees disappearance after merge"
  (:require [clojure.test                   :refer [deftest is testing]]
            [hive-agent.crdts.presence      :as presence]
            [hive-agent.events.dispatch     :as dispatch]
            [hive-agent.events.taxonomy     :as taxonomy]))

;; -----------------------------------------------------------------------------
;; Fixtures
;; -----------------------------------------------------------------------------

(defn- with-emit-capture
  "Run `f` with `dispatch/emit!` redefed to a capture, returning
   `[result captured]` where `captured` is a vector of every event-v emitted."
  [f]
  (let [captured (atom [])
        orig-emit @#'dispatch/emit!]
    (with-redefs [dispatch/emit!
                  (fn [event-v]
                    (swap! captured conj event-v)
                    ;; Mirror non-fatal contract — return event-v.
                    (orig-emit event-v))]
      [(f) @captured])))

(defn- ids-of [captured]
  (mapv first captured))

;; -----------------------------------------------------------------------------
;; Track 2 / T8 tests
;; -----------------------------------------------------------------------------

(deftest taxonomy-includes-presence-departed
  (testing ":presence/departed registered in event taxonomy"
    (is (= :presence (get taxonomy/event-taxonomy :presence/departed)))
    (is (= :presence (get taxonomy/event-taxonomy :presence/announced)))))

(deftest peer-a-announce-discovered-by-b
  (testing "peer-A announces; after merge-remote! peer-B sees A's metadata"
    (let [reg-a (presence/new-presence "alpha")
          reg-b (presence/new-presence "beta")]
      (presence/announce! reg-a "alpha"
                          {:persona-id "scout"
                           :capabilities [:explore]
                           :timestamp 1})
      (presence/merge-remote! reg-b (presence/raw-state reg-a))
      (let [peers-b (presence/peers reg-b)]
        (is (contains? peers-b "alpha"))
        (is (= "scout" (:persona-id (get peers-b "alpha"))))
        (is (= [:explore] (:capabilities (get peers-b "alpha"))))))))

(deftest subscribe-fires-and-event-dispatched-on-announce
  (testing "peer-B subscribes; merge of A's announce fires sub + emits :presence/announced"
    (let [reg-a (presence/new-presence "alpha")
          reg-b (presence/new-presence "beta")
          sub-fired (atom [])]
      (presence/subscribe-changes! reg-b (fn [ev-v] (swap! sub-fired conj ev-v)))
      (let [[_ captured]
            (with-emit-capture
              (fn []
                (presence/announce! reg-a "alpha"
                                    {:persona-id "scout"
                                     :capabilities []
                                     :timestamp 1})
                (presence/merge-remote! reg-b (presence/raw-state reg-a))))]
        ;; Subscriber on B should fire exactly once for the new peer.
        (is (= 1 (count @sub-fired)))
        (is (= :presence/announced (first (first @sub-fired))))
        (let [payload (second (first @sub-fired))]
          (is (= "alpha" (:peer-id payload)))
          (is (= "scout" (:persona-id payload))))
        ;; Across both registries, dispatch/emit! sees:
        ;;   1× announce on A's local announce!
        ;;   1× announce on B's merge-remote! diff
        (let [ids (ids-of captured)]
          (is (every? #{:presence/announced} ids))
          (is (>= (count (filter #{:presence/announced} ids)) 2)))))))

(deftest depart-emits-event-and-removes-peer
  (testing "A departs; A's peers no longer contains the peer-id; event emitted"
    (let [reg-a (presence/new-presence "alpha")]
      (presence/announce! reg-a "alpha"
                          {:persona-id "scout" :capabilities [] :timestamp 1})
      (let [[_ captured]
            (with-emit-capture
              (fn []
                (presence/depart! reg-a "alpha" :shutdown)))]
        (is (not (contains? (presence/peers reg-a) "alpha")))
        (let [ids (ids-of captured)]
          (is (some #{:presence/departed} ids)))
        (let [departed-ev (first (filter (fn [[id _]] (= :presence/departed id)) captured))
              payload     (second departed-ev)]
          (is (= "alpha"   (:peer-id payload)))
          (is (= :shutdown (:reason payload))))))))

(deftest merge-remote-fires-departed-on-tombstone
  (testing "A announces+departs; B merges both; B's subscriber sees announce then depart"
    (let [reg-a (presence/new-presence "alpha")
          reg-b (presence/new-presence "beta")
          sub-events (atom [])]
      (presence/subscribe-changes! reg-b (fn [ev-v] (swap! sub-events conj ev-v)))
      ;; Step 1: A announces; B merges → sub fires :presence/announced.
      (presence/announce! reg-a "alpha"
                          {:persona-id "scout" :capabilities [] :timestamp 1})
      (presence/merge-remote! reg-b (presence/raw-state reg-a))
      ;; Step 2: A departs; B merges → sub fires :presence/departed.
      (presence/depart! reg-a "alpha" :shutdown)
      (presence/merge-remote! reg-b (presence/raw-state reg-a))
      (let [ids (ids-of @sub-events)]
        (is (= [:presence/announced :presence/departed] ids))
        (is (not (contains? (presence/peers reg-b) "alpha"))))
      (let [departed-payload (second (last @sub-events))]
        (is (= "alpha"          (:peer-id departed-payload)))
        ;; merge-remote! attributes the disappearance with :remote-removed
        (is (= :remote-removed  (:reason departed-payload)))))))

(deftest builder-validates-event-id
  (testing "builders refuse unknown presence events at build time"
    (is (thrown? clojure.lang.ExceptionInfo
                 (#'hive-agent.events.builders/event :presence/bogus {})))))
