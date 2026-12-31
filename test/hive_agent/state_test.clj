(ns hive-agent.state-test
  "Unit tests for hive-agent.state — AgentState / Event ADT + transition fn.

   Coverage:
     - All legal transitions produce an ok Result with the expected target.
     - A representative set of illegal transitions (>=4) produce err Results
       with category :illegal-transition.
     - :done (and :error) are terminal: no event transitions them further."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.state :as s]
            [hive-dsl.adt    :as adt]
            [hive-dsl.result :as r]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- ok-variant
  "Given a transition Result, assert ok and return the resulting variant kw."
  [res]
  (is (r/ok? res) (str "expected ok Result, got " (pr-str res)))
  (adt/adt-variant (:ok res)))

(defn- err-cat
  "Given a transition Result, assert err and return its category."
  [res]
  (is (r/err? res) (str "expected err Result, got " (pr-str res)))
  (:error res))

;; =============================================================================
;; Construction smoke
;; =============================================================================

(deftest state-and-event-construct
  (testing "AgentState variants construct with correct adt metadata"
    (doseq [s [(s/agent-state :idle)
               (s/agent-state :spawning       {:parent :p})
               (s/agent-state :executing      {:turn 1 :strategy :default})
               (s/agent-state :awaiting-peers {:deps #{:a}})
               (s/agent-state :merging        {:children #{:a}})
               (s/agent-state :done           {:exit-code :completed :result nil})
               (s/agent-state :error          {:err {:why :boom}})]]
      (is (s/agent-state? s))
      (is (= :AgentState (:adt/type s)))))

  (testing "Event variants construct with correct adt metadata"
    (doseq [e [(s/event :event/turn-started   {:turn 1})
               (s/event :event/tool-response  {:tool-calls []})
               (s/event :event/text-response)
               (s/event :event/peer-arrived   {:peer :p})
               (s/event :event/peer-result    {:peer :p :result nil})
               (s/event :event/max-turns)
               (s/event :event/constraint-hit {:constraint :budget})
               (s/event :event/abort)
               (s/event :event/fatal          {:err {:why :x}})]]
      (is (s/event? e))
      (is (= :Event (:adt/type e))))))

;; =============================================================================
;; Legal transitions — one per edge
;; =============================================================================

(deftest legal-transitions-from-idle
  (let [s0 (s/agent-state :idle)]
    (is (= :spawning (ok-variant (s/transition s0 (s/event :event/turn-started {:turn 1})))))
    (is (= :done     (ok-variant (s/transition s0 (s/event :event/abort)))))
    (is (= :error    (ok-variant (s/transition s0 (s/event :event/fatal {:err {:why :x}})))))))

(deftest legal-transitions-from-spawning
  (let [s0 (s/agent-state :spawning {:parent :p})]
    (is (= :executing (ok-variant (s/transition s0 (s/event :event/turn-started {:turn 1})))))
    (is (= :done      (ok-variant (s/transition s0 (s/event :event/abort)))))
    (is (= :error     (ok-variant (s/transition s0 (s/event :event/fatal {:err {}})))))))

(deftest legal-transitions-from-executing
  (let [s0 (s/agent-state :executing {:turn 1 :strategy :default})]
    (is (= :executing      (ok-variant (s/transition s0 (s/event :event/turn-started {:turn 2})))))
    (is (= :executing      (ok-variant (s/transition s0 (s/event :event/tool-response {:tool-calls []})))))
    (is (= :done           (ok-variant (s/transition s0 (s/event :event/text-response)))))
    (is (= :awaiting-peers (ok-variant (s/transition s0 (s/event :event/peer-arrived {:peer :p})))))
    (is (= :done           (ok-variant (s/transition s0 (s/event :event/max-turns)))))
    (is (= :done           (ok-variant (s/transition s0 (s/event :event/constraint-hit {:constraint :budget})))))
    (is (= :done           (ok-variant (s/transition s0 (s/event :event/abort)))))
    (is (= :error          (ok-variant (s/transition s0 (s/event :event/fatal {:err {}})))))))

(deftest legal-transitions-from-awaiting-peers
  (testing "peer-arrived stays in :awaiting-peers and grows deps"
    (let [s0 (s/agent-state :awaiting-peers {:deps #{:a}})
          r  (s/transition s0 (s/event :event/peer-arrived {:peer :b}))]
      (is (= :awaiting-peers (ok-variant r)))
      (is (= #{:a :b} (:deps (:ok r))))))

  (testing "peer-result with remaining deps stays in :awaiting-peers"
    (let [s0 (s/agent-state :awaiting-peers {:deps #{:a :b}})
          r  (s/transition s0 (s/event :event/peer-result {:peer :a :result :x}))]
      (is (= :awaiting-peers (ok-variant r)))
      (is (= #{:b} (:deps (:ok r))))))

  (testing "peer-result with no remaining deps transitions to :merging"
    (let [s0 (s/agent-state :awaiting-peers {:deps #{:a}})
          r  (s/transition s0 (s/event :event/peer-result {:peer :a :result :x}))]
      (is (= :merging (ok-variant r)))
      (is (= #{:a} (:children (:ok r))))))

  (testing "abort/fatal/constraint/max-turns terminate from :awaiting-peers"
    (let [s0 (s/agent-state :awaiting-peers {:deps #{:a}})]
      (is (= :done  (ok-variant (s/transition s0 (s/event :event/abort)))))
      (is (= :error (ok-variant (s/transition s0 (s/event :event/fatal {:err {}})))))
      (is (= :done  (ok-variant (s/transition s0 (s/event :event/constraint-hit {:constraint :budget})))))
      (is (= :done  (ok-variant (s/transition s0 (s/event :event/max-turns))))))))

(deftest legal-transitions-from-merging
  (let [s0 (s/agent-state :merging {:children #{:a}})]
    (is (= :merging (ok-variant (s/transition s0 (s/event :event/peer-result {:peer :b :result :y})))))
    (is (= :done    (ok-variant (s/transition s0 (s/event :event/text-response)))))
    (is (= :done    (ok-variant (s/transition s0 (s/event :event/abort)))))
    (is (= :error   (ok-variant (s/transition s0 (s/event :event/fatal {:err {}})))))))

;; =============================================================================
;; Illegal transitions — at least 4 required by spec; we cover 8
;; =============================================================================

(deftest illegal-transitions-return-err
  (testing "idle + tool-response -> err"
    (is (= :illegal-transition
           (err-cat (s/transition (s/agent-state :idle)
                                  (s/event :event/tool-response {:tool-calls []}))))))
  (testing "idle + text-response -> err"
    (is (= :illegal-transition
           (err-cat (s/transition (s/agent-state :idle)
                                  (s/event :event/text-response))))))
  (testing "spawning + peer-arrived -> err"
    (is (= :illegal-transition
           (err-cat (s/transition (s/agent-state :spawning {:parent :p})
                                  (s/event :event/peer-arrived {:peer :x}))))))
  (testing "executing + peer-result -> err"
    (is (= :illegal-transition
           (err-cat (s/transition (s/agent-state :executing {:turn 1 :strategy :default})
                                  (s/event :event/peer-result {:peer :a :result :r}))))))
  (testing "awaiting-peers + turn-started -> err"
    (is (= :illegal-transition
           (err-cat (s/transition (s/agent-state :awaiting-peers {:deps #{:a}})
                                  (s/event :event/turn-started {:turn 2}))))))
  (testing "merging + peer-arrived -> err"
    (is (= :illegal-transition
           (err-cat (s/transition (s/agent-state :merging {:children #{:a}})
                                  (s/event :event/peer-arrived {:peer :b}))))))
  (testing "merging + tool-response -> err"
    (is (= :illegal-transition
           (err-cat (s/transition (s/agent-state :merging {:children #{:a}})
                                  (s/event :event/tool-response {:tool-calls []}))))))
  (testing "awaiting-peers + text-response -> err"
    (is (= :illegal-transition
           (err-cat (s/transition (s/agent-state :awaiting-peers {:deps #{:a}})
                                  (s/event :event/text-response)))))))

;; =============================================================================
;; Terminal: :done is a black hole
;; =============================================================================

(deftest done-is-terminal
  (testing ":done rejects every event variant"
    (let [done (s/agent-state :done {:exit-code :completed :result nil})
          events [(s/event :event/turn-started {:turn 1})
                  (s/event :event/tool-response {:tool-calls []})
                  (s/event :event/text-response)
                  (s/event :event/peer-arrived {:peer :x})
                  (s/event :event/peer-result {:peer :x :result nil})
                  (s/event :event/max-turns)
                  (s/event :event/constraint-hit {:constraint :budget})
                  (s/event :event/abort)
                  (s/event :event/fatal {:err {}})]]
      (doseq [e events]
        (let [res (s/transition done e)]
          (is (r/err? res)
              (str "done should not transition on " (adt/adt-variant e)))
          (is (= :illegal-transition (:error res))))))))

(deftest error-is-terminal
  (testing ":error rejects every event variant"
    (let [err (s/agent-state :error {:err {:why :x}})
          events [(s/event :event/turn-started {:turn 1})
                  (s/event :event/tool-response {:tool-calls []})
                  (s/event :event/text-response)
                  (s/event :event/peer-arrived {:peer :x})
                  (s/event :event/peer-result {:peer :x :result nil})
                  (s/event :event/max-turns)
                  (s/event :event/constraint-hit {:constraint :budget})
                  (s/event :event/abort)
                  (s/event :event/fatal {:err {}})]]
      (doseq [e events]
        (is (r/err? (s/transition err e)))))))

(deftest terminal-pred
  (is (s/terminal? (s/agent-state :done {:exit-code :completed :result nil})))
  (is (s/terminal? (s/agent-state :error {:err {}})))
  (is (not (s/terminal? (s/agent-state :idle))))
  (is (not (s/terminal? (s/agent-state :executing {:turn 1 :strategy :default})))))
