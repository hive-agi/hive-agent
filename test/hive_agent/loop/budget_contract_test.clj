(ns hive-agent.loop.budget-contract-test
  "Trifectas from the registered contracts of hive-agent.loop.budget, and its
   coverage gate. The lease arithmetic is what keeps a ling from running past
   its hard cap, so each facet pins one invariant a mutant would break."
  (:require [hive-agent.loop.budget :as budget]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

(def ^:private GenBudget
  "Leases as `initial` builds them, with some turns already used."
  [:and {:gen/schema [:tuple budget/InitialOpts [:int {:min 0 :max 300}]]
         :gen/fmap   (fn [[opts used]] (budget/mark-used (budget/initial opts) used))}
   budget/TurnBudget])

(deftrifecta-from-schema clamp-grant
  hive-agent.loop.budget/clamp-grant
  {:in          [:cat GenBudget [:int {:min -5 :max 2000}]]
   :out         budget/Turns
   :rel         (fn [[b t] added]
                  (and (<= added (max 0 t))
                       (if-let [h (budget/headroom b)] (= added (min h (max 0 t))) (= added (max 0 t)))))
   :golden-path "test/golden/loop/budget-clamp-grant.edn"
   :num-tests   200})

(deftrifecta-from-schema remaining
  hive-agent.loop.budget/remaining
  {:in          GenBudget
   :out         budget/Turns
   :rel         (fn [b r] (= r (max 0 (- (:granted b) (:used b)))))
   :golden-path "test/golden/loop/budget-remaining.edn"
   :num-tests   200})

(deftrifecta-from-schema warn-threshold
  hive-agent.loop.budget/warn-threshold
  {:in          GenBudget
   :out         [:int {:min 3}]
   :rel         (fn [b n] (and (>= n budget/min-warn-turns)
                               (>= (* 100 n) (* (:warn-pct b) (:granted b)))))
   :golden-path "test/golden/loop/budget-warn-threshold.edn"
   :num-tests   200})

(deftrifecta-from-schema continue-from
  hive-agent.loop.budget/continue-from
  {:in          [:cat GenBudget [:int {:min 0 :max 500}]]
   :out         budget/TurnBudget
   :rel         (fn [[b u] after]
                  (and (= u (:used after))
                       (= (+ (:granted b) u) (:granted after))
                       (= (some-> (:hard-cap b) (+ u)) (:hard-cap after))))
   :golden-path "test/golden/loop/budget-continue-from.edn"
   :num-tests   200})

(deftrifecta-from-schema next-model
  hive-agent.loop.budget/next-model
  {:in          [:and {:gen/schema [:tuple [:vector {:max 4} [:enum "haiku" "sonnet" "opus" "fable"]]
                                    [:maybe [:enum "haiku" "sonnet" "opus" "fable" "other"]]]
                       :gen/fmap   (fn [[ladder model]]
                                     (budget/initial {:escalation-ladder (vec (distinct ladder)) :model model}))}
                 budget/TurnBudget]
   :out         [:maybe :string]
   :rel         (fn [b nm]
                  (let [l (:escalation-ladder b) i (.indexOf ^java.util.List l (:model b))]
                    (= nm (cond (empty? l) nil (neg? i) (first l) :else (get l (inc i))))))
   :golden-path "test/golden/loop/budget-next-model.edn"
   :num-tests   200})

(deftrifecta-from-schema vitals-window
  hive-agent.loop.budget/vitals-window
  {:in          GenBudget
   :out         [:int {:min 5}]
   :rel         (fn [b w] (= w (max 5 (:initial b))))
   :golden-path "test/golden/loop/budget-vitals-window.edn"
   :num-tests   200})

(deftrifecta-from-schema lease-growth
  hive-agent.loop.budget/lease-growth
  {:in          [:cat GenBudget [:int {:min -5 :max 2000}]]
   :out         [:maybe [:map [:lease/hard-cap {:optional true} budget/Turns]
                         [:lease/max-extensions {:optional true} budget/Turns]]]
   :rel         (fn [[b _] g]
                  (and (if-let [c (:lease/hard-cap g)]
                         (and (> c (:hard-cap b))
                              (or (nil? (:ceiling b)) (<= c (:ceiling b))))
                         true)
                       (if-let [x (:lease/max-extensions g)]
                         (and (zero? (budget/extensions-left b))
                              (= x (inc (:max-extensions b))))
                         true)
                       ;; growing the lease never shrinks what it allows
                       (let [grown (budget/grow-lease b (or g {}))]
                         (and (>= (or (:hard-cap grown) Long/MAX_VALUE) (or (:hard-cap b) Long/MAX_VALUE))
                              (>= (:max-extensions grown) (:max-extensions b))))))
   :golden-path "test/golden/loop/budget-lease-growth.edn"
   :num-tests   200})

(deftest-contract-coverage budget-contract-coverage
  {:paths  ["src/hive_agent/loop/budget.cljc"]
   :exempt {}})
