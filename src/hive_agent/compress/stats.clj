(ns hive-agent.compress.stats
  "Per-agent counters of what context compression actually did, so a bench
   can report it as a metric instead of grepping logs.

   Why it exists (measured 2026-10-07): a :mask arm fired once in twenty luna
   runs, and that was visible only in a `[loop] ... mask:` stdout line. A
   strategy whose trigger never fires measures the control, so the firing
   count has to sit next to the pass rate it qualifies.

   Cleared with the agent's observations (hive-agent.compress.observations/
   clear!), which a run's exit calls."
  (:require [hive-agent.compress.schema :as schema]
            [malli.core :as m]))

(def empty-stats {:mask-firings 0 :mask-evicted 0 :mask-reclaimed-tokens 0})

(defn add-mask
  "`stats` after one mask pass that evicted `masked` results, taking the
   request from `before` to `after` tokens. A pass that evicted nothing is not
   a firing."
  [stats {:keys [masked before after]}]
  (let [stats (or stats empty-stats)]
    (if (pos? (long (or masked 0)))
      (-> stats
          (update :mask-firings inc)
          (update :mask-evicted + masked)
          (update :mask-reclaimed-tokens + (max 0 (- (long before) (long after)))))
      stats)))

(defonce ^:private registry (atom {}))

(defn record-mask!
  "Count one mask pass for `agent-id`."
  [agent-id result]
  (when agent-id
    (swap! registry update agent-id add-mask result)))

(defn of
  "The counters for `agent-id`, zeros when nothing was recorded."
  [agent-id]
  (get @registry agent-id empty-stats))

(defn clear!
  "Drop the counters for `agent-id`."
  [agent-id]
  (swap! registry dissoc agent-id))

(m/=> add-mask [:=> [:cat [:maybe [:map
                                  [:mask-firings {:optional true} schema/Tokens]
                                  [:mask-evicted {:optional true} schema/Tokens]
                                  [:mask-reclaimed-tokens {:optional true} schema/Tokens]]]
                   schema/MaskPass]
                schema/Stats])

(m/=> record-mask! [:=> [:cat :any schema/MaskPass] :any])

(m/=> of [:=> [:cat :any] schema/Stats])

(m/=> clear! [:=> [:cat :any] :any])
