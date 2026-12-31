(ns hive-agent.loop.constraints.dispatch
  "Pre-flight gate run at the top of every loop iteration.

   Returns either an [outcome log-msg] pair (loop must exit) or nil
   (loop should continue with the normal turn body). Concentrates the
   abort-flag + ConstraintCheck dispatch so loop.core stays focused
   on the LLM/turn pipeline."
  (:require [hive-agent.loop.exits :as exits]
            [hive-agent.loop.hooks :as hooks]
            [hive-agent.loop.outcomes :as outcomes]
            [hive-dsl.adt :refer [adt-case]]))

(defn pre-flight
  "Returns [outcome log-msg] if the loop must exit, else nil to continue.

   Inputs:
     :abort-flag       — volatile boolean (may be nil)
     :constraint       — ConstraintCheck ADT value
     :agent-id :turn :total-tool-calls :kg-path"
  [{:keys [abort-flag constraint agent-id turn total-tool-calls kg-path]}]
  (cond
    (hooks/aborted? abort-flag)
    (exits/aborted agent-id turn total-tool-calls kg-path)

    :else
    (adt-case outcomes/ConstraintCheck constraint
      :constraint/max-turns
      (exits/constraint-max-turns
       agent-id turn total-tool-calls kg-path constraint)

      :constraint/budget-exceeded
      (exits/constraint-budget
       agent-id turn total-tool-calls kg-path constraint)

      :constraint/ok
      nil)))
