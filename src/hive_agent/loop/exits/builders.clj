(ns hive-agent.loop.exits.builders
  "LoopOutcome + log-message builders for terminal loop exits.

   Each builder returns [outcome log-msg] so the loop can do:
     (exit! (exits/<terminal> ...))

   Centralizes outcome construction so loop.core stays focused on
   FSM dispatch instead of carrying the outcome shapes inline."
  (:require [clojure.string :as str]
            [hive-agent.loop.outcomes :as outcomes]
            [malli.core :as m]
            [hive-agent.loop.time-budget :as tb]))

(defn- max-turns-warning [content max-turns]
  (str (or content "")
       "\n\n[WARNING: Max turns (" max-turns ") exceeded]"))

(defn unsupported-state
  "Build outcome/log pair for FSM states unsupported by linear run-agent."
  [state-name agent-id turn total-tool-calls kg-path]
  [(outcomes/loop-outcome
    :outcome/error
    {:result          (format "Strategy stepped into %s (unsupported in run-agent)"
                              state-name)
     :turns           (int turn)
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path})
   (format "[loop] Agent %s unsupported state %s at turn %d"
           agent-id state-name turn)])

(defn aborted
  "Abort detected at top of loop (volatile flag set externally)."
  [agent-id turn total-tool-calls kg-path]
  [(outcomes/loop-outcome
    :outcome/aborted
    {:turns           (int (dec turn))
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path})
   (format "[loop] Agent %s aborted at turn %d" agent-id turn)])

(defn constraint-max-turns
  "Constraint check returned :constraint/max-turns."
  [agent-id turn total-tool-calls kg-path constraint]
  [(outcomes/loop-outcome
    :outcome/constraint-hit
    {:constraint      :max-turns
     :turns           (int (dec turn))
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path
     :detail          {:max-turns-limit (:limit constraint)
                       :turn-at-hit     (:turn constraint)}})
   (format "[loop] Agent %s constraint hit: max-turns at turn %d" agent-id turn)])

(defn constraint-budget
  "Constraint check returned :constraint/budget-exceeded."
  [agent-id turn total-tool-calls kg-path constraint]
  [(outcomes/loop-outcome
    :outcome/constraint-hit
    {:constraint      :budget-exceeded
     :turns           (int (dec turn))
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path
     :detail          {:cost-at-hit  (:cost-usd constraint)
                       :budget-limit (:limit constraint)}})
   (format "[loop] Agent %s constraint hit: budget-exceeded at turn %d" agent-id turn)])

(defn max-turns-exceeded
  "Loop iterations exceeded :max-turns (cond fall-through, no LLM call this turn)."
  [agent-id turn total-tool-calls kg-path max-turns last-content]
  [(outcomes/loop-outcome
    :outcome/max-turns
    {:result          (max-turns-warning last-content max-turns)
     :turns           (int (dec turn))
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path})
   (format "[loop] Max turns (%d) exceeded for agent %s" max-turns agent-id)])

(defn time-budget
  "The run's clock ran out at `ms` granted, and `content` is the report its last
   call, turn `turn`, answered with."
  [agent-id turn total-tool-calls {:keys [kg-path content ms]}]
  [(outcomes/loop-outcome
    :outcome/time-budget
    {:result          (tb/result-text content ms)
     :turns           (int turn)
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path})
   (format "[loop] Time budget (%s ms) exhausted for agent %s at turn %d" ms agent-id turn)])

(defn illegal-transition
  "Strategy returned an event the FSM rejects. Defensive — unreachable under :default."
  [agent-id turn total-tool-calls kg-path err]
  [(outcomes/loop-outcome
    :outcome/error
    {:result          (str "Illegal strategy transition: " (pr-str err))
     :turns           (int turn)
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path})
   (format "[loop] Agent %s illegal transition at turn %d" agent-id turn)])

(defn completed
  "FSM reached :done :completed."
  [agent-id turn total-tool-calls kg-path content]
  [(outcomes/loop-outcome
    :outcome/completed
    {:result          (or content "")
     :turns           (int turn)
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path})
   (format "[loop] Agent %s completed in %d turns, %d tool calls"
           agent-id turn total-tool-calls)])

(defn aborted-via-strategy
  "FSM reached :done :aborted (strategy-driven abort)."
  [agent-id turn total-tool-calls kg-path]
  [(outcomes/loop-outcome
    :outcome/aborted
    {:turns           (int turn)
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path})
   (format "[loop] Agent %s aborted via strategy at turn %d" agent-id turn)])

(defn max-turns-via-strategy
  "FSM reached :done :max-turns (strategy-driven max-turns exit)."
  [agent-id turn total-tool-calls kg-path max-turns content]
  [(outcomes/loop-outcome
    :outcome/max-turns
    {:result          (max-turns-warning content max-turns)
     :turns           (int turn)
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path})
   (format "[loop] Agent %s max-turns via strategy at turn %d" agent-id turn)])

(defn constraint-hit-via-strategy
  "FSM reached :done :constraint-hit (strategy-driven constraint exit)."
  [agent-id turn total-tool-calls kg-path next-state]
  [(outcomes/loop-outcome
    :outcome/constraint-hit
    {:constraint      (or (get-in next-state [:result :constraint]) :unknown)
     :turns           (int turn)
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path
     :detail          {}})
   (format "[loop] Agent %s constraint-hit via strategy at turn %d" agent-id turn)])

(defn repeat-break
  "Configured identical-failure streak reached its threshold."
  [agent-id turn total-tool-calls tool-calls kg-path tool-results]
  [(outcomes/loop-outcome
    :outcome/repeat-break
    {:result          (or (:content (last tool-results)) "Task completed.")
     :turns           (int turn)
     :tool-calls-made (int (+ total-tool-calls (count tool-calls)))
     :kg-path         kg-path})
   (format "[loop] Agent %s repeat-break at turn %d" agent-id turn)])

(defn executing-fallthrough
  "FSM held :executing on a text response — escape hatch for non-default strategies."
  [agent-id turn total-tool-calls kg-path content]
  [(outcomes/loop-outcome
    :outcome/completed
    {:result          (or content "")
     :turns           (int turn)
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path})
   (format "[loop] Agent %s completed (executing-fallthrough) in %d turns"
           agent-id turn)])

(defn error
  "FSM reached :error state."
  [agent-id turn total-tool-calls kg-path content]
  [(outcomes/loop-outcome
    :outcome/error
    {:result          (str content)
     :turns           (int turn)
     :tool-calls-made (int total-tool-calls)
     :kg-path         kg-path})
   (format "[loop] Agent %s error at turn %d" agent-id turn)])

;; =============================================================================
;; Contracts (the facade hive-agent.loop.exits registers the same ones)
;; =============================================================================

(def Count
  "A turn or tool-call count as the loop carries it."
  [:int {:min 0 :max 100000}])

(def KgPath [:maybe :string])

(def LogLine
  "Every builder's log message starts with the loop's tag."
  [:and {:gen/schema :string :gen/fmap #(str "[loop] " %)}
   :string [:fn #(str/starts-with? % "[loop] ")]])

(defn- outcome
  "The LoopOutcome value of `variant`, with its variant-specific `entries`."
  [variant & entries]
  (into [:map
         [:adt/type [:= :LoopOutcome]]
         [:adt/variant [:= variant]]
         [:turns :int]
         [:tool-calls-made :int]
         [:kg-path KgPath]]
        entries))

(defn- exit [variant & entries]
  [:tuple (apply outcome variant entries) LogLine])

(def ^:private Result [:result :string])

(def contracts
  "Function schema of every builder, keyed by its name."
  {'unsupported-state
   [:=> [:cat :any :string Count Count KgPath] (exit :outcome/error Result)]
   'aborted
   [:=> [:cat :string Count Count KgPath] (exit :outcome/aborted)]
   'constraint-max-turns
   [:=> [:cat :string Count Count KgPath [:maybe [:map [:limit {:optional true} :any] [:turn {:optional true} :any]]]]
    (exit :outcome/constraint-hit [:constraint [:= :max-turns]] [:detail :map])]
   'constraint-budget
   [:=> [:cat :string Count Count KgPath [:maybe [:map [:limit {:optional true} :any] [:cost-usd {:optional true} :any]]]]
    (exit :outcome/constraint-hit [:constraint [:= :budget-exceeded]] [:detail :map])]
   'max-turns-exceeded
   [:=> [:cat :string Count Count KgPath Count [:maybe :string]] (exit :outcome/max-turns Result)]
   'time-budget
   [:=> [:cat :string Count Count
         [:map [:kg-path KgPath] [:content [:maybe :string]] [:ms [:maybe :int]]]]
    (exit :outcome/time-budget Result)]
   'illegal-transition
   [:=> [:cat :string Count Count KgPath :any] (exit :outcome/error Result)]
   'completed
   [:=> [:cat :string Count Count KgPath [:maybe :string]] (exit :outcome/completed Result)]
   'aborted-via-strategy
   [:=> [:cat :string Count Count KgPath] (exit :outcome/aborted)]
   'max-turns-via-strategy
   [:=> [:cat :string Count Count KgPath Count [:maybe :string]] (exit :outcome/max-turns Result)]
   'constraint-hit-via-strategy
   [:=> [:cat :string Count Count KgPath [:maybe [:map [:result {:optional true} [:maybe [:map [:constraint {:optional true} :keyword]]]]]]]
    (exit :outcome/constraint-hit [:constraint :keyword] [:detail [:map-of {:max 0} :any :any]])]
   'repeat-break
   [:=> [:cat :string Count Count [:maybe [:sequential :any]] KgPath
         [:maybe [:sequential [:map [:content {:optional true} [:maybe :string]]]]]]
    (exit :outcome/repeat-break Result)]
   'executing-fallthrough
   [:=> [:cat :string Count Count KgPath [:maybe :string]] (exit :outcome/completed Result)]
   'error
   [:=> [:cat :string Count Count KgPath :any] (exit :outcome/error Result)]})

(m/=> unsupported-state (get contracts 'unsupported-state))
(m/=> aborted (get contracts 'aborted))
(m/=> constraint-max-turns (get contracts 'constraint-max-turns))
(m/=> constraint-budget (get contracts 'constraint-budget))
(m/=> max-turns-exceeded (get contracts 'max-turns-exceeded))
(m/=> time-budget (get contracts 'time-budget))
(m/=> illegal-transition (get contracts 'illegal-transition))
(m/=> completed (get contracts 'completed))
(m/=> aborted-via-strategy (get contracts 'aborted-via-strategy))
(m/=> max-turns-via-strategy (get contracts 'max-turns-via-strategy))
(m/=> constraint-hit-via-strategy (get contracts 'constraint-hit-via-strategy))
(m/=> repeat-break (get contracts 'repeat-break))
(m/=> executing-fallthrough (get contracts 'executing-fallthrough))
(m/=> error (get contracts 'error))
