(ns hive-agent.loop.turn.dispatch
  "Post-LLM AgentState dispatch.

   Given the FSM-transitioned next-state and the full turn ctx, returns
   either an :exit pair or a :recur tuple. Concentrates the AgentState
   adt-case so loop.core stays focused on the outer loop driver."
  (:require [hive-agent.loop.exits :as exits]
            [hive-agent.loop.turn.tool-step :as tool-step]
            [hive-agent.state :as state]
            [hive-dsl.adt :refer [adt-case]]))

(defn- exit [outcome+log]
  {:type :exit :outcome+log outcome+log})

(defn- handle-done
  "Dispatch on (:exit-code next-state) for the :done variant."
  [{:keys [agent-id turn total-tool-calls kg-path max-turns response next-state]}]
  (case (:exit-code next-state)
    :completed
    (exit (exits/completed agent-id turn total-tool-calls kg-path
                           (:content response)))

    :aborted
    (exit (exits/aborted-via-strategy agent-id turn total-tool-calls kg-path))

    :max-turns
    (exit (exits/max-turns-via-strategy agent-id turn total-tool-calls kg-path
                                        max-turns (:content response)))

    :constraint-hit
    (exit (exits/constraint-hit-via-strategy agent-id turn total-tool-calls
                                             kg-path next-state))))

(defn- handle-executing
  "Tool-call branch — under :default this is the only :executing case."
  [{:keys [agent-id turn total-tool-calls repeat-count messages response
           cwd transcript-log sidechain
           kg-compress? store compress-opts kg-path] :as ctx}]
  (if (seq (:tool_calls response))
    (tool-step/process! ctx)
    ;; Custom strategies that keep :executing on text need an escape hatch.
    (exit (exits/executing-fallthrough
           agent-id turn total-tool-calls kg-path (:content response)))))

(defn- handle-unsupported
  "Non-default strategies may step into :idle/:spawning/etc. — out of scope
   for the linear in-process loop, surface as error."
  [state-name {:keys [agent-id turn total-tool-calls kg-path]}]
  (exit (exits/unsupported-state state-name agent-id turn total-tool-calls kg-path)))

(defn handle-state
  "Dispatch the FSM next-state.

   Returns:
     {:type :exit  :outcome+log [outcome log-msg]}
     {:type :recur :messages ... :total-tool-calls ... :repeat-count ...}"
  [{:keys [next-state agent-id turn total-tool-calls kg-path response] :as ctx}]
  (adt-case state/AgentState next-state
    :done           (handle-done ctx)
    :executing      (handle-executing ctx)
    :error          (exit (exits/error agent-id turn total-tool-calls kg-path
                                       (:content response)))
    :idle           (handle-unsupported :idle ctx)
    :spawning       (handle-unsupported :spawning ctx)
    :awaiting-peers (handle-unsupported :awaiting-peers ctx)
    :merging        (handle-unsupported :merging ctx)))
