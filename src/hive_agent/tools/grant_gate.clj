;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.tools.grant-gate
  "Capability-grant gate for a ling's tool calls, beside the guard gate.

   The in-process ling loop runs tools through `hive-agent.tools.bridge`,
   never through the host's route middleware or `agent.executor`, so the
   host's dispatch gate does not see these calls. Every call, native (bash,
   file_write, ...) or delegated, is judged here first.

   Identity: the ling's own agent id from the ToolContext, bound by the loop
   that runs it. Tool arguments (a model-written `agent_id`) are never read.

   Decision: the host's `hive-mcp.agent.grant/call-refusal` over the live
   registry, resolved late (hive-agent does not require hive-mcp). The
   refusal text is the host's own, so it is the dispatch gate's text: it
   names the missing capability and the `hivemind ask` path, and leaves
   hivemind ask/messages/respond permitted.

     check -> nil        the call may run
           -> string     refuse; the string is the refusal

   Off-host (no `hive-mcp.agent.grant`) there is no registry, so no grant is
   recorded anywhere and nothing is refused. A seam that throws refuses: a
   gate that cannot decide must not turn a fault into a privilege."
  (:require [taoensso.timbre :as log]))

(def host-syms
  "The host fns the decision is made from."
  {:call-refusal 'hive-mcp.agent.grant/call-refusal
   :domain       'hive-mcp.agent.grant/domain
   :get-slave    'hive-mcp.agent.grant/registry-get-slave})

(defn- soft-resolve [sym]
  (try (requiring-resolve sym) (catch Throwable _ nil)))

(defn host-refusal-fn
  "`(fn [agent-id tool command] -> nil | refusal)` over the host's grant
   wiring, or nil when the host does not provide it. `resolve` maps a
   symbol to its var or fn (default: soft `requiring-resolve`). The domain
   is read per call, so an addon loaded later is seen.

   The caller is a ling this runtime runs, and the host is told so: a ling with
   no registry row is refused, where an unknown outside client would pass. A
   host whose check cannot be told is asked without it."
  ([] (host-refusal-fn soft-resolve))
  ([resolve]
   (let [{:keys [call-refusal domain get-slave]} (update-vals host-syms resolve)
         takes-ling? (some #(= 6 (count %)) (:arglists (meta call-refusal)))]
     (when (and call-refusal domain get-slave)
       (fn [agent-id tool command]
         (if takes-ling?
           (call-refusal (domain) get-slave agent-id tool command true)
           (call-refusal (domain) get-slave agent-id tool command)))))))

(defn command-of
  "The subcommand of a consolidated tool call (`memory` + `add`), or nil.
   Only meaningful for delegated tools: a native tool's `command` argument
   (bash) is a shell line, not a subcommand."
  [args]
  (when (map? args)
    (let [c (or (get args :command) (get args "command"))]
      (when (or (string? c) (keyword? c)) c))))

(defn- policy-refusal
  "The role tool-policy refusal for `tool` / `capability`, or nil when ctx's
   :allowed-tools and :disallowed-tools admit the call (exclusions win). Pure:
   an absent :allowed-tools admits; a present one must match."
  [ctx tool capability]
  (let [allowed    (:allowed-tools ctx)
        disallowed (:disallowed-tools ctx)
        matches?   (fn [entries]
                     (or (some #{tool} entries)
                         (and capability (some #{capability} entries))))]
    (when (or (matches? disallowed)
              (and (some? allowed) (not (matches? allowed))))
      (str "REFUSED by role tool policy - " tool
           ": missing capability or explicitly disallowed."))))

(defn- host-refusal
  "The host grant seam's refusal for one call, or nil when it allows it. A
   seam that throws refuses: a gate that cannot decide must not turn a fault
   into a privilege."
  [refuse agent-id tool-name command]
  (when refuse
    (try
      (refuse agent-id tool-name command)
      (catch Throwable t
        (log/error t "[grant-gate] seam threw; call refused" {:tool tool-name :agent-id agent-id})
        (str "REFUSED by grant - " tool-name ": the grant check failed ("
             (.getMessage t) "), so the call fails closed. Ask your parent with "
             "`hivemind ask` if you need it.")))))

(defn check
  "nil when ctx's ling may call `tool-name`/`command`, else the refusal text.
   `refuse` defaults to the host seam; a ctx without an agent id is not a
   ling and is not judged here. A spawn's :allowed-tools / :disallowed-tools
   policy is enforced independently of the host grant, with exclusions winning."
  ([ctx tool-name command] (check (host-refusal-fn) ctx tool-name command))
  ([refuse ctx tool-name command]
   (when-let [agent-id (some-> (:agent-id ctx) str not-empty)]
     (let [tool       (str tool-name)
           capability (when command (str tool ":" (name command)))]
       (or (policy-refusal ctx tool capability)
           (host-refusal refuse agent-id tool-name command))))))
