;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.tools.unknown-tool
  "The answer a ling gets when the host refuses a delegated call as an
   unknown tool.

   A name the delegation registry does not hold may still be reachable as a
   SUBDOMAIN of a root tool: `carto` is contributed to `code`, so
   `code` with command=\"carto <verb>\" reaches it whether or not the
   standalone `carto` root is registered. A hot reload of hive.carto once
   left a running ling with \"Unknown tool: carto\" and nothing else, and the
   ling blocked. The error now names
   the route."
  (:require [malli.core :as m]))

(defn routed-unknown-tool
  "ERROR, extended with the route that still reaches TOOL-NAME when ERROR is
   the host's unknown-tool refusal and some root tool routes TOOL-NAME as a
   subdomain (a command key of CONTRIBUTIONS, {root {command spec}}). Any
   other error comes back unchanged. Pure."
  [tool-name error contributions]
  (let [root (when (= error (str "Unknown tool: " tool-name))
               (some (fn [[root cmds]]
                       (when (and (map? cmds)
                                  (some #(= (str tool-name) (name %)) (keys cmds)))
                         root))
                     (sort-by (comp str key) contributions)))]
    (if root
      (str error ". `" tool-name "` is a subdomain of the `" root "` tool: call "
           root " with command=\"" tool-name " <verb>\" (command=\"" tool-name
           " help\" lists the verbs).")
      error)))

(defn host-contributions
  "The host's live command contributions, {root {command spec}}. Resolved
   late, so hive-agent loads with no hive-mcp on the classpath; {} off-host or
   on any failure, because a hint is optional and must never replace the
   error it decorates."
  []
  (try (or (when-let [f (requiring-resolve 'hive-mcp.extensions.registry/all-contributions)]
             (f))
           {})
       (catch Throwable _hint-is-optional {})))

(defn with-route
  "ERROR for a refused delegated call to TOOL-NAME, with the subdomain route
   named when there is one (`routed-unknown-tool` over the live
   contributions)."
  [tool-name error]
  (if (= error (str "Unknown tool: " tool-name))
    (routed-unknown-tool tool-name error (host-contributions))
    error))

(m/=> routed-unknown-tool [:=> [:cat :any :any [:maybe :map]] :any])
(m/=> with-route [:=> [:cat :any :any] :any])
