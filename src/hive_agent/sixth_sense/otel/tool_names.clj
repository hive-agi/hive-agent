;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.otel.tool-names
  "The bounded gen_ai.tool.name of Tool Flow metrics.

   The tool name a tool call carries is the one the MODEL chose: an OPEN
   vocabulary. A hallucinated or injected name (\"memory add sk-live-...\")
   would mint a metric series per name and export whatever text it holds.
   So a name is exported only when it is a REGISTERED tool name (what
   hive-agent.tools.bridge/available-tools answers: the native handlers plus
   the host catalog, i.e. what the bridge can dispatch), and as `other-tool`
   (semconv's _OTHER) otherwise.

   Stratification (CPPB):
     L1 pure      : other-tool, bounded-name
     L2 boundary  : registered-names (a TTL-cached read of the registry)"
  (:require [malli.core :as m]))

(def other-tool
  "gen_ai.tool.name of a call whose name is not a registered tool."
  "_OTHER")

(defn bounded-name
  "TOOL itself when TOOL-NAME? (a predicate over the registered tool names)
   admits it, else `other-tool`. No predicate admits nothing (fail closed).
   PURE given a pure predicate."
  [tool tool-name?]
  (if (and (string? tool) (ifn? tool-name?) (boolean (tool-name? tool)))
    tool
    other-tool))

(m/=> bounded-name [:=> [:cat :any :any] :string])

(def default-ttl-ms
  "How long one read of the tool registry answers before it is read again."
  30000)

(defn- bridge-names
  "The names the tool bridge can dispatch, or #{} when it cannot be read
   (every tool name is then exported as _OTHER: fail closed)."
  []
  (try (set ((requiring-resolve 'hive-agent.tools.bridge/available-tools)))
       (catch Throwable _unreadable-registry-fails-closed #{})))

(defn registered-names
  "A 0-arity fn answering the registered tool names as a set, from SOURCE
   (default: the tool bridge's available-tools). It NEVER reads SOURCE on
   the calling thread: the first read starts at creation on one daemon
   thread, a set older than :ttl-ms (default `default-ttl-ms`) is re-read
   the same way, and a call answers the set it holds (#{} until the first
   read lands, so a name is _OTHER, never leaked, meanwhile). Never throws:
   a source that throws keeps the last good set."
  ([] (registered-names {}))
  ([{:keys [source ttl-ms now-ms] :or {source bridge-names ttl-ms default-ttl-ms
                                      now-ms #(System/currentTimeMillis)}}]
   (let [cache (atom nil)
         in-flight (atom false)
         read! (fn []
                 (let [fresh (try (set (source)) (catch Throwable _source-failed-keep-last-set nil))]
                   (swap! cache (fn [c] {:at (now-ms) :names (or fresh (:names c) #{})}))))
         refresh! (fn []
                    (when (compare-and-set! in-flight false true)
                      (doto (Thread. ^Runnable (fn [] (try (read!) (finally (reset! in-flight false))))
                                     "hive-agent-otel-tool-names")
                        (.setDaemon true)
                        (.start))))]
     (refresh!)
     (fn []
       (let [{:keys [at names]} @cache]
         (when (or (nil? at) (>= (- (now-ms) at) ttl-ms)) (refresh!))
         (or names #{}))))))

(m/=> registered-names [:function [:=> [:cat] fn?] [:=> [:cat :map] fn?]])
