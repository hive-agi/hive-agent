(ns hive-agent.web.event-emitter
  "Bridge: basic-tools-mcp.web.search/IWebSearchEmitter → hive.events bus.

   When installed, web search hits stream as `:web-search/result` events
   and the final summary fires `:web-search/done`. Downstream subscribers
   (UI streams, NATS bridges, transcript channels) react via standard
   re-frame-style handlers.

   Wire at boot or via REPL:
     (require 'hive-agent.web.event-emitter)
     (hive-agent.web.event-emitter/install!)"
  (:require [basic-tools-mcp.web.api :as web-api]
            [basic-tools-mcp.web.search :as web-search]
            [hive.events :as ev]))

;; dispatch-multi (multimethod-based) is the routing path — works without
;; app-db init. Use ev/register-handler! to subscribe.
(defrecord EventBusEmitter []
  web-search/IWebSearchEmitter
  (-emitter-id  [_]      :hive-events)
  (-emit-result! [_ hit] (ev/dispatch-multi [:web-search/result hit]))
  (-emit-done!   [_ s]   (ev/dispatch-multi [:web-search/done   s])))

(defn make-emitter [] (->EventBusEmitter))

(defn install!
  "Install the EventBusEmitter as the process-wide default web search emitter.
   Returns the PRIOR default emitter so the caller (HiveAgentAddon.initialize!)
   can restore it on teardown."
  []
  (let [prior (web-api/default-emitter)]
    (web-api/set-default-emitter! (make-emitter))
    prior))

(defn uninstall!
  "Restore a previously-captured default web search emitter (from install!).
   No-op when prior is nil."
  [prior]
  (when prior
    (web-api/set-default-emitter! prior)))
