(ns hive-agent.loop.result-snapshot
  "Read-only view of a loop's recorded terminal result. Unlike collect-response!,
   this port must not take from a channel or modify the loop's state.")

(defprotocol IResultSnapshot
  (last-result [loop] "Read the recorded terminal result without consuming it."))
