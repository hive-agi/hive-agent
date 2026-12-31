(ns hive-agent.runtime.lifetime
  "Native process exit observation, independent of wire protocol.")

(defprotocol IProcessExit
  (await-exit! [this timeout-ms]
    "Return true only after native process exit; false means still live."))
