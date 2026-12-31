(ns hive-agent.sandbox.port
  "The seam a sandboxed tool call crosses. The bridge depends on this
   protocol only; `hive-agent.sandbox.bwrap` is the OS adapter, tests inject a
   recording stub, and a later backend (a WASI runtime, a dvergr jail) is one
   more implementation rather than an edit to the bridge.")

(defprotocol ISandbox
  (available? [this]
    "True when this sandbox can actually confine a process on this host. A
     caller that gets false must refuse the tool call, never run it unconfined.")
  (exec! [this policy request]
    "Run REQUEST {:argv [..] :cwd abs :env {} :timeout-ms n} inside POLICY.
     Returns {:exit int :output string :timed-out? bool}."))

(defprotocol ISandboxLifecycle
  (close! [this]
    "Release any long-lived sandbox resources when the run ends."))
