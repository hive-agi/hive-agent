(ns hive-agent.runtime.process
  "Process launch and lifetime ports shared by native subscription adapters."
  (:require [hive-agent.runtime.rpc :as rpc]))

(defprotocol IProcessLauncher
  (launch-process! [this plan] "Launch the operator-validated argv/environment plan."))

(defrecord JdkProcessLauncher []
  IProcessLauncher
  (launch-process! [_ {:keys [argv environment-keys directory]}]
    (let [builder (ProcessBuilder. ^java.util.List argv)
          environment (.environment builder)
          inherited (select-keys (into {} environment) environment-keys)]
      (.clear environment)
      (.putAll environment inherited)
      (when directory (.directory builder (java.io.File. ^String directory)))
      (.start builder))))

(defn connect-owned!
  "Keep the launch thread alive until process exit, including Linux PDEATHSIG.
   A startup timeout cancels its owner; no provider request has been sent yet."
  ([launcher plan callbacks]
   (connect-owned! launcher plan callbacks rpc/connect-process!))
  ([launcher plan callbacks connect-client!]
  (let [started (promise)
        owner (Thread.
                (fn []
                  (try
                    (let [process (launch-process! launcher plan)]
                      (try
                        (let [client (connect-client! process callbacks)]
                          (deliver started {:client client})
                          ;; EOF owns response draining. Process exit alone must
                          ;; not cancel the reader before its last buffered frame.
                          (.waitFor ^Process process))
                        (finally (.destroyForcibly ^Process process))))
                    (catch Exception _
                      (deliver started {:error :runtime/launch-failed}))))
                "hive-subscription-owner")]
    (.setDaemon owner true)
    (.start owner)
    (let [outcome (deref started 10000 {:error :runtime/launch-timeout})]
      (if-let [client (:client outcome)]
        client
        (do (.interrupt owner)
            (throw (ex-info "Native runtime launch did not complete." outcome))))))))
