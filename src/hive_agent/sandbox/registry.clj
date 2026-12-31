(ns hive-agent.sandbox.registry
  "Open sandbox backend registry and run-scoped lifecycle ownership."
  (:require [hive-agent.sandbox.bwrap :as bwrap]
            [hive-agent.sandbox.k8s :as k8s]
            [hive-agent.sandbox.port :as port]
            [taoensso.timbre :as log]))

(defrecord RefusedSandbox [id]
  port/ISandbox
  (available? [_] false)
  (exec! [_ _ _]
    {:exit       126
     :output     (str "refused: sandbox backend " id " is unavailable")
     :timed-out? false}))

(defonce ^:private constructors
  (atom {:bwrap (fn [_policy _opts] (bwrap/sandbox))
         :k8s   (fn [policy opts] (k8s/sandbox policy opts))}))
(defonce ^:private run-backends (atom {}))

(defn register-backend!
  "Register ID's (fn [resolved-policy spawn-opts] ISandbox) constructor."
  [id constructor]
  (when-not (and (keyword? id) (ifn? constructor))
    (throw (ex-info "Sandbox backend requires a keyword id and constructor" {:id id})))
  (swap! constructors assoc id constructor)
  id)

(defn unregister-backend!
  "Remove ID's constructor; existing run instances remain owned until exit."
  [id]
  (swap! constructors dissoc id)
  id)

(defn backends
  "Registered backend identifiers."
  []
  (set (keys @constructors)))

(defn resolve-backend
  "Construct POLICY's backend, or an unavailable sandbox that refuses calls.
   Constructor failures never fall back to bwrap or to host execution."
  ([policy] (resolve-backend policy nil))
  ([policy opts]
   (let [id (or (:sandbox/backend policy) :bwrap)]
     (if-let [constructor (get @constructors id)]
       (try
         (let [runner (constructor policy opts)]
           (if (satisfies? port/ISandbox runner)
             runner
             (->RefusedSandbox id)))
         (catch Throwable t
           (log/warn "[sandbox] backend constructor failed; refusing"
                     {:backend id :class (.getName (class t)) :message (ex-message t)})
           (->RefusedSandbox id)))
       (->RefusedSandbox id)))))

(defn own-run!
  "Associate RUN-ID with its lifecycle-capable sandbox for exit cleanup.
   Returns the runner RUN-ID owns afterwards: an earlier owner wins, and a
   losing RUNNER is closed so it never leaks."
  [run-id runner]
  (if (and run-id (satisfies? port/ISandboxLifecycle runner))
    (let [[before _] (swap-vals! run-backends
                                 (fn [m] (if (contains? m run-id) m (assoc m run-id runner))))]
      (if-let [owner (get before run-id)]
        (do (when-not (identical? owner runner) (port/close! runner))
            owner)
        runner))
    runner))

(defn run-backend
  "The runner for RUN-ID under POLICY. A lifecycle backend the run already
   owns is reused, so a context rebuilt every turn keeps one sandbox per run;
   otherwise the backend is resolved and, when it has a lifecycle, owned.
   Without RUN-ID nothing is owned and every call resolves afresh."
  [run-id policy opts]
  (or (when run-id (get @run-backends run-id))
      (own-run! run-id (resolve-backend policy opts))))

(defn close-run!
  "Close the run's backend once, if it has an optional lifecycle."
  [run-id]
  (let [[before _] (swap-vals! run-backends dissoc run-id)]
    (when-let [runner (get before run-id)]
      (port/close! runner))))