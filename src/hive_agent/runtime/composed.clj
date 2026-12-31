(ns hive-agent.runtime.composed
  "Compose provider-owned run controls without moving credentials or transcripts.
   The host injects an immutable adapter map when mounting its IAddon. This is
   routing, not authorization: callers must bind projects and allowed adapters
   before exposing submit to a remote client."
  (:require [hive-agent.ports.run-control :as run]
            [hive-dsl.result :as result]))

(defn capabilities
  "Report only supported run-control capabilities; never inspect adapter fields."
  [adapter]
  (cond-> #{}
    (satisfies? run/IRunContinue adapter) (conj :continue)
    (satisfies? run/IRunSubmit adapter) (conj :submit)
    (satisfies? run/IRunObserve adapter) (conj :observe)
    (satisfies? run/IRunAwait adapter) (conj :await)
    (satisfies? run/IRunCancel adapter) (conj :cancel)
    (satisfies? run/IRunCleanup adapter) (conj :cleanup)))

(defn catalog
  "Credential-free catalog of explicitly mounted provider runtimes."
  [adapters]
  (mapv (fn [[id adapter]]
          {:adapter id :capabilities (vec (sort (capabilities adapter)))})
        (sort-by key adapters)))

(defn- dispatch
  [adapters coordinate valid? capability invoke]
  (cond
    (not (valid? coordinate)) (result/err :run/invalid-coordinate)
    (not (contains? adapters (:run/adapter coordinate)))
    (result/err :run/adapter-unavailable)
    :else
    (let [adapter (get adapters (:run/adapter coordinate))]
      (if-not (contains? (capabilities adapter) capability)
        (result/err :run/capability-unavailable)
        (try
          (invoke adapter)
          (catch Exception _
            ;; Submission may already have happened. Never retry another provider.
            (result/err :run/adapter-exception {:execution :unknown})))))))

(defrecord ComposedRunControl [adapters]
  run/IRunContinue
  (continue! [_ parent spec]
    (if-not (and (run/valid-run-spec? spec) (= (:run/adapter parent) (:run/adapter spec)))
      (result/err :run/invalid-coordinate)
      (dispatch adapters parent run/valid-run-handle? :continue
                #(run/continue! % parent spec))))
  run/IRunSubmit
  (submit! [_ spec]
    (dispatch adapters spec run/valid-run-spec? :submit
              #(run/submit! % spec)))
  run/IRunObserve
  (observe-run [_ handle]
    (dispatch adapters handle run/valid-run-handle? :observe
              #(run/observe-run % handle)))
  run/IRunAwait
  (await-run [_ handle timeout-ms]
    (if-not (and (integer? timeout-ms) (<= 0 timeout-ms 600000))
      (result/err :run/invalid-timeout)
      (dispatch adapters handle run/valid-run-handle? :await
                #(run/await-run % handle timeout-ms))))
  run/IRunCancel
  (cancel! [_ handle]
    (dispatch adapters handle run/valid-run-handle? :cancel
              #(run/cancel! % handle)))
  run/IRunCleanup
  (cleanup! [_ handle]
    (dispatch adapters handle run/valid-run-handle? :cleanup
              #(run/cleanup! % handle))))

(defn compose
  "Construct a run router over explicit protocol implementations.
   No default provider, fallback, scheduler, subprocess, auth lookup, or mutation
   of an existing adapter. Adapters own flush-before-terminal conformance."
  [adapters]
  (when-not (and (map? adapters)
                 (every? keyword? (keys adapters))
                 (every? #(satisfies? run/IRunSubmit %) (vals adapters)))
    (throw (ex-info "Invalid run adapters." {:error :run/invalid-adapters})))
  (->ComposedRunControl adapters))

(defn extensions
  "IAddon contributions from explicit host-mounted runtimes.
   Function ports let consumers avoid a compile dependency on provider records."
  [ports]
  (when (contains? ports :agent/run-adapters)
    (let [adapters (:agent/run-adapters ports)
          router (compose adapters)
          reader (:agent/transcript-reader ports)]
      (when (and (contains? ports :agent/transcript-reader) (not (ifn? reader)))
        (throw (ex-info "Invalid transcript reader." {:error :run/invalid-ports})))
      (cond-> {:ag/run-control (fn [] router)
               :ag/run-catalog (fn [] (catalog adapters))
               :ag/run-continue (fn [{:keys [parent spec]}] (run/continue! router parent spec))
               :ag/run-submit (fn [spec] (run/submit! router spec))
               :ag/run-observe (fn [handle] (run/observe-run router handle))
               :ag/run-cancel (fn [handle] (run/cancel! router handle))}
        reader (assoc :ag/run-transcript reader)))))
