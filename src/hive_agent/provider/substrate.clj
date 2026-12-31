;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.substrate
  "L3 Boundary: an IHeadlessBackend per substrate, and the router that picks one.

   The wave keeps its single backend seam, so substrate is internal routing and
   a member cannot tell which one served it. Both ports are injected: nothing
   here names a vendor, a CLI or an LLM provider."
  (:require [hive-spi.addon.headless :as headless]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.ref :as ref]
            [clojure.string :as str]
            [hive-agent.provider.vendors :as vendors]
            [malli.core :as m]))

(def state->slave-status
  "RunState to the :slave/status vocabulary the wave reads."
  {:queued    :working
   :running   :working
   :succeeded :done
   :failed    :error
   :cancelled :killed})

(defn- handle-or-throw [handles id]
  (or (get @handles id)
      (throw (ex-info "No run handle for session." {:id id :error :run/unknown-session}))))

(def refusal-hints
  "Run-control refusal keyword -> what the caller can do about it."
  {:run/agent-already-owned "this ling id already has a live run; kill it or spawn under another name"
   :run/stopped             "the subscription runtime is shutting down; retry after it restarts"
   :run/model-unsupported   "this subscription runtime cannot select a model; omit model"
   :run/model-is-alias      "model names a vendor, not a model id; pass a model id or omit model"
   :runtime/missing-path    "a configured workspace path no longer exists; fix or recreate it"
   :run/unsupported-spec    "the run spec was refused: check the ling id, task length, opts and limits"})

(defn refusal-message
  "The ex-message for a refused subscription VERB (e.g. :submit, :continue):
   names VERB, the ERROR keyword and, when `refusal-hints` has one, its hint."
  [verb error]
  (str "Subscription " (name verb) " refused"
       (when error (str ": " error))
       (when-let [hint (get refusal-hints error)] (str " (" hint ")"))))

(defn model-is-alias?
  "True when MODEL (trimmed, case-insensitive) names a vendor of table T (its
   name or an alias) rather than a model id. The 1-arity reads the seed table."
  ([model] (model-is-alias? vendors/seed-table model))
  ([t model]
   (and (string? model)
        (let [m (str/trim model)]
          (boolean (some #(vendors/alias? t % m) (keys t)))))))

(def ^:private transcript-page
  "Rows asked of the transcript-reader per call (the archive caps at 100)."
  100)

(defn- trailing-assistant
  "Fold ROWS onto TAIL, the assistant rows since the last non-assistant row."
  [tail rows]
  (reduce (fn [acc r] (if (= :assistant (:transcript/role r)) (conj acc r) []))
          tail rows))

(defn final-assistant-text
  "The run's final answer: its trailing assistant rows' content, concatenated
   (a CLI may stream one reply as several rows). nil when the transcript does
   not end on an assistant row."
  [rows]
  (some->> (seq (trailing-assistant [] rows))
           (map :transcript/content)
           (apply str)))

(defn run-result-text
  "Read AGENT-ID's transcript through READER, the :agent/transcript-reader port
   ({:agent-id :cursor {:turn n} :limit n} -> {:ok rows} | {:error ...}), page
   by page to its end, and return final-assistant-text. nil on any reader
   error: a missing answer is reported as no text, never as a throw."
  [reader agent-id]
  (try
    (loop [turn 0 tail []]
      (let [res (reader {:agent-id agent-id :cursor {:turn turn} :limit transcript-page})]
        (when-let [rows (:ok res)]
          (let [tail (trailing-assistant tail rows)]
            (if (< (count rows) transcript-page)
              (final-assistant-text tail)
              (recur (long (:transcript/turn (last rows))) tail))))))
    (catch Exception _unreadable-transcript-means-no-text nil)))

(defn- submit-spec
  "The RunSpec that submits OPTS' :task for CTX under ADAPTER: OPTS'
   :max-turns as the turn limit, CTX's :model, and the effort OPTS names,
   else CTX's, as a keyword. Pure."
  [ctx adapter opts]
  (let [effort (or (:effort opts) (:effort ctx))]
    (cond-> {:run/agent-id (:id ctx)
             :run/task     (:task opts)
             :run/adapter  adapter}
      (:max-turns opts) (assoc :run/limits {:max-turns (:max-turns opts)})
      (:model ctx)      (assoc-in [:run/opts :model] (:model ctx))
      effort            (assoc-in [:run/opts :effort] (keyword effort)))))

(defn- continue-spec
  "The RunSpec that continues CTX's open run with OPTS' :task under ADAPTER:
   CTX's :model and the effort OPTS names, else CTX's, as a keyword. Pure.
   The second dispatch of a task-less spawn, mirroring `submit-spec`."
  [ctx opts adapter]
  (let [effort (or (:effort opts) (:effort ctx))]
    (cond-> {:run/agent-id (:id ctx)
             :run/task     (:task opts)
             :run/adapter  adapter}
      (:model ctx) (assoc-in [:run/opts :model] (:model ctx))
      effort       (assoc-in [:run/opts :effort] (keyword effort)))))

(defn- cached-run-text!
  "Read the final transcript text at most once per observed run in the backend's status cache."
  [texts transcript-reader ctx h]
  (let [k (or (:run/id h) (:id ctx))]
    (if (contains? @texts k)
      (get @texts k)
      (let [text (run-result-text transcript-reader
                                  (or (get-in h [:run/transcript-ref :agent-id])
                                      (:id ctx)))]
        (swap! texts assoc k text)
        text))))

(defn- oauth-slave-status
  "Project an observed run into slave status, failing a successful agy run with no final answer."
  [ctx h st text]
  (let [observed-state (:run/state st)
        missing? (and (= :agy (:run/adapter h)) (= :succeeded observed-state) (str/blank? text))
        state (if missing? :failed observed-state)
        error (if missing?
                {:error/type :agy/answer-unavailable
                 :error/message "No final Antigravity answer is available for this run."}
                (:run/error st))]
    (cond-> {:slave/id     (:id ctx)
             :slave/status (get state->slave-status state)
             :run/state    state
             :run/cursor   (:run/cursor st)}
      (not (str/blank? text)) (assoc :result {:result text})
      error (assoc :run/error error))))

(defn- observe-held
  "Observe run H through RUN-CONTROL: {:ok RunStatus} when its state is one of
   `state->slave-status`, else {:error keyword} saying why it was not read. A
   port that throws is an error too."
  [run-control h]
  (let [res (try (run/observe-run run-control h)
                 (catch Exception _port-failure {:error :run/observe-exception}))
        st  (:ok res)]
    (if (contains? state->slave-status (:run/state st))
      {:ok st}
      {:error (or (:error res) :run/unreadable-status)})))

(m/=> observe-held
      [:=> [:cat :any :map]
       [:or [:map [:ok [:map [:run/state run/RunState]]]]
        [:map [:error :keyword]]]])

(defn- unobserved-status
  "The slave status of a run the backend holds under ID but could not observe
   because of ERROR. It says nothing about whether the run still goes on."
  [id error]
  {:slave/id     id
   :slave/status :unobserved
   :run/error    {:error/type    error
                  :error/message (str "The run is held, but its state could not be read: " error)}})

(m/=> unobserved-status
      [:=> [:cat :string :keyword]
       [:map
        [:slave/id :string]
        [:slave/status [:= :unobserved]]
        [:run/error [:map [:error/type :keyword] [:error/message :string]]]]])

(defn- held-status
  "The slave status of run H, held for CTX: its observed state, or
   `unobserved-status` when it could not be observed. PORTS carries the
   :run-control, the :transcript-reader (or nil) and the :texts cache."
  [{:keys [run-control transcript-reader texts]} ctx h]
  (let [{st :ok error :error} (observe-held run-control h)]
    (if error
      (unobserved-status (:id ctx) error)
      (oauth-slave-status ctx h st
                          (when (= :succeeded (:run/state st))
                            (or (:run/answer st)
                                (when transcript-reader
                                  (cached-run-text! texts transcript-reader ctx h))))))))

(m/=> held-status
      [:=> [:cat :map [:map [:id :string]] :map]
       [:map [:slave/id :string] [:slave/status :keyword]]])

(defn oauth-backend
  "IHeadlessBackend over an injected run-control port.

   ADAPTER-OF maps a spawn ctx to the adapter keyword to submit under, which is
   the flat subscription name the catalog recorded for the member's ref.

   Two call shapes reach this backend and it must serve both. A single ling
   spawns WITH its task. A wave spawns every member first and hands each its
   task on dispatch, because the key substrate it was built against creates a
   loop and feeds it separately. A RunSpec requires :run/task, so submitting at
   an empty spawn would be refused as :run/invalid-coordinate — the submit
   therefore waits for whichever call carries the task, and dispatch submits
   when no run is open yet rather than trying to continue one that never began.

   A run here never emits :headless/dispatch-completed, so its answer reaches
   a wave only through status. With :transcript-reader (the
   :agent/transcript-reader port) the status of a succeeded run carries
   :result {:result <final assistant text>}, read once per run.

   Status is nil only for an id no run is held under: hosts read nil as gone.
   For a run that is held it is `held-status`.

   A refused submit or continue throws ex-info whose message is
   `refusal-message` and whose data carries :error. A ctx :model that is a bare
   vendor alias is refused as :run/model-is-alias before the port is called."
  ([run-control adapter-of] (oauth-backend run-control adapter-of nil))
  ([run-control adapter-of {:keys [transcript-reader]}]
   (let [handles (atom {})
         texts   (atom {})]
     (letfn [(refuse! [verb id res]
               (throw (ex-info (refusal-message verb (:error res))
                               (assoc (dissoc res :ok) :id id))))
             (guard-model! [verb ctx]
               (when (model-is-alias? (:model ctx))
                 (refuse! verb (:id ctx) {:error :run/model-is-alias :model (:model ctx)})))
             (submit-run! [ctx opts]
               (guard-model! :submit ctx)
               (let [res (run/submit! run-control (submit-spec ctx (adapter-of ctx) opts))]
                 (if-let [h (:ok res)]
                   (do (swap! handles assoc (:id ctx) h) h)
                   (refuse! :submit (:id ctx) res))))]
       (reify
         headless/IHeadlessBackend
         (headless-id [_] :substrate/oauth)

         (headless-spawn! [_ ctx opts]
           (when (seq (str (:task opts)))
             (submit-run! ctx opts))
           (:id ctx))

         (headless-dispatch! [_ ctx task-opts]
           (if-let [parent (get @handles (:id ctx))]
             (let [_    (guard-model! :continue ctx)
                   spec (continue-spec ctx task-opts (:run/adapter parent))
                   res  (run/continue! run-control parent spec)]
               (if-let [h (:ok res)]
                 (do (swap! handles assoc (:id ctx) h) true)
                 (refuse! :continue (:id ctx) (assoc res :ling-id (:id ctx)))))
            ;; No run open: this dispatch is the one carrying the task a
            ;; task-less spawn could not submit.
             (do (submit-run! ctx task-opts)
                 true)))

         (headless-status [_ ctx _ds-status]
           (when-let [h (get @handles (:id ctx))]
             (held-status {:run-control run-control :transcript-reader transcript-reader :texts texts}
                          ctx h)))

         (headless-kill! [_ ctx]
           (if-let [h (get @handles (:id ctx))]
             (let [res (run/cancel! run-control h)]
               (if (:ok res)
                 {:killed? true :id (:id ctx)}
                 {:killed? false :id (:id ctx) :reason (:error res)}))
             {:killed? false :id (:id ctx) :reason :run/unknown-session}))

         (headless-interrupt! [_ ctx]
           {:success? false :ling-id (:id ctx) :reason :not-supported}))))))

(defn substrate-router
  "IHeadlessBackend that routes each session to the backend for its substrate.

   BACKENDS is {substrate-keyword IHeadlessBackend}; REF-OF reads the resolved
   ProviderRef off a spawn ctx. The substrate a session spawned under is
   remembered until a kill succeeds, because a later status or kill ctx carries
   only :id. A session the router never spawned is dispatched only by its ref
   (REF-OF may refuse it); status, kill and interrupt of such a session ask the
   :substrate/key backend, which answers for unknown sessions, starting none."
  [backends ref-of]
  (let [routes (atom {})]
    (letfn [(by-substrate [ctx s]
              (or (get backends s)
                  (throw (ex-info "No backend for substrate."
                                  {:id (:id ctx) :substrate s
                                   :available (vec (sort (keys backends)))}))))
            (backend-for [ctx]
              (or (get backends (get @routes (:id ctx)))
                  (by-substrate ctx (ref/substrate (ref-of ctx)))))
            (lookup-backend [ctx]
              (or (get backends (get @routes (:id ctx)))
                  (when-let [r (:provider/ref ctx)] (get backends (ref/substrate r)))
                  (get backends :substrate/key)
                  (backend-for ctx)))]
      (reify
        headless/IHeadlessBackend
        (headless-id [_] :provider/substrate-router)

        (headless-spawn! [_ ctx opts]
          (let [s  (ref/substrate (ref-of ctx))
                b  (by-substrate ctx s)
                id (headless/headless-spawn! b ctx opts)]
            (swap! routes assoc (:id ctx) s)
            id))

        (headless-dispatch! [_ ctx task-opts]
          (headless/headless-dispatch! (backend-for ctx) ctx task-opts))

        (headless-status [_ ctx ds-status]
          (headless/headless-status (lookup-backend ctx) ctx ds-status))

        (headless-kill! [_ ctx]
          (let [out (headless/headless-kill! (lookup-backend ctx) ctx)]
            (when (:killed? out) (swap! routes dissoc (:id ctx)))
            out))

        (headless-interrupt! [_ ctx]
          (headless/headless-interrupt! (lookup-backend ctx) ctx))))))

(defn ctx-ref
  "The ProviderRef a spawn ctx carries. Throws :route/unresolved for a ctx
   with none.

   Every door into the router routes first: the wave resolves its members and
   the host's single-ling door is `provider.wave/single-ling-backend`. A ctx
   without a ref therefore skipped routing, and reading it as key-backed
   would bill a key nobody chose."
  [ctx]
  (or (:provider/ref ctx)
      (throw (ex-info (str "Ling ctx was not routed: " (:id ctx))
                      {:error :route/unresolved :id (:id ctx) :provider (:provider ctx)}))))

(defn compose-wave-backend
  "The backend a wave spawns through.

   KEY-BACKEND serves API-keyed members. RUN-CONTROL, when the host mounted
   subscriptions, serves OAuth members. With no run-control this is exactly
   KEY-BACKEND, so a host without subscriptions behaves as it did before.
   OAUTH-OPTS reaches oauth-backend: its :transcript-reader lets a succeeded
   OAuth member report its answer text."
  ([key-backend run-control]
   (compose-wave-backend key-backend run-control false))
  ([key-backend run-control direct-oauth?]
   (compose-wave-backend key-backend run-control direct-oauth? nil))
  ([key-backend run-control direct-oauth? oauth-opts]
   (if (and key-backend (or run-control direct-oauth?))
     (substrate-router (cond-> {:substrate/key key-backend}
                         run-control (assoc :substrate/oauth
                                            (oauth-backend run-control :provider oauth-opts))
                         direct-oauth? (assoc :substrate/oauth-direct key-backend))
                       ctx-ref)
     key-backend)))
