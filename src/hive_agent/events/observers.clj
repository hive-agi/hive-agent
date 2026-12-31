(ns hive-agent.events.observers
  "Opt-in hive-events observer that records high-cardinality events into the
   in-memory `hive-agent.events.ring-buffer`.

   The default handlers in `hive-agent.events.handlers` cover lifecycle
   events that always have a side-effecting consumer (legacy-dispatch,
   datascript update-slave, etc). This ns adds an OBSERVER layer for noisier
   events (turn/llm/tools/kg/transcript/budget) that is registered only on
   explicit `enable!` calls — never on namespace load.

   Handler composition: hive-events `register-handler!` REPLACES any prior
   method. For events that already have a default handler (right now,
   `:transcript/entry-recorded`), `enable!` captures the prior handler
   into a per-event delegate atom and the observer wrapper invokes both —
   the prior handler's effect map is merged with the observer's, so the
   default `:legacy-dispatch` flow keeps firing.

   Filtering: `enable!` accepts `:all` or a set of agent-id strings. The
   filter set is captured at enable-time inside the handler closure so
   `disable! :all` removes the multi-method, while a fresh `enable!` with
   a different filter overrides it (closure replacement)."
  (:require [hive.events                 :as ev]
            [hive.events.multi            :as ev-multi]
            [hive-agent.events.ring-buffer :as rb]))

;; =============================================================================
;; Handlers we observe
;; =============================================================================

(def observed-events
  "Closed set of event ids that the observer attaches to when enabled.
   Each maps to a metadata map describing whether the event has a default
   handler that must be composed."
  {:loop/turn-started         {:composes? false}
   :loop/outcome-finalized    {:composes? true}
   :llm/request-started       {:composes? false}
   :llm/response-received     {:composes? false}
   :llm/retry-scheduled       {:composes? true}
   :llm/model-fallback        {:composes? true}
   :llm/request-failed        {:composes? true}
   :tools/execution-requested {:composes? false}
   :tools/execution-completed {:composes? false}
   :kg/compression-requested  {:composes? false}
   :kg/compression-completed  {:composes? false}
   :budget/cost-accumulated   {:composes? true}
   :transcript/entry-recorded {:composes? true}})

;; =============================================================================
;; State
;; =============================================================================

(defonce ^:private state
  ;; {:enabled? bool
  ;;  :filter   :all | #{agent-id ...}
  ;;  :prior    {event-id handler-fn}}
  (atom {:enabled? false
         :filter   nil
         :prior    {}}))

(defn enabled?
  "True when at least one observer is currently registered."
  []
  (boolean (:enabled? @state)))

(defn current-filter
  "Filter the observer was last enabled with. nil when disabled."
  []
  (:filter @state))

;; =============================================================================
;; Filter helpers
;; =============================================================================

(defn- payload-agent-id
  [event-v]
  (let [p (second event-v)]
    (when (map? p) (:agent-id p))))

(defn- matches-filter?
  [flt agent-id]
  (cond
    (= flt :all)            true
    (and (set? flt)
         (some? agent-id))  (contains? flt agent-id)
    :else                   false))

;; =============================================================================
;; Composition
;; =============================================================================

(defn- compose-handler
  "Build the observer handler for `event-id`. When `prior` is non-nil, the
   observer's effects merge onto the prior handler's effects so the existing
   default behaviour (e.g. `:legacy-dispatch`) is preserved."
  [event-id prior flt]
  (fn observer-handler [coeffects event-v]
    (let [agent-id (payload-agent-id event-v)
          base     (if prior (or (prior coeffects event-v) {}) {})]
      (when (matches-filter? flt agent-id)
        (rb/append! agent-id event-v))
      base)))

;; =============================================================================
;; Public API
;; =============================================================================

(defn enable!
  "Register the observer for every event in `observed-events`.

   `agent-ids`:
     :all                — record every event regardless of agent
     #{\"a1\" \"a2\" ...}  — record only events whose payload :agent-id is in
                           the set
     [\"a1\" \"a2\"]       — vector accepted, normalized to a set

   Returns the resolved filter (`:all` or a set)."
  [agent-ids]
  (let [flt (cond
              (= agent-ids :all)   :all
              (set? agent-ids)     agent-ids
              (sequential? agent-ids) (set agent-ids)
              :else                (throw (ex-info "agent-ids must be :all or a coll of strings"
                                                   {:agent-ids agent-ids})))
        prior-snapshot (:prior @state)]
    (doseq [[event-id {:keys [composes?]}] observed-events]
      (let [prior (when composes?
                    ;; Reuse a prior handler captured on a previous enable!
                    ;; (so swapping filter won't lose the default handler), or
                    ;; introspect the live multimethod for the active handler
                    ;; via `(get-method handle event-id)`. The defmethod fn
                    ;; returns {:handler ... :interceptors ...} when called
                    ;; with an event vector.
                    (or (get prior-snapshot event-id)
                        (when-let [method-fn (get-method ev-multi/handle event-id)]
                          (try
                            (:handler (method-fn [event-id]))
                            (catch Throwable _ nil)))))]
        (when prior
          (swap! state assoc-in [:prior event-id] prior))
        (ev/register-handler! event-id (compose-handler event-id prior flt))))
    (swap! state assoc :enabled? true :filter flt)
    flt))

(defn disable!
  "Remove the observer.

   `agent-ids`:
     :all       — remove every observer handler. For events that had a
                  default handler before `enable!`, the default is restored.
     #{...}     — narrow the active filter set (idempotent: empty set after
                  removal collapses to a full `disable! :all`).

   Returns the new filter (`nil` after `:all`, or the narrowed set)."
  [agent-ids]
  (cond
    (= agent-ids :all)
    (let [{:keys [prior]} @state]
      (doseq [event-id (keys observed-events)]
        (ev/remove-handler! event-id)
        (when-let [p (get prior event-id)]
          ;; Restore default handler so other consumers keep working.
          (ev/register-handler! event-id p)))
      (reset! state {:enabled? false :filter nil :prior {}})
      nil)

    (or (set? agent-ids) (sequential? agent-ids))
    (let [removed (set agent-ids)
          flt     (current-filter)
          new-flt (cond
                    (= flt :all)    flt ;; can't subtract from :all without knowing universe
                    (set? flt)      (apply disj flt removed)
                    :else           flt)]
      (cond
        (and (set? new-flt) (empty? new-flt))
        (disable! :all)

        :else
        (do
          (when (some? new-flt)
            ;; Re-register with new filter so closure picks it up.
            (doseq [[event-id _] observed-events]
              (let [prior (get-in @state [:prior event-id])]
                (ev/register-handler! event-id (compose-handler event-id prior new-flt)))))
          (swap! state assoc :filter new-flt)
          new-flt)))

    :else
    (throw (ex-info "agent-ids must be :all or a coll of strings"
                    {:agent-ids agent-ids}))))
