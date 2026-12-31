(ns hive-agent.tools.guard-gate
  "Pre-tool guard gate for a ling's tool calls.

   Every call a ling makes, native (bash, file_write, ...) or delegated to the
   host executor, is handed to the host's `:guard/decide` seam
   (`hive-spi.guard.ports/decide-ext-key`) before it runs, as an MCP dispatch
   context carrying the ling's agent id and cwd.

     check -> nil                          the call may run
           -> {:verdict :deny :text s}     refuse; s is the refusal
           -> {:verdict :warn :text s}     run, then append s

   Soft seam: with no host, no registered seam, or a seam that throws, the
   call is not judged and `check` returns nil."
  (:require [clojure.string :as str]
            [hive-spi.guard.ports :as gp]
            [taoensso.timbre :as log]
            [hive-agent.loop.transcript.entry :as entry]))

(defn host-decide-fn
  "The host's registered `:guard/decide` fn, or nil when the host extension
   registry is absent or holds none. Never throws."
  []
  (try
    (when-let [get-ext (requiring-resolve 'hive-mcp.extensions.registry/get-extension)]
      (get-ext gp/decide-ext-key))
    (catch Exception e
      (log/debug e "[guard-gate] host extension registry unavailable; calls unjudged")
      nil)))

(defn- render
  "Text for `decision` on `tool-name` at `verdict`."
  [verdict tool-name decision]
  (let [cites (seq (:guard/citations decision))
        rid   (:guard/rule-id decision)]
    (str (if (= :deny verdict)
           (str "REFUSED by the hive guard: " tool-name "\n\n")
           "GUARD WARNING: ")
         (:guard/reason decision)
         (when cites (str "\n\nStated by: " (str/join ", " cites)))
         (when rid (str "\nRule: " rid)))))

(def reason-limit
  "Longest `:decision/reason` an observation keeps: the first line of the
   guard's reason, cut here. The full text stays in the refusal content."
  160)

(defn- short-reason
  "First line of `reason`, secrets masked (the transcript's redaction path,
   `hive-agent.loop.transcript.entry/redact-arguments`), at most
   `reason-limit` chars, or nil when blank."
  [reason]
  (when-let [line (some-> reason str str/split-lines first str/trim not-empty)]
    (let [line (entry/redact-arguments line)]
      (if (> (count line) reason-limit)
        (str (subs line 0 (dec reason-limit)) "…")
        line))))

(defn- asked?
  "True when `decision` is an ask the operator settled (not a shadowed one)."
  [decision]
  (and (= :ask (:guard/would-verdict decision))
       (not (:guard/shadowed? decision))))

(defn- source-of
  "Who settled `decision`: :ask-unresolved for an :ask verdict nobody
   answered, :hook when a harness prompt was answered, :permission when a
   standing session/project permission granted the ask, :user when the
   operator was asked through consent, else the rule id, else :guard."
  [decision]
  (let [granted (:guard/granted decision)]
    (cond
      (= :ask (:guard/verdict decision))             :ask-unresolved
      (= :harness-prompt granted)                    :hook
      (= :session granted)                           :permission
      (or (some? granted) (:guard/consent decision)
          (asked? decision))                         :user
      :else                                          (or (:guard/rule-id decision) :guard))))

(defn- verdict-of
  "The observation verdict of a GuardDecision: :answered for an ask the
   operator (or a standing permission) turned into an allow, the guard's own
   :allow | :warn | :deny otherwise. A shadowed refusal is an :allow (the
   call ran); its would-be verdict is kept beside it. An :ask nobody answered
   ran without consent, and a decision with no verdict judged nothing: both
   are :unjudged (`source-of` says which)."
  [decision]
  (let [v (:guard/verdict decision)]
    (cond
      (= :ask v)                              :unjudged
      (and (= :allow v) (asked? decision))    :answered
      :else                                   (or v :unjudged))))

(defn decision-of
  "The :decision/* keys a tool observation carries for one guard `decision`
   that took `wait-ms` to arrive (the seam blocks while the operator is asked,
   so this is the consent wait, measured apart from execution). Pure.

     :decision/verdict        :allow | :warn | :ask | :deny | :answered
     :decision/source         rule id keyword | :user | :hook | :permission | :guard
     :decision/wait-ms        long
     :decision/reason         short text, or absent
     :decision/rule-id        the rule, when the guard named one
     :decision/would-verdict  what a shadowed or answered decision would have been
     :decision/granted        how an ask was granted (:session, :harness-prompt, a channel)"
  [decision wait-ms]
  (cond-> {:decision/verdict (verdict-of decision)
           :decision/source  (source-of decision)
           :decision/wait-ms (long wait-ms)}
    (short-reason (:guard/reason decision)) (assoc :decision/reason (short-reason (:guard/reason decision)))
    (:guard/rule-id decision)               (assoc :decision/rule-id (:guard/rule-id decision))
    (:guard/would-verdict decision)         (assoc :decision/would-verdict (:guard/would-verdict decision))
    (some? (:guard/granted decision))       (assoc :decision/granted (:guard/granted decision))))

(defn gate-decision
  "The :decision/* keys of a call refused BEFORE the guard was asked, by a
   hive-agent gate (`source` :grant, :sandbox, :carto-redirect): a :deny
   with no wait. Pure."
  [source reason]
  (cond-> {:decision/verdict :deny :decision/source source :decision/wait-ms 0}
    (short-reason reason) (assoc :decision/reason (short-reason reason))))

(defn unjudged
  "The :decision/* keys of a call no guard judged: `why` :no-seam or
   :seam-threw. The call ran unjudged, so the verdict says so. Pure."
  [why wait-ms]
  {:decision/verdict :unjudged :decision/source why :decision/wait-ms (long wait-ms)})

(defn- interrupted?
  "True when exception `e` means the calling thread was interrupted: an
   InterruptedException, one wrapped as `e`'s cause, or a seam that
   swallowed the interrupt into another exception but left the flag set."
  [^Throwable e]
  (or (instance? InterruptedException e)
      (instance? InterruptedException (ex-cause e))
      (.isInterrupted (Thread/currentThread))))

(defn- ask-seam
  "`decide`'s answer for one call, ::interrupted when the worker was
   interrupted while it blocked (the interrupt flag is set again, never
   consumed), or ::threw when it threw an Exception."
  [decide ctx tool-name args]
  (try
    (decide :mcp (cond-> {:tool     tool-name
                          :input    (if (map? args) args {})
                          :agent-id (:agent-id ctx)
                          :cwd      (:cwd ctx)}
                   (:agent-id ctx) (assoc :caller-id (:agent-id ctx))))
    (catch Exception e
      (if (interrupted? e)
        (do (.interrupt (Thread/currentThread))
            (log/warn "[guard-gate] interrupted while the guard decided; call NOT run"
                      {:tool tool-name :agent-id (:agent-id ctx)})
            ::interrupted)
        (do (log/error e "[guard-gate] seam threw; call NOT judged"
                       {:tool tool-name :agent-id (:agent-id ctx)})
            ::threw)))))

(defn- interrupt-checked
  "`decision` as `ask-seam` answered it, or ::interrupted when the seam
   RETURNED normally but the worker's interrupt flag is set (a seam that
   caught the InterruptedException and restored the flag, or a
   non-interruptible wait the operator answered after the batch gave up).
   The flag is read, never cleared, so the bridge never dispatches."
  [decision tool-name]
  (if (and (not= ::interrupted decision) (.isInterrupted (Thread/currentThread)))
    (do (log/warn "[guard-gate] seam returned with the worker interrupted; call NOT run"
                  {:tool tool-name})
        ::interrupted)
    decision))

(def interrupted-text
  "The refusal a call answers when its worker was interrupted while the guard
   decided: it never runs."
  "Error: refused: the tool call was interrupted while its guard decision was pending; it did not run")

(defn- seam-outcome
  "The `judge` outcome for the seam's answer `decision` that took `wait-ms`."
  [tool-name decision wait-ms]
  (cond
    (= ::interrupted decision)
    {:verdict :deny :text interrupted-text :decision (unjudged :interrupted wait-ms)}

    (not (map? decision))
    {:decision (unjudged :seam-threw wait-ms)}

    :else
    (let [verdict (:guard/verdict decision)]
      (cond-> {:decision (decision-of decision wait-ms)}
        (#{:deny :warn} verdict) (assoc :verdict verdict
                                        :text (render verdict tool-name decision))))))

(defn judge
  "Judge one tool call of `ctx` (a ToolContext: :agent-id, :cwd) through
   `decide` (default: the host seam) and answer the whole gate outcome:

     {:verdict  :deny | :warn | nil   what the bridge acts on (nil: run)
      :text     refusal or advisory text, for :deny / :warn
      :decision the :decision/* keys of the tool observation (`decision-of`)}

   The ling id goes to the seam twice: as `:agent-id` and as `:caller-id`.
   `:caller-id` is the transport-stamped identity the guard trusts
   (hive-guard.core.caller): the ToolContext is built by the runtime at
   spawn, never from tool arguments a model writes. Without it the guard
   reads the id as the model's own claim (`:agent/id-source :args`), resolves
   no `:agent/kind`, and every rule scoped to lings stays silent.

   No seam, or a seam that throws an Exception: the call runs unjudged and
   :decision says :unjudged. A worker interrupted while the seam blocks (an
   operator ask outlived the batch's wait, or the run was aborted) keeps its
   interrupt flag and answers a :deny the bridge never dispatches past, its
   decision :unjudged :interrupted (`seam-outcome`). That holds whether the
   seam threw on the interrupt or RETURNED with the flag still set (it
   caught the InterruptedException and restored the flag, or its wait was
   not interruptible and the operator answered after the batch gave up):
   the flag is read after the seam returns (`interrupt-checked`), never
   cleared. A seam that swallows the interrupt AND clears the flag leaves
   no trace of it and cannot be detected here: its answer is taken as
   given (a nil answer reads :seam-threw). That is the seam's bug. An Error
   is not caught here; the bridge records it as :unjudged :gate-threw."
  ([ctx tool-name args] (judge (host-decide-fn) ctx tool-name args))
  ([decide ctx tool-name args]
   (if-not decide
     {:decision (unjudged :no-seam 0)}
     (let [t0       (System/nanoTime)
           decision (interrupt-checked (ask-seam decide ctx tool-name args) tool-name)]
       (seam-outcome tool-name decision (quot (- (System/nanoTime) t0) 1000000))))))

(defn check
  "Judge one tool call of `ctx` through `decide` (default: the host seam).
   nil when the call may run, else {:verdict :deny|:warn :text s}. The
   observation-carrying form is `judge`; this keeps the namespace contract."
  ([ctx tool-name args] (check (host-decide-fn) ctx tool-name args))
  ([decide ctx tool-name args]
   (when decide
     (let [{:keys [verdict text]} (judge decide ctx tool-name args)]
       (when verdict {:verdict verdict :text text})))))

(defn- stop-text
  "Text for a :stop `decision`: its reason, the rule that gave it."
  [decision]
  (str "GUARD (turn end): " (:guard/reason decision)
       (when-let [rid (:guard/rule-id decision)] (str "\nRule: " rid))))

(defn turn-end-gate
  "The bb-ling kernel's `:turn-end-gate` for a ling `ctx` (:agent-id, :cwd):
   a (fn [turn] -> text|nil) that hands the ending turn
   ({:final-text :tool-calls :prompt}) to `decide` (default: the host seam)
   as an :mcp :stop and answers the reason of a :warn, :deny or :ask (a turn
   end cannot be refused, only reminded), else nil. nil when there is no
   seam, so a ling without a host is never gated. Total."
  ([ctx] (turn-end-gate (host-decide-fn) ctx))
  ([decide ctx]
   (when decide
     (fn [turn]
       (let [decision (try
                        (decide :mcp (cond-> {:phase    :stop
                                              :turn     turn
                                              :agent-id (:agent-id ctx)
                                              :cwd      (:cwd ctx)}
                                       (:agent-id ctx) (assoc :caller-id (:agent-id ctx))))
                        (catch Exception e
                          (log/error e "[guard-gate] seam threw at turn end; not judged"
                                     {:agent-id (:agent-id ctx)})
                          nil))]
         (when (#{:deny :warn :ask} (:guard/verdict decision))
           (stop-text decision)))))))
