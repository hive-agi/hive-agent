(ns hive-agent.loop.hooks
  (:require [clojure.core.async :as async]
            [hive-agent.cost :as cost]
            [hive-agent.loop.transcript :as transcript]))

(declare aborted? accumulate-cost! record-transcript! drain-message-queue)

(defn aborted?
  "Check if the abort-flag is set. Returns false if abort-flag is nil."
  [abort-flag]
  (and abort-flag @abort-flag))

(defn accumulate-cost!
  "Accumulate cost from an LLM response into cost-atom via ICostMeter dispatch.

   The meter is auto-detected from the response shape (OpenRouter :usage.cost
   vs Anthropic cache_creation/cache_read tokens × model pricing table).
   Replaces the pre-smell-#2 hardcoded $0.000001/token estimate.

   cost-atom legacy shape:
     {:total-cost-usd double :prompt-tokens int :completion-tokens int
      :cache-creation-tokens int :cache-read-tokens int :unpriced-calls int}

   :total-cost-usd sums the priced calls only; :unpriced-calls counts the
   calls on a model with no known price (hive-agent.cost/usd answers nil for
   the atom while it is positive, so an unknown model never reads as $0).

   Invariants (bounded-atom pattern, inlined until step-12 migration):
     - no field may go negative
     - delta must be a valid Cost record

   No-ops when cost-atom is nil."
  [cost-atom response]
  (when cost-atom
    (let [delta (cost/meter-response response)]
      (when-not (cost/non-negative? delta)
        (throw (ex-info "Cost delta violates non-negative invariant"
                        {:type :cost/negative :delta delta})))
      (swap! cost-atom
             (fn [c]
               (let [c (or c {})
                     next-c (-> c
                                (update :total-cost-usd       (fnil + 0.0) (double (:total-usd delta)))
                                (update :prompt-tokens        (fnil + 0)   (long (:prompt-tokens delta)))
                                (update :completion-tokens    (fnil + 0)   (long (:completion-tokens delta)))
                                (update :cache-creation-tokens (fnil + 0)  (long (:cache-creation-tokens delta)))
                                (update :cache-read-tokens    (fnil + 0)   (long (:cache-read-tokens delta)))
                                (update :unpriced-calls       (fnil + 0)   (long (or (:unpriced-calls delta) 0))))]
                 (when (neg? (double (:total-cost-usd next-c 0.0)))
                   (throw (ex-info "Cost invariant violated: negative total-usd"
                                   {:type :cost/negative :cost next-c})))
                 next-c))))))

(defn record-transcript!
  "Append a message to the transcript log and JSONL sidechain.
   No-ops when transcript-log/sidechain is nil.

   v0.5.0: Added sidechain-transcript support — each message is also
   written as a JSONL line for persistent replay/fork."
  [transcript-log msg & {:keys [sidechain turn cost-usd]}]
  (when transcript-log
    (swap! transcript-log conj msg))
  (when sidechain
    (transcript/append-transcript-entry!
     sidechain msg {:turn (or turn 0) :cost-usd (or cost-usd 0.0)})))

(defn drain-message-queue
  "Non-blocking drain of all pending messages from message-queue channel.
   Returns vector of messages, empty vec if queue is nil or empty."
  [message-queue]
  (if-not message-queue
    []
    (loop [msgs []]
      (if-let [msg (async/poll! message-queue)]
        (recur (conj msgs msg))
        msgs))))
