;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.stream-fold
  "Folding a provider's SSE body into a core.async channel of canonical deltas.

   ChatGPT and Gemini stream the same way: read a line, parse the `data:`
   payload through the provider's stream codec, put the deltas on a channel,
   and give up on an idle stream rather than wait for a socket read that a
   keepalive keeps from ever firing. What differs between the two is the
   codec, the deadline env vars, and whether EOF without a terminal event
   fails the turn. Everything else is one mechanism and lives here.

   The fold ends on a terminal event (a completed reply), or on a deadline, or
   at EOF, or on an I/O error. Every ending but the terminal event puts a
   failure delta on the channel first: a turn that ended early is a FAILED
   turn worth retrying, never a short answer to accept."
  (:require [clojure.core.async :as async]
            [taoensso.timbre :as log])
  (:import [java.io BufferedReader InputStreamReader]))

(def terminal-put-ms
  "How long a put waits for the consumer to take one delta. Bounded, so a fold
   whose consumer vanished still ends instead of parking its thread forever."
  5000)

(def ^:dynamic *on-event*
  "0-arity fn called for every event a fold reads that its codec knows
   (`:known?`), or nil: the call's sign of life. The caller that bounds a call
   binds it, so a reply that still streams is not taken for one that hangs. A
   keepalive does not count, whether it is a comment or an event of a type the
   codec has no handler for."
  nil)

;; =============================================================================
;; Deadlines
;; =============================================================================

(defn- env-ms
  "The positive long IN ENV-VAR K, or DEFAULT when unset, unparseable or
   non-positive (0 disables the deadline)."
  [k default]
  (if-let [n (some-> (System/getenv k) str .trim parse-long)]
    (when (pos? n) n)
    default))

(defn deadlines
  "Idle and total stream deadlines in ms, read from the env vars IDLE-VAR and
   MAX-VAR over DEFAULTS {:idle-ms :max-ms}."
  [idle-var max-var defaults]
  {:idle-ms (env-ms idle-var (:idle-ms defaults))
   :max-ms  (env-ms max-var (:max-ms defaults))})

(defn- reason
  "PROVIDER's keyword for the stream OUTCOME, e.g. :chatgpt/stream-idle."
  [provider outcome]
  (keyword (str (name provider) "/" outcome)))

(defn stall
  "The deadline the fold has missed as of `:now` (epoch ms), or nil while it is
   still inside them. Pure. The clock reading is a map:

     :provider   :chatgpt | :gemini — names the missed deadline's reason
     :deadlines  {:idle-ms :max-ms}
     :started    when the fold began
     :last-event epoch ms of the last PARSED event (nil before the first one)
     :now        the reading

   Idle is checked first: it is the sharper signal."
  [{:keys [provider deadlines started last-event now]}]
  (let [{:keys [idle-ms max-ms]} deadlines]
    (cond
      (and idle-ms last-event (>= (- now last-event) idle-ms))
      {:reason (reason provider "stream-idle") :idle-ms idle-ms
       :silent-ms (- now last-event)}

      (and max-ms (>= (- now started) max-ms))
      {:reason (reason provider "stream-max") :max-ms max-ms
       :elapsed-ms (- now started)})))

;; =============================================================================
;; Terminal deltas
;; =============================================================================

(defn failure-delta
  "The terminal delta that reports why a stream ended without completing. It
   carries `:error-detail` so `chat-completion` can throw an ex-info the retry
   policy reads: a stalled or cut stream is a FAILED turn worth retrying, never
   a short answer to accept. Pure."
  [provider detail message]
  {:error        message
   :error-detail (merge {:provider provider :transient? true
                         :error/type (reason provider "stream-failed")}
                        detail)})

(defn put-terminal!
  "Put the terminal DELTA on CH, waiting at most `terminal-put-ms`. Returns true
   when it landed."
  [ch delta]
  (boolean
   (first (async/alts!! [[ch delta] (async/timeout terminal-put-ms)]))))

(defn- abort-message
  "The operator-facing message for a fold that ended early for REASON."
  [provider default-message reason]
  (get {(reason provider "stream-idle")    "stream stalled: no event within the idle deadline"
        (reason provider "stream-max")     "stream exceeded its total deadline"
        (reason provider "consumer-gone")  "stream abandoned: nobody read it"}
       reason
       default-message))

(defn- report-failure!
  "Log the abort and put the terminal failure delta on CH."
  [ch opts missed]
  (let [provider (:provider opts)]
    (log/warn {:event (reason provider "stream-aborted")
               :reason (:reason missed)
               :detail (dissoc missed :reason)})
    (put-terminal! ch (failure-delta provider missed
                                     (abort-message provider
                                                    (:default-message opts)
                                                    (:reason missed))))))

;; =============================================================================
;; The fold
;; =============================================================================

(defn- put-deltas!
  "Put every canonical DELTA on CH, each within a put deadline. True when they
   all landed; a false means the consumer took none of them."
  [ch deltas]
  (every? (fn [d]
            (boolean (first (async/alts!!
                             [[ch d] (async/timeout terminal-put-ms)]))))
          deltas))

(defn- advance
  "Fold one PARSED EVENT into STATE and put its deltas on CH. Answers the
   step's outcome: `{:state state' :at epoch-ms}` to read the next line,
   `{:done true}` when the reply completed, or `{:failed reason}` when the
   stream has to end early because nobody is reading."
  [ch state event {:keys [provider step]}]
  (let [[state' deltas] (step state event)]
    ;; `alts!!` parks when nobody reads. Bounded, so a vanished consumer
    ;; cannot wedge the fold.
    (cond
      (not (put-deltas! ch deltas))
      {:failed {:reason (reason provider "consumer-gone")}}

      (:done? state')
      {:done true}

      :else
      {:state state' :at (System/currentTimeMillis)})))

(defn- take-line
  "Handle one LINE off the wire: :skip when it carries no parsed event (a
   comment, a blank line, a truncated frame is bytes, not progress), otherwise
   the `advance` outcome. An event the codec knows is reported to `*on-event*`."
  [ch state line {:keys [parse known?] :as opts}]
  (if-let [event (parse line)]
    (do (when (and *on-event* (known? event)) (*on-event*))
        (advance ch state event opts))
    :skip))

(defn- eof-outcome
  "The outcome of a stream that reached EOF inside its deadlines. Whether an
   unfinished stream is a failed turn is the provider's call: a backend that
   only streams never has a complete answer cut short, so for it a cut
   connection is a failure; a backend whose stream may end after its last
   event answers nothing."
  [{:keys [provider eof-fails?]}]
  (when eof-fails?
    {:failed {:reason (reason provider "stream-truncated")}}))

(defn- fold-outcome
  "Read RDR through the codec until a terminal event, a deadline, a vanished
   consumer, or EOF. Returns nil when the reply completed, {:failed reason}
   when the turn ended early. Puts every canonical delta on CH as it goes."
  [rdr ch {:keys [provider initial-state deadlines] :as opts}]
  (let [started (System/currentTimeMillis)]
    (loop [state initial-state
           last-event started]
      (if-let [missed (stall {:provider provider :deadlines deadlines
                              :started started :last-event last-event
                              :now (System/currentTimeMillis)})]
        {:failed missed}
        (if-let [line (.readLine rdr)]
          (let [outcome (take-line ch state line opts)]
            (cond
              (= :skip outcome) (recur state last-event)
              (:failed outcome) outcome
              (:done outcome)   nil
              :else             (recur (:state outcome) (:at outcome))))
          (eof-outcome opts))))))

(defn stream->channel
  "Fold the SSE body from INPUT-STREAM through the codec, putting canonical
   deltas on CH. OPTS:

     :provider   :chatgpt | :gemini — names the reasons, log events and the
                 provider the failure delta carries
     :parse :step :initial-state
                 the provider's stream codec
     :deadlines  {:idle-ms :max-ms}
     :eof-fails? whether EOF with no terminal event is a failed turn
     :on-finish  0-arg fn run once the stream ends, however it ends (the
                 concurrency-gate slot a call holds)
     :default-message  the message an otherwise unnamed abort reports"
  [input-stream ch {:keys [provider on-finish] :as opts}]
  (async/thread
    (try
      (with-open [rdr (BufferedReader. (InputStreamReader. input-stream "UTF-8"))]
        (when-let [missed (:failed (fold-outcome rdr ch opts))]
          (report-failure! ch opts missed)))
      (catch java.net.SocketTimeoutException _
        (put-terminal! ch (failure-delta provider
                                         {:reason (reason provider "stream-read-timeout")}
                                         "stream read timed out")))
      (catch java.io.IOException e
        ;; A dropped connection mid-body used to be swallowed, and the partial
        ;; text was handed back as the assistant's whole answer.
        (put-terminal! ch (failure-delta provider
                                         {:reason (reason provider "stream-io")
                                          :exception (.getName (class e))}
                                         (str "stream broke mid-body: " (ex-message e)))))
      (catch Exception e
        (put-terminal! ch (failure-delta provider
                                         {:reason (reason provider "stream-failed")
                                          :exception (.getName (class e))}
                                         (.getMessage e))))
      (finally
        (when on-finish (on-finish))
        (async/close! ch)))))
