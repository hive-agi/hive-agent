(ns hive-agent.tools.warmup
  "Retry a delegated hive-mcp call that answered the typed `warming-up` payload.

   A hive-mcp restart spends 20-26 s booting. hive-mcp's warm-up gate makes a
   tool call WAIT for readiness within its own budget, and when that budget is
   spent answer a typed payload naming how long to wait:

     {:success false
      :error      \"hive-mcp is warming up (3 s elapsed); retry in 5 s\"
      :warming-up {:error \"warming-up\" :retry-in-s 5 :elapsed-ms 3000}}

   A ling that got that payload used to see it as a plain error and either
   stop or lose the tool call. Here it is a RETRY instruction: the call is
   re-issued after `retry-in-s` seconds, up to `max-attempts` times, inside a
   total budget. The payload is recognised by its shape and not by its prose,
   so a rewording of the message cannot break the retry.

   Only the typed answer is retried: a real error, a refusal, a success and
   a nil pass through on the first try, unchanged and with NO sleep. The
   wrapper never throws and never sleeps past its budget."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [malli.core :as m]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def error-code
  "The `:error` value a warming-up payload carries."
  "warming-up")

(def default-max-attempts
  "How many TIMES the call is issued in all while the server warms up."
  6)

(def default-budget-ms
  "Total wall budget for the retries, whatever the payload asks for."
  120000)

(def max-single-delay-ms
  "Longest one retry sleeps, whatever the payload asks for."
  30000)

(defn- text-payload
  "The JSON map TEXT carries when it names the warming-up error code, else
   nil. Never throws."
  [text]
  (when (and (string? text) (str/includes? text error-code) (str/index-of text "{"))
    (let [m (try (json/read-str text :key-fn keyword)
                 (catch Throwable _ nil))]
      (when (map? m) m))))

(defn- result-text-payload
  "The JSON map RESULT's `:text`, or its `:content` (a string, or MCP text
   items), carries when it names the warming-up error code, else nil."
  [result]
  (let [content (:content result)]
    (or (text-payload (:text result))
        (text-payload content)
        (when (sequential? content)
          (some text-payload (keep :text content))))))

(defn payload
  "The typed warming-up payload of RESULT, or nil.

   Read from a delegation answer `{:success false :warming-up {...}}`, or from
   an MCP text content whose JSON states `\"error\":\"warming-up\"` (the shape
   a wire client sees). Never throws."
  [result]
  (when (map? result)
    (let [direct (:warming-up result)
          m      (if (and (map? direct) (= error-code (:error direct)))
                   direct
                   (result-text-payload result))]
      (when (and (map? m) (= error-code (:error m))) m))))

(m/=> payload [:=> [:cat :any] [:maybe :map]])

(defn warming-up?
  "True when RESULT is the typed warming-up answer."
  [result]
  (boolean (payload result)))

(m/=> warming-up? [:=> [:cat :any] :boolean])

(defn retry-in-s
  "Seconds RESULT asks the caller to wait: `:retry-in-s` of its payload,
   clamped to [1, max-single-delay-ms/1000], default 5."
  [result]
  (let [s (:retry-in-s (payload result))
        n (cond (integer? s) (long s)
                (number? s)  (long s)
                (string? s)  (or (parse-long (str/trim s)) 5)
                :else        5)]
    (max 1 (min (quot max-single-delay-ms 1000) n))))

(m/=> retry-in-s [:=> [:cat :any] [:int {:min 1}]])

(defn retry-delay-ms
  "How long to sleep before the next attempt, in ms: RESULT's `retry-in-s`
   converted, never above `max-single-delay-ms`."
  [result]
  (* 1000 (retry-in-s result)))

(m/=> retry-delay-ms [:=> [:cat :any] [:int {:min 1000}]])

(def RetryOpts
  "Retry options; every key optional."
  [:map
   [:max-attempts {:optional true} [:maybe [:int {:min 1}]]]
   [:budget-ms {:optional true} [:maybe [:int {:min 0}]]]
   [:sleep-fn {:optional true} [:maybe fn?]]
   [:now-fn {:optional true} [:maybe fn?]]
   [:on-retry {:optional true} [:maybe fn?]]])

(defn- next-delay-ms
  "The ms to sleep before retrying RESULT, the answer to call number ATTEMPT,
   or nil when it is not retried: it is not the warming-up payload, MAX-N
   calls have been made, or the sleep would end past BUDGET ms. SPENT-MS is a
   0-arg fn answering the ms spent so far, read only for a warming-up RESULT."
  [result attempt {:keys [max-n budget]} spent-ms]
  (when (warming-up? result)
    (let [delay-ms (retry-delay-ms result)
          spent    (spent-ms)]
      (when-not (or (>= attempt max-n) (> (+ spent delay-ms) budget))
        delay-ms))))

(defn- pause!
  "Report the retry INFO to ON-RETRY (when given; a throw there is ignored),
   then sleep (:delay-ms INFO) with SLEEP-FN. An interrupted sleep re-marks
   the thread as interrupted instead of throwing."
  [sleep-fn on-retry info]
  (when on-retry
    (try (on-retry info) (catch Throwable _ nil)))
  (try (sleep-fn (:delay-ms info))
       (catch Throwable _ (.interrupt (Thread/currentThread)))))

(defn call-with-warmup-retry
  "Call `f` (0-arg, returning the tool's result map) and, while it answers the
   typed warming-up payload, retry after the delay the payload asks for.

   Stops when `f` answers anything else (returned as-is), when `max-attempts`
   calls have been made, or when the next sleep would pass `budget-ms`: the
   LAST warming-up answer is returned unchanged then, so the caller still sees
   the retry guidance rather than a silent success. The first attempt happens
   unconditionally and every non-warming answer costs one attempt and no
   sleep.

   OPTS (see `RetryOpts`): :max-attempts, :budget-ms, :sleep-fn (default
   Thread/sleep), :now-fn (default currentTimeMillis), :on-retry (a 1-arg fn
   of {:attempt :of :delay-ms :result}, for a log line)."
  ([f] (call-with-warmup-retry nil f))
  ([{:keys [max-attempts budget-ms sleep-fn now-fn on-retry]
     :or {max-attempts default-max-attempts
          budget-ms default-budget-ms
          sleep-fn #(Thread/sleep (long %))
          now-fn #(System/currentTimeMillis)}} f]
   (let [max-n (max 1 (long max-attempts))
         budget (max 0 (long budget-ms))
         t0 (long (now-fn))]
     (loop [attempt 1]
       (let [result   (f)
             delay-ms (next-delay-ms result attempt {:max-n max-n :budget budget}
                                     #(- (long (now-fn)) t0))]
         (if-not delay-ms
           result
           (do (pause! sleep-fn on-retry
                       {:attempt attempt :of max-n :delay-ms delay-ms :result result})
               (recur (inc attempt)))))))))

(m/=> call-with-warmup-retry
      [:function [:=> [:cat fn?] :any]
       [:=> [:cat [:maybe RetryOpts] fn?] :any]])
