;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.concurrency-gate
  "An opt-in cap on LLM calls in flight against one subscription.

   Measured 2026-10-25: ~8-10 concurrent gpt-6.1-sol lings on the one
   :chatgpt OAuth subscription drew HTTP 429s, and turns stalled for minutes
. A gate holds at most `cap` calls open;
   a call over the cap waits for a slot and says so through the request's
   progress port, so a queued ling reads as rate-limited, not hung.

   Off unless configured: config.edn [:services :agent :chatgpt-max-concurrent]
   > HIVE_AGENT_CHATGPT_MAX_CONCURRENT env > off. A value that is not a
   positive integer leaves it off."
  (:require [hive-agent.config :as cfg]
            [malli.core :as m])
  (:import [java.util.concurrent Semaphore TimeUnit]))

(defn parse-cap
  "A positive integer cap from a config or env value, else nil. Pure."
  [v]
  (let [n (cond (integer? v) (long v)
                (string? v)  (parse-long (.trim ^String v))
                :else        nil)]
    (when (and n (pos? n)) n)))

(m/=> parse-cap [:=> [:cat :any] [:maybe pos-int?]])

(defn resolve-chatgpt-cap
  "The configured ChatGPT cap, or nil (off)."
  []
  (or (parse-cap (cfg/config-edn-value [:services :agent :chatgpt-max-concurrent]))
      (parse-cap (System/getenv "HIVE_AGENT_CHATGPT_MAX_CONCURRENT"))))

(defonce ^:private gates (atom {}))

(defn gate
  "The process-wide gate for KEY with CAP permits, or nil when CAP is nil.
   A changed CAP replaces the gate; calls holding the old one release into
   it harmlessly."
  [key cap]
  (when cap
    (let [g (get @gates key)]
      (if (= cap (:cap g))
        (:semaphore g)
        (:semaphore (get (swap! gates assoc key {:cap cap :semaphore (Semaphore. (int cap) true)})
                         key))))))

(defn acquire!
  "Take a slot of SEMAPHORE (nil = no gate) and answer a release fn that is
   safe to call more than once. When no slot is free at once, NOTIFY is
   called with a {:reason :llm/queued ...} progress map before blocking.
   Throws InterruptedException when the waiting thread is interrupted."
  [^Semaphore semaphore cap label notify]
  (if-not semaphore
    (fn [])
    (do
      (when-not (.tryAcquire semaphore 0 TimeUnit/MILLISECONDS)
        (when notify
          (try
            (notify {:reason :llm/queued :cap cap
                     :message (str label " concurrency cap " cap
                                   " reached: waiting for a slot before calling")})
            (catch Throwable _best-effort-progress-line nil)))
        (.acquire semaphore))
      (let [released? (atom false)]
        (fn []
          (when (compare-and-set! released? false true)
            (.release semaphore)))))))
