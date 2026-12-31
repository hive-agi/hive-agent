;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-agent.sixth-sense.wait-params
  "Wire params of `ss wait`: which cursor it advances and how long it waits.
   Pure."
  (:require [clojure.string :as str]))

(defn wait-consumer
  "The cursor a wait advances: explicit `consumer`, else DEFAULT-ID, the
   cursor the caller's `ss drain` advances, so a wait never hands over a
   sense the caller already drained. Nil for an explicit consumer that is
   blank or not a string."
  [{:keys [consumer]} default-id]
  (if (some? consumer)
    (when (and (string? consumer) (not (str/blank? consumer)))
      (str/trim consumer))
    default-id))

(def max-seconds
  "The longest `ss wait` blocks, in seconds: below the 120 s at which an MCP
   harness moves a still-running call to the background."
  100)

(def transport-margin-ms
  "How much sooner than `timeout_ms` a wait returns. The host reads a
   top-level `timeout_ms` as its own read deadline for the call, so a wait
   that blocked the full `timeout_ms` would lose the race and the caller would
   get \"Read timed out\" instead of {timeout true}."
  1000)

(defn- param
  "`k` from wire params, keyword- or string-keyed: a param the verb does not
   declare can reach the handler still string-keyed."
  [params k]
  (let [v (get params k)]
    (if (some? v) v (get params (name k)))))

(defn wait-seconds
  "Seconds to wait from `timeout_s`, else (`timeout_ms` - `transport-margin-ms`)
   / 1000 floored at 0, else 30. NaN when the given value does not parse.
   Both keys are read keyword- or string-keyed."
  [params]
  (let [parse      #(try (Double/parseDouble (str %)) (catch Exception _ Double/NaN))
        timeout-s  (param params :timeout_s)
        timeout-ms (param params :timeout_ms)]
    (cond
      (some? timeout-s)  (parse timeout-s)
      (some? timeout-ms) (let [ms (parse timeout-ms)]
                           ;; Out-of-range values keep their size, so the
                           ;; 0..100 s bound still refuses them.
                           (if (or (Double/isNaN ms) (neg? ms) (> ms (* 1000 max-seconds)))
                             (/ ms 1000.0)
                             (/ (max 0.0 (- ms transport-margin-ms)) 1000.0)))
      :else 30.0)))
