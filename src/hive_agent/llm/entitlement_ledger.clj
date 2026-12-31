;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.llm.entitlement-ledger
  "The last HTTP 402 (no credit) or 403 (no entitlement) a provider answered,
   per vendor, so a spawn onto that vendor fails at once with the provider's
   own words instead of starting a ling that dies on its first turn.

   an earlier bug report: a spawn with no model routed to Venice,
   returned success, and the ling died at turn 1 with 402 Insufficient
   balance; model=kimi died the same way on 403.

   Stratified like hive-agent.llm.rate-limit-ledger: `record` and `verdict`
   are pure over a ledger value and an explicit `now`; the atom and the
   `*now*` clock port are the boundary. A later success clears the vendor, and
   a hold lapses after `default-hold-ms`, so a topped-up account is not locked
   out for long."
  (:require [clojure.string :as str]))

(def default-hold-ms
  "How long a 402/403 keeps refusing spawns on its vendor."
  (* 15 60 1000))

(def entitlement-statuses #{402 403})

(def max-body-chars 400)

(def ^:dynamic *now* (fn [] (System/currentTimeMillis)))

(defonce ^:private ledger (atom {}))

(defn entitlement-error?
  "True when ERR (a provider Err detail) is a 402 or 403. Pure."
  [err]
  (and (map? err)
       (contains? entitlement-statuses
                  (or (:status err) (get-in err [:evidence :status])))))

(defn- shown [s]
  (when (and (string? s) (not (str/blank? s)))
    (let [s (str/trim s)]
      (if (> (count s) max-body-chars) (subs s 0 max-body-chars) s))))

(defn record
  "LEDGER with the 402/403 ERR for VENDOR at NOW. Keeps the status, the
   provider's message and its body text. Pure."
  [ledger vendor now err]
  (assoc ledger vendor
         (cond-> {:at     now
                  :status (or (:status err) (get-in err [:evidence :status]))}
           (shown (:message err)) (assoc :message (shown (:message err)))
           (shown (:body err))    (assoc :body (shown (:body err)))
           (:model err)           (assoc :model (str (:model err))))))

(defn verdict
  "The recorded 402/403 of VENDOR when still within HOLD-MS of NOW, else nil. Pure."
  ([ledger vendor now] (verdict ledger vendor now default-hold-ms))
  ([ledger vendor now hold-ms]
   (when-let [{:keys [at] :as e} (get ledger vendor)]
     (when (< (- (long now) (long at)) (long hold-ms))
       e))))

(defn record!
  "Note a 402/403 ERR for VENDOR now. Never throws: advisory."
  [vendor err]
  (when (and (keyword? vendor) (entitlement-error? err))
    (try (swap! ledger record vendor (*now*) err)
         (catch Throwable _advisory nil)))
  nil)

(defn clear-vendor!
  "Forget VENDOR's entry (a call just succeeded). Never throws."
  [vendor]
  (when (and (keyword? vendor) (contains? @ledger vendor))
    (try (swap! ledger dissoc vendor) (catch Throwable _advisory nil)))
  nil)

(defn current-verdict
  "`verdict` for VENDOR against the live ledger and clock."
  [vendor]
  (when vendor (verdict @ledger vendor (*now*))))

(defn clear!
  "Forget every entry. For tests."
  []
  (reset! ledger {})
  nil)
