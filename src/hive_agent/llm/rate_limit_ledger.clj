;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.rate-limit-ledger
  "Recent HTTP 429s per subscription vendor, so a new spawn on a throttled
   subscription waits or is refused instead of piling one more ling onto it.

   The request FSM (hive-agent.llm.request-fsm) records every 429 it sees,
   keyed by the vendor of the subscription it called (:anthropic, :openai).
   `verdict` reads the ledger for one vendor at one instant: nothing, a
   bounded delay, or a refusal naming when to retry.

   Stratified: `record` and `verdict` are pure over a ledger value and an
   explicit `now`; the defonce atom and the `*now*` clock port are the
   boundary. Tests bind `*now*` or call the pure fns directly.

   an earlier bug report: ~10 lings spawned onto one ChatGPT
   subscription after it had started answering 429, and every one of them
   stalled in backoff."
  (:require [malli.core :as m]))

(def default-cooldown-ms
  "How long after a 429 a vendor counts as throttled, at least. A longer
   provider wait (Retry-After, the FSM's backoff, a quota reset) extends it."
  30000)

(def default-max-delay-ms
  "The longest a spawn is held back before it proceeds. A vendor throttled
   for longer than this refuses the spawn instead."
  10000)

(def ^:dynamic *now*
  "0-arg clock port, epoch ms. Rebound by tests."
  (fn [] (System/currentTimeMillis)))

(defonce ^:private ledger (atom {}))

;;; ------------------------------------------------------------------- pure

(def ExtraUsage
  "What the provider said about extra (pay-per-token) usage on the 429."
  [:enum :enabled :disabled :unknown])

(def Evidence
  "What a 429 said about itself, all optional: the claim it was charged to
   (the provider's representative claim, e.g. \"seven_day\", \"five_hour\"),
   the model the request named, the provider's reset (epoch ms) and the
   extra-usage state. Never a token or a header dump."
  [:map
   [:claim {:optional true} [:maybe :string]]
   [:model {:optional true} [:maybe :string]]
   [:reset-ms {:optional true} [:maybe :int]]
   [:extra-usage {:optional true} [:maybe ExtraUsage]]
   [:account-id {:optional true} [:maybe :string]]])

(def Entry
  [:map [:at :int] [:until :int] [:count :int]
   [:claim {:optional true} :string]
   [:model {:optional true} :string]
   [:reset-ms {:optional true} :int]
   [:extra-usage {:optional true} ExtraUsage]
   [:account-id {:optional true} :string]])

(def Ledger
  [:map-of [:or :keyword [:tuple :keyword :string]] Entry])

(defn- entry-vendor [k]
  (if (vector? k) (first k) k))

(defn- evidence-of
  "The non-nil keys of EVIDENCE an entry keeps."
  [evidence]
  (into {} (filter (comp some? val))
        (select-keys evidence [:claim :model :reset-ms :extra-usage])))

(defn- known-account
  "ACCOUNT-ID when it names an account, else nil."
  [account-id]
  (when (string? account-id) (not-empty account-id)))

(defn record
  "LEDGER with a 429 for VENDOR at NOW (epoch ms). WAIT-MS is what the
   provider or the backoff asked for (nil when unknown); the vendor counts as
   throttled until NOW plus the larger of WAIT-MS and COOLDOWN-MS, and an
   earlier, longer throttle is never shortened. EVIDENCE (see `Evidence`) is
   kept from the 429 that sets the hold: a later 429 whose hold ends sooner
   leaves the earlier 429's claim and model in place, so the entry always
   names the 429 that keeps the gate shut. Pure."
  ([ledger vendor now wait-ms] (record ledger vendor now wait-ms default-cooldown-ms nil))
  ([ledger vendor now wait-ms cooldown-ms] (record ledger vendor now wait-ms cooldown-ms nil))
  ([ledger vendor now wait-ms cooldown-ms evidence]
   (let [account-id (known-account (:account-id evidence))
         k     (if account-id [vendor account-id] vendor)
         hold  (max (long cooldown-ms) (long (or wait-ms 0)))
         prior (get ledger k)
         mine  (+ now hold)
         keep? (and prior (> (long (:until prior)) mine))]
     (assoc ledger k
            (cond-> (merge (if keep? (evidence-of prior) (evidence-of evidence))
                           {:at    now
                            :until (if keep? (long (:until prior)) mine)
                            :count (inc (long (or (:count prior) 0)))})
              account-id (assoc :account-id account-id))))))

(defn- applicable-entry
  "A known account sees its own hold and any unattributed hold. An unknown
   account sees the longest hold for the vendor. Prefer the vendor-wide
   entry on ties."
  [ledger vendor account-id]
  (if account-id
    (let [global (get ledger vendor)
          own    (get ledger [vendor account-id])]
      (if (> (:until own 0) (:until global 0)) own global))
    (reduce-kv (fn [latest k e]
                 (if (and (= vendor (entry-vendor k))
                          (> (:until e) (:until latest 0)))
                   e latest))
               (get ledger vendor) ledger)))

(defn- opens-by
  "What sets the instant an entry's hold ends."
  [{:keys [at until reset-ms]}]
  (cond
    (and reset-ms (> (long reset-ms) (long at)) (>= (long until) (long reset-ms))) :provider-reset
    (> (- (long until) (long at)) default-cooldown-ms) :provider-wait
    :else :cooldown))

(defn- hold-facts
  "What a verdict on VENDOR at NOW says about ENTRY, the 429 that holds the
   gate, whatever the spawn should do about it."
  [{:keys [at until count claim model reset-ms extra-usage] :as entry} vendor now]
  (cond-> {:vendor          vendor
           :last-429-ms-ago (- (long now) (long at))
           :count           count
           :claim           (or claim "unknown")
           :model           (or model "unknown")
           :recorded-at-ms  at
           :opens-at-ms     until
           :opens-by        (opens-by entry)
           :extra-usage     (or extra-usage :unknown)}
    reset-ms (assoc :reset-ms reset-ms)))

(defn verdict
  "What a spawn on VENDOR at NOW should do, given LEDGER:
     nil                       VENDOR saw no 429 recently, or is not known
     {:delay-ms n ...}         throttled for n ms more, n <= MAX-DELAY-MS
     {:retry-after-s s ...}    throttled for longer; refuse, retry in s
   MAX-DELAY-MS is `default-max-delay-ms` when not passed; ACCOUNT-ID, when
   given, narrows the read to one account (see `applicable-entry`).
   Both non-nil answers carry :vendor, :last-429-ms-ago, :count and the
   evidence of the 429 that holds the gate: :claim and :model (\"unknown\"
   when the 429 did not say), :recorded-at-ms, :opens-at-ms (when the gate
   lets a spawn through again), :opens-by (:provider-reset when the provider
   gave a reset, :provider-wait when its wait outlasts the cooldown, else
   :cooldown), :extra-usage (:unknown when not said) and :reset-ms when the
   provider gave one. Pure."
  ([ledger vendor now] (verdict ledger vendor now default-max-delay-ms))
  ([ledger vendor now & [max-delay-ms account-id]]
   (when-let [entry (and vendor (applicable-entry ledger vendor (known-account account-id)))]
     (let [remaining (- (long (:until entry)) (long now))
           facts     (cond-> (hold-facts entry vendor now)
                       (and account-id (:account-id entry)) (assoc :scope :account))]
       (cond
         (<= remaining 0)            nil
         (<= remaining max-delay-ms) (assoc facts :delay-ms remaining)
         :else                       (assoc facts :retry-after-s
                                            (long (Math/ceil (/ remaining 1000.0)))))))))

(defn worst
  "The most restrictive of VERDICTS (nils ignored): any refusal beats any
   delay, a later retry beats an earlier one, a longer delay a shorter. Pure."
  [verdicts]
  (let [vs (remove nil? verdicts)]
    (or (last (sort-by :retry-after-s (filter :retry-after-s vs)))
        (last (sort-by :delay-ms (filter :delay-ms vs))))))

(defn without
  "LEDGER without VENDOR's entries (optionally only entries naming CLAIM).
   Return the longest removed entry for compatibility, or nil. Pure."
  ([ledger vendor] (without ledger vendor nil))
  ([ledger vendor claim]
   (let [matches (filter (fn [[k e]]
                           (and (= vendor (entry-vendor k))
                                (or (nil? claim) (= claim (or (:claim e) "unknown")))))
                         ledger)]
     {:ledger (reduce dissoc ledger (map key matches))
      :removed (some->> matches (map val) (sort-by :until) last)})))

;;; --------------------------------------------------------------- boundary

(defn record-429!
  "Note a 429 from VENDOR's subscription now. WAIT-MS and EVIDENCE as in
   `record`. A nil VENDOR records nothing. The ledger is advisory; a failed
   write must not fail the LLM call that observed the 429."
  ([vendor wait-ms] (record-429! vendor wait-ms nil))
  ([vendor wait-ms evidence]
   (when (keyword? vendor)
     (try (swap! ledger record vendor (*now*) wait-ms default-cooldown-ms evidence)
          (catch Throwable _advisory-ledger-never-fails-the-call nil)))
   nil))

(defn current-verdict
  "`verdict` against the live ledger and clock. Without an account ID the
   read is conservative across the vendor."
  ([vendor] (current-verdict vendor default-max-delay-ms))
  ([vendor max-delay-ms] (current-verdict vendor max-delay-ms nil))
  ([vendor max-delay-ms account-id] (verdict @ledger vendor (*now*) max-delay-ms account-id)))

(defn snapshot
  "The live ledger value."
  []
  @ledger)

(defn operator-clear!
  "OPERATOR ONLY. Lift VENDOR's holds, optionally only entries naming CLAIM.
   Returns the longest entry removed or nil. Deliberately not an
   agent-callable verb: a ling must not lift its own gate."
  ([vendor] (operator-clear! vendor nil))
  ([vendor claim]
   (let [[old _] (swap-vals! ledger #(:ledger (without % vendor claim)))]
     (:removed (without old vendor claim)))))

(defn clear!
  "Forget every recorded 429. For tests."
  []
  (reset! ledger {})
  nil)

(def Verdict
  [:maybe [:map [:vendor :keyword] [:count :int] [:last-429-ms-ago :int]
           [:claim :string] [:model :string]
           [:recorded-at-ms :int] [:opens-at-ms :int]
           [:opens-by [:enum :provider-reset :provider-wait :cooldown]]
           [:extra-usage ExtraUsage]
           [:scope {:optional true} [:= :account]]
           [:reset-ms {:optional true} :int]
           [:delay-ms {:optional true} :int]
           [:retry-after-s {:optional true} :int]]])

(m/=> record
      [:function
       [:=> [:cat Ledger :keyword :int [:maybe :int]] Ledger]
       [:=> [:cat Ledger :keyword :int [:maybe :int] :int] Ledger]
       [:=> [:cat Ledger :keyword :int [:maybe :int] :int [:maybe Evidence]] Ledger]])

(m/=> verdict
      [:function
       [:=> [:cat Ledger [:maybe :keyword] :int] Verdict]
       [:=> [:cat Ledger [:maybe :keyword] :int :int] Verdict]
       [:=> [:cat Ledger [:maybe :keyword] :int :int [:maybe :string]] Verdict]])

(m/=> worst [:=> [:cat [:sequential Verdict]] Verdict])

(m/=> without
      [:function
       [:=> [:cat Ledger [:maybe :keyword]] [:map [:ledger Ledger] [:removed [:maybe Entry]]]]
       [:=> [:cat Ledger [:maybe :keyword] [:maybe :string]]
        [:map [:ledger Ledger] [:removed [:maybe Entry]]]]])

(m/=> record-429!
      [:function
       [:=> [:cat [:maybe :keyword] [:maybe :int]] :nil]
       [:=> [:cat [:maybe :keyword] [:maybe :int] [:maybe Evidence]] :nil]])

(m/=> operator-clear!
      [:function
       [:=> [:cat :keyword] [:maybe Entry]]
       [:=> [:cat :keyword [:maybe :string]] [:maybe Entry]]])

