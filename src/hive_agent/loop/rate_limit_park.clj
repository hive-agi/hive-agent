;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.rate-limit-park
  "What a ling does when its LLM provider keeps answering HTTP 429. Pure.

   The recovery railway (hive-agent.llm.resilience) retries a rate-limited
   call a few times over seconds. A subscription quota window lasts far
   longer (an earlier bug report: ChatGPT 429s for hours), so a
   ling used to spend its retries and die with variant=error, and every
   coordinator had to respawn it by hand. Now a 429 the retries could not
   outlast, or one that names a retry-after / reset / quota claim, PARKS the
   run: it ends :parked on an awaiter whose deadline is the reset time (or a
   bounded default), and the await mechanism resumes it at its chat-point
   tip when that deadline passes.

     decide         error + retry state + now -> :continue | :park | :fail
     park-request   the await create request a :park decision becomes
     sense-step     one rate-limited sense per ling per outage, not one per
                    retry

   The effects (the await registry, the park cell, the shout port) live at
   the boundary, hive-agent.loop.bb-agentic."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Policy
;; =============================================================================

(def default-opts
  "Park bounds. :default-park-ms is the wait when the provider named no reset
   time; every park is clamped to [:min-park-ms, :max-park-ms], so a bogus
   reset can neither spin the ling nor strand it for days."
  {:default-park-ms (* 15 60 1000)
   :min-park-ms     (* 60 1000)
   :max-park-ms     (* 6 60 60 1000)
   :stagger-window-ms (* 10 60 1000)})

(defn- status-of [err]
  (let [s (or (:status err) (get-in err [:evidence :status]))]
    (when (integer? s) (long s))))

(defn rate-limited?
  "True when the error map `err` (a provider call's Err detail) is a rate
   limit: the railway's :rate-limited rail or class, :error/type
   :rate-limited, or HTTP 429."
  [err]
  (boolean
   (and (map? err)
        (or (= :rate-limited (:recovery/rail err))
            (= :rate-limited (:recovery/class err))
            (= :rate-limited (:error/type err))
            (= 429 (status-of err))))))

(defn- reset-ms
  "The reset instant `err` names, as epoch ms: :reset in epoch seconds (the
   Anthropic unified headers) or already in ms."
  [err]
  (let [r (or (:reset err) (get-in err [:evidence :reset]))]
    (when (and (number? r) (pos? r))
      (let [r (long r)] (if (> r 100000000000) r (* 1000 r))))))

(defn- retry-after-ms [err]
  (let [ra (or (:retry-after-ms err) (get-in err [:evidence :retry-after-ms]))]
    (when (and (number? ra) (pos? ra)) (long ra))))

(defn quota-signal?
  "True when `err` carries a provider signal that the limit is a window, not
   a blip: a Retry-After, a reset time, or a quota claim."
  [err]
  (boolean (or (retry-after-ms err) (reset-ms err)
               (not (str/blank? (str (or (:claim err) (get-in err [:evidence :claim]) "")))))))

(defn park-until
  "The epoch ms a rate-limited run should wake at, as of `now`: the
   provider's reset time, else now + its Retry-After, else now + the
   default; clamped to [now + min, now + max]."
  [err now opts]
  (let [{:keys [default-park-ms min-park-ms max-park-ms]} (merge default-opts opts)
        now    (long now)
        wanted (or (reset-ms err)
                   (some->> (retry-after-ms err) (+ now))
                   (+ now (long default-park-ms)))]
    (-> wanted (max (+ now (long min-park-ms))) (min (+ now (long max-park-ms))))))

(defn decide
  "The pure decision for one failed LLM call.

   `err`         the call's Err detail (status, rail, retry-after, reset, claim)
   `retry-state` {:attempt n :max-retries m :exhausted? bool}: how far the
                 retries got. :exhausted? true says the railway is done with
                 this call (its budget is spent, or it failed fast).
   `now`         epoch ms
   `opts`        park bounds (default-opts)

   Answers one of
     {:decision :fail}                              not a rate limit
     {:decision :continue}                          a 429 still inside the
                                                    retry budget, no window
     {:decision :park :until ms :wait-ms ms :why kw} a quota window
                                                    (:why :quota-signal) or a
                                                    429 that outlasted the
                                                    retries (:why :exhausted)"
  ([err retry-state now] (decide err retry-state now nil))
  ([err {:keys [attempt max-retries exhausted?]} now opts]
   (cond
     (not (rate-limited? err))
     {:decision :fail}

     (or (quota-signal? err)
         exhausted?
         (and attempt max-retries (>= (long attempt) (long max-retries))))
     (let [until (park-until err now opts)]
       {:decision :park
        :until    until
        :wait-ms  (- until (long now))
        :why      (if (quota-signal? err) :quota-signal :exhausted)})

     :else
     {:decision :continue})))

;; =============================================================================
;; The await request a park becomes
;; =============================================================================

(defn- text [v]
  (when (some? v)
    (let [s (if (keyword? v) (name v) (str v))]
      (when-not (str/blank? s) s))))

(defn resume-prompt
  "The continuation the woken run reads: why it stopped and that it may go on."
  [{:keys [until why]} err]
  (str "[RATE_LIMIT_RESUMED] Your LLM provider answered HTTP 429"
       (when-let [p (text (:provider err))] (str " (" p ")"))
       (if (= :quota-signal why)
         " with a quota window; its reset time"
         " past the retry budget; the default wait")
       " (" until " epoch ms) was the original wake target. Continue your task from where you stopped."))

(defn stagger-ms
  "A deterministic wake offset in [0, window) ms for ling `ling`: the same id
   always gets the same offset and different ids spread across the window,
   so the lings one 429 burst parked do not all wake in the same instant and
   hit the provider together. `window` <= 0 means no stagger. Pure."
  [ling window]
  (let [w (long (or window 0))]
    (if (and (pos? w) (some? ling))
      (long (mod (Math/abs (long (hash (str ling)))) w))
      0)))

(defn stagger-window
  "The stagger window for a park of `decision`: at most HALF its wait
   (:wait-ms). The jitter spreads a burst; it must not multiply the wait the
   provider named. A 45 s Retry-After clamps to the 1 min park and wakes at
   60..90 s, not 60..660 s — the uncapped 10 min window turned a 1 min park
   into almost the 15 min default rate-limit-park exists to avoid.
   A `window` <= 0 means no stagger; a decision that names no positive wait
   leaves `window` as given. Pure."
  [decision window]
  (let [w (long (or window 0))
        wait (:wait-ms decision)
        half (when (and (number? wait) (pos? wait)) (quot (long wait) 2))]
    (if half (long (min w half)) w)))

(defn park-request
  "The await registry create request for a :park `decision` of the ling
   `ling` {:agent-id :cwd :model :provider :project-id :parent-id :grant
   :spawned-by}: a :hive-agent-run owner (its :run-id is bound when the
   :parked exit arms it), a :manual subscription addressed to the ling (so only
   a fire naming it, or the deadline, wakes it), and the deadline the decision
   names plus this ling's stagger (`stagger-ms`), capped by `stagger-window` to
   half that wait so the jitter spreads a burst without multiplying the wait the
   provider named (the window is :stagger-window-ms of `opts`, default-opts).
   :grant (nil: no limit) and :spawned-by are the ling's bounds
   (hive-agent.loop.run-bounds), which its successor is spawned with.
   The provider's retry-after and the decision's wake time
   are recorded on the owner snapshot (:retry-after-ms, :park-until-ms,
   :park-why) so the awaiter shows when and why it will wake.
   nil when the ling has no id or no cwd: nothing could resume it."
  ([decision err ling] (park-request decision err ling nil))
  ([decision err {:keys [agent-id cwd model provider project-id parent-id grant spawned-by]} opts]
   (let [ling (text agent-id) dir (text cwd)
         window (:stagger-window-ms (merge default-opts opts))]
     (when (and ling dir (= :park (:decision decision)))
       {:owner        (cond-> {:kind :hive-agent-run :ling-id ling :cwd dir}
                        (text model)      (assoc :model (text model))
                        (text provider)   (assoc :provider (text provider))
                        (text project-id) (assoc :project-id (text project-id))
                        (text parent-id)  (assoc :parent (text parent-id))
                        grant             (assoc :grant grant)
                        (text spawned-by) (assoc :spawned-by (text spawned-by))
                        (retry-after-ms err) (assoc :retry-after-ms (retry-after-ms err))
                        (:rate-limit/account err) (assoc :rate-limit/account (:rate-limit/account err))
                        (:until decision) (assoc :park-until-ms (long (:until decision)))
                        (:why decision)   (assoc :park-why (name (:why decision))))
        :subscription {:type :manual :filter {:to ling}}
        :deadline     (+ (long (:until decision))
                         (stagger-ms ling (stagger-window decision window)))
        :prompt       (resume-prompt decision err)}))))

(m/=> stagger-window [:=> [:cat :map [:maybe :int]] :int])

(defn- known-account-id? [id]
  (and (string? id) (not (str/blank? id))))

(defn switch-wake?
  "A confirmed different eligible account can wake an armed rate-limit park
   before its deadline. Unknown identities and vendor-wide or new-account
   holds never qualify. Pure; `hold` is the selected account's verdict."
  [awaiter current-id hold now]
  (let [{:keys [vendor id]} (get-in awaiter [:owner :rate-limit/account])]
    (boolean (and (= :armed (:status awaiter))
                  (keyword? vendor) (known-account-id? id)
                  (known-account-id? current-id)
                  (not= id current-id) (nil? hold)
                  (number? (:deadline awaiter)) (< now (:deadline awaiter))))))

(defn park-reason
  "The one line the park cell and the exit carry."
  [{:keys [until wait-ms why]}]
  (str "rate-limited (HTTP 429, " (name why) "): parked until " until
       " (" (quot (long wait-ms) 1000) " s)"))

;; =============================================================================
;; One rate-limited sense per outage
;; =============================================================================

(defn rate-limit-notice?
  "True when a backoff-port notice reads as a rate-limited sense
   (hive-agent.sixth-sense.classes/rate-limited?): the request FSM's 429
   backoff line, or the concurrency gate's queued line."
  [notice]
  (boolean (and (map? notice)
                (or (:rate-limited? notice)
                    (= :llm/queued (:reason notice))
                    (and (= :llm/backoff (:reason notice)) (= 429 (:status notice)))))))

(defn sense-step
  "Fold one backoff `notice` into the run's outage `episode` (nil: none open).
   Answers {:emit? bool :episode e'}. The first rate-limit notice of an
   outage opens the episode and is emitted; every later one in the same
   outage is suppressed. Any other notice passes through. A successful call
   closes the episode (`end-episode`), so the next outage is heard once."
  [episode notice]
  (if (rate-limit-notice? notice)
    (if episode
      {:emit? false :episode (update episode :suppressed (fnil inc 0))}
      {:emit? true :episode {:opened (:attempt notice) :suppressed 0}})
    {:emit? true :episode episode}))

(defn end-episode
  "The episode after a call that got an answer: closed."
  [_episode]
  nil)

;; =============================================================================
;; Contracts
;; =============================================================================

(def RetryState
  [:map
   [:attempt {:optional true} [:maybe :int]]
   [:max-retries {:optional true} [:maybe :int]]
   [:exhausted? {:optional true} [:maybe :boolean]]])

(def Decision
  [:or
   [:map [:decision [:= :fail]]]
   [:map [:decision [:= :continue]]]
   [:map [:decision [:= :park]] [:until :int] [:wait-ms :int] [:why :keyword]]])

(m/=> rate-limited? [:=> [:cat :any] :boolean])
(m/=> quota-signal? [:=> [:cat :map] :boolean])
(m/=> decide [:function
              [:=> [:cat [:maybe :map] RetryState :int] Decision]
              [:=> [:cat [:maybe :map] RetryState :int [:maybe :map]] Decision]])
(m/=> park-request [:function
                    [:=> [:cat :map [:maybe :map] :map] [:maybe :map]]
                    [:=> [:cat :map [:maybe :map] :map [:maybe :map]] [:maybe :map]]])
(m/=> stagger-ms [:=> [:cat :any [:maybe :int]] :int])
(m/=> sense-step [:=> [:cat [:maybe :map] :any] [:map [:emit? :boolean]]])
