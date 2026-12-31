(ns hive-agent.cost
  "Cost value-object + ICostMeter protocol (smell #2 fix).

   Domain:
     - Cost: immutable record, Comparable, monoid (zero + combine).
     - ICostMeter: polymorphic usage→Cost parser per provider.
     - OpenRouterMeter: OpenAI-shaped usage. USD from (:usage (:cost resp))
       when the provider reports it (OpenRouter), else from the Venice list
       price table (resources/hive_agent/pricing/venice.edn) for the model
       id, else UNPRICED: the call counts in :unpriced-calls and `usd` answers
       nil. An unknown model is never priced at 0. The cache split is read
       from OpenAI's prompt_tokens_details.cached_tokens or DeepSeek's native
       prompt_cache_hit_tokens.
     - AnthropicMeter: parses cache_creation/cache_read/input/output tokens
       against a per-model pricing table.
     - make-guarded-cost-ref: wraps cost state in hive-dsl.bounded-atom
       with non-negative + max-cost-usd invariants.

   Replaces the hardcoded $0.000001/token estimate in loop/core.clj."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.bounded-atom :as ba]
            [malli.core :as m]))

;; =============================================================================
;; Cost value object
;; =============================================================================

(defrecord Cost
  [^double total-usd
   ^long   prompt-tokens
   ^long   completion-tokens
   ^long   cache-creation-tokens
   ^long   cache-read-tokens
   ;; Not primitive: a map->Cost from a pre-existing five-field map leaves it
   ;; nil, which every reader treats as 0 (n0).
   unpriced-calls]
  Comparable
  (compareTo [_ other]
    (compare (double total-usd) (double (:total-usd other)))))

(def zero
  "Monoid identity element."
  (->Cost 0.0 0 0 0 0 0))

(defn cost?
  [x]
  (instance? Cost x))

(m/=> cost? [:=> [:cat :any] :boolean])

(defn ->cost
  "Construct Cost with defaults. Accepts partial map."
  [{:keys [total-usd prompt-tokens completion-tokens
           cache-creation-tokens cache-read-tokens unpriced-calls]
    :or {total-usd 0.0 prompt-tokens 0 completion-tokens 0
         cache-creation-tokens 0 cache-read-tokens 0 unpriced-calls 0}}]
  (->Cost (double total-usd)
          (long prompt-tokens)
          (long completion-tokens)
          (long cache-creation-tokens)
          (long cache-read-tokens)
          (long unpriced-calls)))

(defn- n0 [x] (long (or x 0)))

(defn usd
  "The USD a Cost (or a cost-atom map) stands for, or nil when any call in it
   was UNPRICED: a model with no known price and no provider-reported cost.
   :total-usd alone is then only the priced part, a lower bound, so it is
   not answered as the cost."
  [c]
  (when (and c (zero? (n0 (:unpriced-calls c))))
    (double (or (:total-usd c) (:total-cost-usd c) 0.0))))

(defn cache-split
  "The token split of a Cost (or a cost-atom map with the same token keys):
   {:prompt-tokens :completion-tokens :cache-read-tokens :cache-write-tokens
    :fresh-input-tokens}, fresh = prompt - cache read - cache write."
  [c]
  (let [pt (n0 (:prompt-tokens c))
        cr (n0 (:cache-read-tokens c))
        cw (n0 (:cache-creation-tokens c))]
    {:prompt-tokens      pt
     :completion-tokens  (n0 (:completion-tokens c))
     :cache-read-tokens  cr
     :cache-write-tokens cw
     :fresh-input-tokens (max 0 (- pt cr cw))}))

(defn fold-totals
  "Pure: the run's cost-atom map TOTALS with the Cost DELTA of one call added
   (the shape hive-agent.loop.hooks/accumulate-cost! keeps: :total-cost-usd
   plus token counts and :unpriced-calls). MODEL, when given, is kept as the
   last model metered."
  ([totals delta] (fold-totals totals delta nil))
  ([totals delta model]
   (cond-> (-> (or totals {})
               (update :total-cost-usd        (fnil + 0.0) (double (or (:total-usd delta) 0.0)))
               (update :prompt-tokens         (fnil + 0) (n0 (:prompt-tokens delta)))
               (update :completion-tokens     (fnil + 0) (n0 (:completion-tokens delta)))
               (update :cache-creation-tokens (fnil + 0) (n0 (:cache-creation-tokens delta)))
               (update :cache-read-tokens     (fnil + 0) (n0 (:cache-read-tokens delta)))
               (update :unpriced-calls        (fnil + 0) (n0 (:unpriced-calls delta))))
     model (assoc :model (str model)))))

(def ^:private token-keys
  [:prompt-tokens :completion-tokens :cache-creation-tokens :cache-read-tokens :unpriced-calls])

(defn cost-event-payload
  "The :budget/cost-accumulated payload of one turn, from the run's cost-atom
   map before (PREV, nil on the first turn) and after (NOW) the turn was
   metered. Pure.

   :total-usd is (usd NOW): nil once any call of the run was unpriced.
   :delta-usd is this turn's USD, nil when this turn was unpriced.
   The run's token split rides as :prompt-tokens :completion-tokens
   :cache-read-tokens :cache-write-tokens :fresh-input-tokens, the turn's own
   as :delta-tokens, and :unpriced-calls counts the run's unpriced calls."
  [agent-id turn prev now]
  (let [prev  (or prev {})
        now   (or now {})
        delta (into {} (map (fn [k] [k (max 0 (- (n0 (get now k)) (n0 (get prev k))))]))
                    token-keys)
        split (cache-split now)]
    (merge {:agent-id       agent-id
            :turn           turn
            :total-usd      (usd now)
            :delta-usd      (when (zero? (n0 (:unpriced-calls delta)))
                              (max 0.0 (- (double (or (:total-cost-usd now) 0.0))
                                          (double (or (:total-cost-usd prev) 0.0)))))
            :tokens         (+ (:prompt-tokens split) (:completion-tokens split))
            :unpriced-calls (n0 (:unpriced-calls now))
            :delta-tokens   (cache-split delta)}
           split
           (when-let [model (:model now)] {:model model}))))

;; =============================================================================
;; Value schemas (malli) — every one generates
;; =============================================================================

(def ^:private Usd
  "A USD amount as callers pass it: any number."
  [number? {:gen/schema [:double {:min 0.0 :max 1000.0 :gen/NaN? false :gen/infinite? false}]}])

(def ^:private TokenCount
  "A token count as callers pass it: any number (coerced with `long`)."
  [number? {:gen/schema [:int {:min 0 :max 1000000}]}])

(def ^:private CostInput
  "The partial map `->cost` accepts; absent keys default to zero."
  [:maybe [:map
           [:total-usd {:optional true} Usd]
           [:prompt-tokens {:optional true} TokenCount]
           [:completion-tokens {:optional true} TokenCount]
           [:cache-creation-tokens {:optional true} TokenCount]
           [:cache-read-tokens {:optional true} TokenCount]
           [:unpriced-calls {:optional true} TokenCount]]])

(def ^:private CostLike
  "Anything `combine` / `non-negative?` read: a map carrying the five fields."
  [:map
   [:total-usd Usd]
   [:prompt-tokens TokenCount]
   [:completion-tokens TokenCount]
   [:cache-creation-tokens TokenCount]
   [:cache-read-tokens TokenCount]
   [:unpriced-calls {:optional true} [:maybe TokenCount]]])

(def ^:private CostSchema
  "A Cost record: double USD, long token counts."
  [:and {:gen/schema CostLike :gen/fmap ->cost}
   [:fn {:error/message "a hive-agent.cost.Cost record"} cost?]
   [:map
    [:total-usd double?]
    [:prompt-tokens int?]
    [:completion-tokens int?]
    [:cache-creation-tokens int?]
    [:cache-read-tokens int?]
    [:unpriced-calls [:maybe int?]]]])

(m/=> ->cost [:=> [:cat CostInput] CostSchema])

(defn combine
  "Monoid append — sums each component. Associative + identity=zero."
  ([] zero)
  ([a] a)
  ([a b]
   (->Cost (+ (double (:total-usd a)) (double (:total-usd b)))
           (+ (long (:prompt-tokens a)) (long (:prompt-tokens b)))
           (+ (long (:completion-tokens a)) (long (:completion-tokens b)))
           (+ (long (:cache-creation-tokens a)) (long (:cache-creation-tokens b)))
           (+ (long (:cache-read-tokens a)) (long (:cache-read-tokens b)))
           (+ (n0 (:unpriced-calls a)) (n0 (:unpriced-calls b)))))
  ([a b & more]
   (reduce combine (combine a b) more)))

(m/=> combine
  [:function
   [:=> [:cat] CostSchema]
   [:=> [:cat CostLike] CostLike]
   [:=> [:cat CostLike CostLike] CostSchema]
   [:=> [:cat CostLike CostLike [:+ CostLike]] CostSchema]])

(defn non-negative?
  "Invariant: no field below zero."
  [^Cost c]
  (and (>= (double (:total-usd c)) 0.0)
       (>= (long (:prompt-tokens c)) 0)
       (>= (long (:completion-tokens c)) 0)
       (>= (long (:cache-creation-tokens c)) 0)
       (>= (long (:cache-read-tokens c)) 0)
       (>= (n0 (:unpriced-calls c)) 0)))

(m/=> non-negative? [:=> [:cat CostLike] :boolean])

;; =============================================================================
;; ICostMeter protocol
;; =============================================================================

(defprotocol ICostMeter
  "Parse a provider response → Cost delta. Pure. Must never mutate."
  (meter-from-usage [this response]
    "Return a Cost record computed from response :usage / :cost fields."))

;; =============================================================================
;; Venice list prices — model-id keyed; an unknown model is unpriced, never 0
;; =============================================================================

(def venice-pricing-resource
  "Classpath resource holding the Venice list price table."
  "hive_agent/pricing/venice.edn")

(def venice-pricing
  "{model-id {:input :output :cache-read? :cache-write?}}: USD per 1M tokens,
   Venice list prices keyed by EXACT Venice model id. Loaded once; a missing
   or unreadable resource is an empty table, so every model is unpriced."
  (delay
    (try
      (or (some-> (io/resource venice-pricing-resource) slurp edn/read-string :models)
          {})
      (catch Throwable _ {}))))

(defn- bare-model-id
  "MODEL without a `provider:` routing prefix (venice:deepseek-v4-1-flash)."
  [model]
  (when (string? model)
    (let [m (str/trim model)
          i (str/index-of m ":")]
      (if (and i (pos? i) (not (str/includes? (subs m 0 i) "/")))
        (subs m (inc i))
        m))))

(def ^:private direct-pricing
  (delay (or (some-> (io/resource "hive_agent/pricing/direct.edn") slurp edn/read-string) {})))

(defn price-for
  "USD per million tokens for an exact model id on the serving provider.
   A nil provider retains the legacy Venice lookup. Unknown prices are nil."
  ([model] (price-for nil model))
  ([provider model]
   (when-let [id (bare-model-id model)]
     (case (some-> provider name str/lower-case)
       (nil "venice") (get @venice-pricing id)
       ("openai" "chatgpt" "codex") (get-in @direct-pricing [:openai id])
       ("google" "gemini" "gemini-openai-shim" "agy") (get-in @direct-pricing [:google id])
       ("anthropic" "claude") (get-in @direct-pricing [:anthropic id])
       nil))))

(defn usage-cache-read
  "Prompt-cache-hit tokens of an OpenAI-shaped USAGE: OpenAI's
   prompt_tokens_details.cached_tokens, DeepSeek's native
   prompt_cache_hit_tokens, or a carried-through Anthropic
   cache_read_input_tokens. 0 when none is reported."
  [usage]
  (n0 (or (get-in usage [:prompt_tokens_details :cached_tokens])
          (:prompt_cache_hit_tokens usage)
          (:cache_read_input_tokens usage))))

(defn usage-prompt-tokens
  "The whole prompt of an OpenAI-shaped USAGE. DeepSeek reports
   prompt_cache_hit_tokens + prompt_cache_miss_tokens = prompt_tokens; when
   prompt_tokens is absent the two are summed."
  [usage]
  (n0 (or (:prompt_tokens usage)
          (when (or (:prompt_cache_hit_tokens usage) (:prompt_cache_miss_tokens usage))
            (+ (n0 (:prompt_cache_hit_tokens usage))
               (n0 (:prompt_cache_miss_tokens usage)))))))

(defn compute-listed-usd
  "Pure: USD of one call at PRICING (per 1M). Cache reads bill at :cache-read,
   cache writes at :cache-write, each falling back to :input when the model
   lists no cache price; the rest of the prompt bills at :input."
  [pricing prompt-tokens completion-tokens cache-write-tokens cache-read-tokens]
  (let [pm    (fn [n price] (/ (* (double n) (double price)) 1.0e6))
        in    (:input pricing)
        fresh (max 0 (- (long prompt-tokens) (long cache-read-tokens) (long cache-write-tokens)))]
    (+ (pm fresh in)
       (pm cache-read-tokens (or (:cache-read pricing) in))
       (pm cache-write-tokens (or (:cache-write pricing) in))
       (pm completion-tokens (:output pricing)))))

;; =============================================================================
;; OpenRouter meter — OpenAI-shaped usage: native :cost, else list price
;; =============================================================================

(defrecord OpenRouterMeter []
  ICostMeter
  (meter-from-usage [_ response]
    (let [usage   (or (:usage response) {})
          pt      (usage-prompt-tokens usage)
          ct      (n0 (:completion_tokens usage))
          cr      (usage-cache-read usage)
          cw      (n0 (:cache_creation_input_tokens usage))
          native  (:cost usage)
          price   (when-not (number? native)
                    (price-for (:provider response) (:model response)))]
      (cond
        ;; OpenRouter returns true USD cost in :usage.cost: authoritative.
        (number? native)    (->Cost (double native) pt ct cw cr 0)
        price               (->Cost (compute-listed-usd price pt ct cw cr) pt ct cw cr 0)
        ;; Tokens spent on a model with no known price: unpriced, never $0.
        (pos? (+ pt ct))    (->Cost 0.0 pt ct cw cr 1)
        :else               (->Cost 0.0 pt ct cw cr 0)))))

(defn openrouter-meter
  []
  (->OpenRouterMeter))

;; =============================================================================
;; Anthropic meter — computes USD from token counts × model pricing
;; =============================================================================

;; Prices in USD per 1M tokens. Source: anthropic.com/pricing (2026-04).
;; input = regular, cache-write = 25% markup, cache-read = 10% of input,
;; output = completion price.
(def ^:private default-pricing
  {:input 3.00 :output 15.00 :cache-write 3.75 :cache-read 0.30})

(def model-pricing
  "Per-1M-token USD prices keyed by model substring match."
  {"claude-opus-4"     {:input 15.00 :output 75.00 :cache-write 18.75 :cache-read 1.50}
   "claude-sonnet-4"   {:input  3.00 :output 15.00 :cache-write  3.75 :cache-read 0.30}
   "claude-haiku-4"    {:input  0.80 :output  4.00 :cache-write  1.00 :cache-read 0.08}
   "claude-3-5-sonnet" {:input  3.00 :output 15.00 :cache-write  3.75 :cache-read 0.30}
   "claude-3-5-haiku"  {:input  0.80 :output  4.00 :cache-write  1.00 :cache-read 0.08}
   "claude-3-opus"     {:input 15.00 :output 75.00 :cache-write 18.75 :cache-read 1.50}})

(defn resolve-pricing
  "Prefer direct Anthropic list pricing, then historical family and default rates."
  [model-id]
  (let [listed @direct-pricing
        match (fn [rows] (some (fn [[id price]]
                                 (when (and model-id (str/includes? model-id id)) price))
                               (sort-by (comp - count key) rows)))]
    (if-let [price (match (:anthropic listed))]
      ;; Use the same five-minute cache-write markup as the legacy table.
      (assoc price :cache-write (* 1.25 (:input price)))
      (or (match model-pricing) default-pricing))))

(def ^:private Pricing
  "Per-1M-token USD prices."
  [:map [:input Usd] [:output Usd] [:cache-write Usd] [:cache-read Usd]])

(m/=> resolve-pricing [:=> [:cat [:maybe :string]] Pricing])

(defn compute-anthropic-usd
  "Pure: (tokens × price) / 1M → USD. Exposed for tests."
  [pricing input-tokens output-tokens cache-write-tokens cache-read-tokens]
  (let [per-million (fn [n price] (/ (* (double n) (double price)) 1.0e6))]
    (+ (per-million input-tokens       (:input       pricing))
       (per-million output-tokens      (:output      pricing))
       (per-million cache-write-tokens (:cache-write pricing))
       (per-million cache-read-tokens  (:cache-read  pricing)))))

(m/=> usd [:=> [:cat [:maybe :map]] [:maybe double?]])

(m/=> cache-split [:=> [:cat [:maybe :map]] [:map-of :keyword int?]])

(m/=> price-for
  [:function
   [:=> [:cat :any] [:maybe [:map [:input Usd] [:output Usd]]]]
   [:=> [:cat :any :any] [:maybe [:map [:input Usd] [:output Usd]]]]])

(m/=> compute-listed-usd
  [:=> [:cat [:map [:input Usd] [:output Usd]] TokenCount TokenCount TokenCount TokenCount] double?])

(m/=> compute-anthropic-usd
  [:=> [:cat Pricing TokenCount TokenCount TokenCount TokenCount] double?])

(def ^:private CostTotals
  "The run's cost-atom map as `fold-totals` keeps it and `cost-event-payload`
   reads it: :total-cost-usd plus the token counts, every key optional."
  [:maybe [:map
           [:total-cost-usd {:optional true} [:maybe Usd]]
           [:prompt-tokens {:optional true} [:maybe TokenCount]]
           [:completion-tokens {:optional true} [:maybe TokenCount]]
           [:cache-creation-tokens {:optional true} [:maybe TokenCount]]
           [:cache-read-tokens {:optional true} [:maybe TokenCount]]
           [:unpriced-calls {:optional true} [:maybe TokenCount]]
           [:model {:optional true} [:maybe :string]]]])

(def ^:private OpenAIUsage
  "An OpenAI-shaped :usage map, DeepSeek's native cache fields included."
  [:maybe [:map
           [:prompt_tokens {:optional true} [:maybe TokenCount]]
           [:prompt_cache_hit_tokens {:optional true} [:maybe TokenCount]]
           [:prompt_cache_miss_tokens {:optional true} [:maybe TokenCount]]
           [:cache_read_input_tokens {:optional true} [:maybe TokenCount]]
           [:prompt_tokens_details {:optional true}
            [:maybe [:map [:cached_tokens {:optional true} [:maybe TokenCount]]]]]]])

(m/=> usage-cache-read [:=> [:cat OpenAIUsage] int?])

(m/=> usage-prompt-tokens [:=> [:cat OpenAIUsage] int?])

(m/=> fold-totals
  [:function
   [:=> [:cat CostTotals [:maybe CostInput]] :map]
   [:=> [:cat CostTotals [:maybe CostInput] :any] :map]])

(m/=> cost-event-payload
  [:=> [:cat :any :any CostTotals CostTotals]
   [:map
    [:total-usd [:maybe double?]]
    [:delta-usd [:maybe double?]]
    [:tokens int?]
    [:unpriced-calls int?]
    [:delta-tokens [:map-of :keyword int?]]]])

(defrecord AnthropicMeter []
  ICostMeter
  (meter-from-usage [_ response]
    (let [usage   (or (:usage response) {})
          model   (:model response)
          pricing (resolve-pricing model)
          cw      (long (or (:cache_creation_input_tokens usage) 0))
          cr      (long (or (:cache_read_input_tokens usage)     0))
          inp     (long (or (:input_tokens usage)
                            (max 0 (- (long (or (:prompt_tokens usage) 0)) cw cr))))
          outp    (long (or (:output_tokens usage) (:completion_tokens usage) 0))
          usd     (compute-anthropic-usd pricing inp outp cw cr)]
      (->Cost usd
              (+ inp cw cr) ;; prompt-side tokens
              outp
              cw
              cr
              0))))

(defn anthropic-meter
  []
  (->AnthropicMeter))

(def ^:private Meter
  "An ICostMeter implementation."
  [:fn {:error/message "an ICostMeter"
        :gen/schema    [:enum :openrouter :anthropic]
        :gen/fmap      #(if (= :anthropic %) (anthropic-meter) (openrouter-meter))}
   #(satisfies? ICostMeter %)])

(def ^:private Usage
  "The :usage block of an OpenRouter or Anthropic response, as the meters read it."
  [:map
   [:cost {:optional true} [:maybe Usd]]
   [:prompt_tokens {:optional true} [:maybe TokenCount]]
   [:completion_tokens {:optional true} [:maybe TokenCount]]
   [:prompt_tokens_details {:optional true} [:maybe [:map [:cached_tokens {:optional true} [:maybe TokenCount]]]]]
   [:prompt_cache_hit_tokens {:optional true} [:maybe TokenCount]]
   [:prompt_cache_miss_tokens {:optional true} [:maybe TokenCount]]
   [:input_tokens {:optional true} [:maybe TokenCount]]
   [:output_tokens {:optional true} [:maybe TokenCount]]
   [:cache_creation_input_tokens {:optional true} [:maybe TokenCount]]
   [:cache_read_input_tokens {:optional true} [:maybe TokenCount]]])

(def ^:private Response
  "An LLM provider response as the meters read it: :usage and :model."
  [:maybe [:map
           [:usage {:optional true} [:maybe Usage]]
           [:model {:optional true} [:maybe :string]]
           [:provider {:optional true} :any]]])

(m/=> openrouter-meter [:=> [:cat] Meter])

(m/=> anthropic-meter [:=> [:cat] Meter])

;; =============================================================================
;; Meter dispatch — provider detection from response shape
;; =============================================================================

(defn detect-meter
  "Heuristic: OpenRouter has :usage.cost; Anthropic has cache_creation_input_tokens
   or lacks :cost. Falls back to OpenRouter for neutral responses."
  [response]
  (let [usage (:usage response)]
    (cond
      (contains? usage :cache_creation_input_tokens) (anthropic-meter)
      (contains? usage :cost)                        (openrouter-meter)
      :else                                          (openrouter-meter))))

(m/=> detect-meter [:=> [:cat Response] Meter])

(defn meter-response
  "Dispatch via detect-meter unless explicit meter supplied."
  ([response]       (meter-response (detect-meter response) response))
  ([meter response] (meter-from-usage meter response)))

(m/=> meter-response
  [:function
   [:=> [:cat Response] CostSchema]
   [:=> [:cat Meter Response] CostSchema]])

;; =============================================================================
;; Guarded cost ref — bounded-atom wrap with invariants
;; =============================================================================

(def ^:private state-key :state)

(defn make-guarded-cost-ref
  "Create a cost ref backed by hive-dsl.bounded-atom.

   opts:
     :max-cost-usd  — hard cap; bump! throws :budget-exceeded when crossed.
     :name          — observability tag.

   Returns an opaque map — use via cost-snapshot / bump-cost! only."
  ([] (make-guarded-cost-ref {}))
  ([{:keys [max-cost-usd name] :or {name "cost-ref"}}]
   (let [batom (ba/bounded-atom {:max-entries 1
                                 :eviction-policy :fifo
                                 :name name})]
     (ba/bput! batom state-key zero)
     {:batom         batom
      :max-cost-usd  max-cost-usd
      :name          name})))

(def ^:private CostRefOpts
  "Options of `make-guarded-cost-ref`."
  [:maybe [:map
           [:max-cost-usd {:optional true} [:maybe Usd]]
           [:name {:optional true} :string]]])

(def ^:private CostRef
  "The opaque guarded cost ref: a bounded-atom plus its cap and name."
  [:map {:gen/schema CostRefOpts :gen/fmap make-guarded-cost-ref}
   [:batom :map]
   [:max-cost-usd [:maybe Usd]]
   [:name [:maybe :string]]])

(m/=> make-guarded-cost-ref
  [:function
   [:=> [:cat] CostRef]
   [:=> [:cat CostRefOpts] CostRef]])

(defn cost-snapshot
  "Return current Cost record (never nil — zero if missing)."
  [ref]
  (or (ba/bget (:batom ref) state-key) zero))

(m/=> cost-snapshot [:=> [:cat CostRef] CostSchema])

(defn- check-invariants!
  [^Cost next-cost max-cost-usd]
  (when-not (non-negative? next-cost)
    (throw (ex-info "Cost invariant violated: negative component"
                    {:type :cost/negative :cost next-cost})))
  (when (and max-cost-usd (> (double (:total-usd next-cost)) (double max-cost-usd)))
    (throw (ex-info "Cost invariant violated: max-cost-usd exceeded"
                    {:type :cost/budget-exceeded
                     :total-usd (:total-usd next-cost)
                     :max-cost-usd max-cost-usd}))))

(defn bump-cost!
  "Combine `delta` into the guarded cost ref. Enforces non-negative +
   max-cost-usd invariants. Returns the new Cost snapshot.

   Throws ex-info {:type :cost/negative | :cost/budget-exceeded}."
  [ref ^Cost delta]
  (when-not (cost? delta)
    (throw (ex-info "bump-cost! requires a Cost record" {:got (type delta)})))
  (when-not (non-negative? delta)
    (throw (ex-info "Delta violates non-negative invariant"
                    {:type :cost/negative :delta delta})))
  (let [{:keys [batom max-cost-usd]} ref
        current (cost-snapshot ref)
        next-c  (combine current delta)]
    (check-invariants! next-c max-cost-usd)
    (ba/bput! batom state-key next-c)
    next-c))

(m/=> bump-cost! [:=> [:cat CostRef CostSchema] CostSchema])

(defn accumulate-from-response!
  "End-to-end helper: pick meter, extract Cost, bump guarded ref.
   Returns new snapshot. No-op (returns nil) when ref is nil."
  [ref response]
  (when ref
    (bump-cost! ref (meter-response response))))

(m/=> accumulate-from-response! [:=> [:cat [:maybe CostRef] Response] [:maybe CostSchema]])
