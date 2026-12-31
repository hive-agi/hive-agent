(ns hive-agent.compress.schema
  "Value-object schemas for the context-compression domain
   (hive-agent.compress.*). One term, one schema: the contracts in prune, mask,
   tool-output, observations, stats and dictionary all name these.

   Pure data; no behaviour.")

(def Tokens
  "A token estimate: chars/4, never negative."
  [:int {:min 0}])

(def Message
  "A chat message as the loop keeps it. Open: providers add their own keys.
   `:content` is a string, nil (an assistant message that only calls tools), or
   a vector of typed blocks (which masking refuses to flatten)."
  [:map
   [:role {:optional true} [:or :string :keyword]]
   [:content {:optional true} [:maybe [:or :string [:vector :map]]]]
   [:tool_call_id {:optional true} :any]
   [:tool_calls {:optional true} [:maybe [:sequential :map]]]])

(def Messages
  "An append-only history."
  [:sequential Message])

(def Lines
  "Lines of one tool result."
  [:sequential :string])

(def Stats
  "Per-agent counters of what mask passes did (hive-agent.compress.stats)."
  [:map
   [:mask-firings Tokens]
   [:mask-evicted Tokens]
   [:mask-reclaimed-tokens Tokens]])

(def MaskPass
  "What one mask pass reports to hive-agent.compress.stats (the answer of
   mask/apply-mask, which the loop passes through whole): either nothing was
   evicted and only `:masked 0` is certain, or `:masked` results were evicted
   taking the request from `:before` to `:after` tokens. The true domain: no
   size bound is stated here; generators are sized with :gen/max."
  [:or
   [:map [:masked [:= 0]]]
   [:map
    [:masked [:int {:min 1 :gen/max 1000}]]
    [:before [:int {:min 0 :gen/max 1000000}]]
    [:after [:int {:min 0 :gen/max 1000000}]]]])

(def MaskResult
  "What hive-agent.compress.mask/apply-mask answers. `:before` and `:after` are
   present only when something was evicted."
  [:map
   [:messages Messages]
   [:masked [:int {:min 0}]]
   [:before {:optional true} :int]
   [:after {:optional true} :int]])

(def MaskParams
  "Thresholds of hive-agent.compress.mask/plan."
  [:map
   [:trigger number?]
   [:target number?]
   [:protect-tail :int]
   [:min-tokens :int]
   [:min-reclaim {:optional true} [:maybe number?]]])

(def MaskDeps
  "The two ports apply-mask is handed: `:handle-of` maps a tool_call_id to a
   handle, `:put!` stores (handle, original) and answers the handle used."
  [:map
   [:handle-of ifn?]
   [:put! ifn?]])

(def Handle
  "A stable observation handle: `o` followed by 12 hex digits. Anchored; the
   :gen properties let it generate (a bare :re cannot)."
  [:re {:gen/schema [:int {:min 0 :max 1000000}]
        :gen/fmap   (fn [n] (str "o" (format "%012x" n)))}
   #"^o[0-9a-f]{12}$"])

(def Slot
  "One agent's bounded observation store, oldest handle first."
  [:map
   [:handles [:vector :string]]
   [:texts [:map-of :string :string]]
   [:chars Tokens]])

(def Limits
  "Per-agent bounds of the observation store."
  [:map
   [:max-handles :int]
   [:max-chars :int]])

(def RenderOpts
  "How `context_retrieve` answers: a 1-based line window, a substring pattern,
   a char cap, and whether a wide unfiltered request gets a digest. `:start`
   and `:end` take any number: render coerces them with `long`."
  [:map
   [:start {:optional true} [:maybe number?]]
   [:end {:optional true} [:maybe number?]]
   [:pattern {:optional true} [:maybe :string]]
   [:limit {:optional true} [:maybe [:int {:min 0}]]]
   [:whole-text {:optional true} [:maybe :keyword]]])

(def RetrieveAnswer
  "What `context_retrieve` answers: the content, or an error naming the handle."
  [:or [:map [:content :string]] [:map [:error :string]]])
