;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.spawn-gate
  "The gate every `agent spawn` / `agent batch-spawn` passes before a ling
   is started. Registered as the host extension :agent/spawn-gate (see
   hive-agent.addon); the host calls `(gate verb params)` and answers the
   returned string as an MCP error, so nothing is spawned.

   Six checks, all before any spend, the ones about the PLAN before the ones
   about the machine:

   1. Unknown parameters. A spawn used to IGNORE a key it did not read, so a
      misspelled `spawn-mode`, a `dry_run` on a single spawn, or a param of
      another verb started a real ling that did not do what was asked
. Every unknown key is named, with its
      snake/kebab twin when that one is accepted, and the accepted keys are
      listed. Keys the host injects (`_caller_id`, `_caller_cwd`, any
      `_`-prefixed key, `directory`, `command`, `async`) always pass.

   2. A ling with no parent. Lineage is what routes a child's shouts and its
      wrap to whoever asked for it and what lets an operator draw the tree, and
      a sweep lost exactly that (ds-rev-domain13, ds-rev-spi45 were registered
      with no parent). A `:spawn` or `:batch-spawn` that would start a
      parentless ling is refused, naming what to pass. A coordinator id and a
      ling id are both parents, and a caller the host stamped (`_caller_id`)
      counts, so a lane that names itself needs nothing extra.

   3. Depth and fan-out. Nothing stopped a ling from spawning a ling that
      spawned a ling, so one brief could become a tree nobody supervises. A
      spawn may not put a ling deeper than :max-depth (default 3: root -> lead
      -> worker -> worker) nor give a parent more than :max-children live
      children (default 6). Both are raised per host in config.edn, never per
      spawn. The registry is read through a soft-resolved port
      (hive-mcp.swarm.datascript), and an unreadable registry FAILS OPEN: the
      bounds stop a runaway tree, they do not stop work because a reader
      blinked.

   4. Host memory. While the host-pressure sense source
      (hive-agent.sixth-sense.host-pressure/current) reads the host as :crit
      (MemAvailable under 4G), a spawn is refused, so a starved host is not
      handed one more ling. No fresh reading means no refusal.

   5. A resume into a worktree another owner works in
      (hive-agent.sixth-sense.worktree-collision).

   6. A throttled subscription. When the vendor a spawn would run on saw an
      HTTP 429 recently (hive-agent.llm.rate-limit-ledger, fed by the request
      FSM), the spawn waits out a short remainder, or is refused with the
      seconds to wait.

   Checks 1-3 are about the request itself, so a dry run is held to them too: a
   plan that would be refused should say so before it is reviewed. Checks 4-6
   are about a machine or a moment, which a plan is allowed to ignore.

   Pure core (`unknown-keys`, `unknown-params-refusal`, `spawn-vendor`,
   `rate-limit-verdict`, `rate-limit-refusal`, `parent-required-refusal`,
   `depth-refusal`, `fanout-refusal`, `depth-and-fanout-verdict`); `gate` is
   the boundary that reads the live ledger, the live registry and the host, and
   may sleep through the `*sleep*` port. Every registry read is INJECTED into
   the pure fns through a port, so the whole policy is testable without a
   swarm."
  (:require [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-agent.llm.rate-limit-ledger :as ledger]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.sixth-sense.host-pressure :as host-pressure]
            [hive-agent.sixth-sense.lineage :as lineage]
            [malli.core :as m]
            [hive-agent.swarm.wip-queue :as wip-queue]
            [hive-agent.auth.quota-account :as quota]
            [hive-spi.agent.spawn-route.registry :as spawn-route]))

;;; ------------------------------------------------------------- the surface

(def spawn-keys
  "Every parameter `agent spawn` reads (hive-mcp.tools.agent.spawn/handle-spawn
   and the agent tool's [spawn] schema), in the spelling it reads."
  #{"type" "name" "cwd" "presets" "model" "provider" "tier" "effort" "token_budget"
    "turn_budget" "time_budget_ms" "agents" "max_budget_usd" "kg_compress" "sliding_window_size"
    "verbose" "llm_retries" "resume" "chat_run_id" "sandbox" "grant" "task"
    "prompt" "parent" "project_id" "kanban_task_id" "steal_claim" "spawn_mode"
    ;; plan only: hive-mcp answers backend/provider/model/effort and the
    ;; preflight verdict and starts nothing
    "dry_run"})

(def host-keys
  "Keys the host or the dispatcher puts on any call. `_`-prefixed keys are
   host-internal as a class and always pass (see `host-key?`)."
  #{"command" "directory" "async" "async-timeout-ms" "agent_id"})

(def batch-op-keys
  "Batch plumbing an operation may carry (hive-mcp.batch/execute-op strips
   them before the spawn handler sees the op)."
  #{"id" "tool" "depends_on" "wave"})

(def batch-outer-keys
  "Keys of the outer `batch-spawn` call itself. Any spawn key on the outer
   call is shared into every operation, so those are accepted too."
  #{"operations" "parallel" "dry_run" "dry-run" "dsl"})

(defn- key-name [k]
  (cond (keyword? k) (if-let [ns (namespace k)] (str ns "/" (name k)) (name k))
        :else        (str k)))

(defn host-key?
  "True when K is host-internal: `_`-prefixed, or one of `host-keys`."
  [k]
  (let [s (key-name k)]
    (or (str/starts-with? s "_") (contains? host-keys s))))

(defn accepted-keys
  "The keys VERB (:spawn, :batch-spawn or :batch-op) accepts, host keys aside."
  [verb]
  (case verb
    :spawn       spawn-keys
    :batch-op    (into spawn-keys batch-op-keys)
    :batch-spawn (into spawn-keys batch-outer-keys)))

(defn unknown-keys
  "The keys of PARAMS that ACCEPTED does not hold and that are not host keys,
   as sorted strings. Pure."
  [params accepted]
  (->> (keys params)
       (remove host-key?)
       (map key-name)
       (remove accepted)
       distinct
       sort
       vec))

(defn twin
  "The snake/kebab twin of K that ACCEPTED holds, or nil."
  [k accepted]
  (let [t (if (str/includes? k "-") (str/replace k "-" "_") (str/replace k "_" "-"))]
    (when (and (not= t k) (contains? accepted t)) t)))

(defn- describe-unknown [label ks accepted]
  (str/join ", "
            (map (fn [k] (str label "`" k "`"
                              (when-let [t (twin k accepted)] (str " (did you mean `" t "`?)"))))
                 ks)))

(defn- listing [ks] (str/join ", " (sort ks)))

(defn- param-get
  "PARAMS' value for snake key K, read as a keyword or a string."
  [params k]
  (let [v (get params (keyword k) ::absent)]
    (if (= ::absent v) (get params k) v)))

(defn- operations-of [params]
  (let [ops (param-get params "operations")]
    (if (sequential? ops) (vec ops) [])))

(def ^:private host-note
  " (host keys command, directory, async and any _-prefixed key always pass).")

(defn unknown-params-refusal
  "The refusal message for VERB's PARAMS when any key is unknown, else nil.
   For :batch-spawn every operation is checked too, and an unknown key in any
   of them refuses the whole batch, so no ling starts. Pure."
  [verb params]
  (case verb
    :spawn
    (let [acc (accepted-keys :spawn)
          bad (unknown-keys params acc)]
      (when (seq bad)
        (str "agent spawn refused, nothing was spawned: unknown parameter"
             (when (next bad) "s") " " (describe-unknown "" bad acc)
             ". Accepted: " (listing acc) host-note)))

    :batch-spawn
    (let [outer-acc (accepted-keys :batch-spawn)
          op-acc    (accepted-keys :batch-op)
          outer-bad (unknown-keys params outer-acc)
          op-bad    (keep-indexed (fn [i op]
                                    (when (map? op)
                                      (let [bad (unknown-keys op op-acc)]
                                        (when (seq bad) [i bad]))))
                                  (operations-of params))]
      (when (or (seq outer-bad) (seq op-bad))
        (str "agent batch-spawn refused, nothing was spawned: unknown parameters "
             (str/join "; "
                       (concat (when (seq outer-bad)
                                 [(describe-unknown "outer " outer-bad outer-acc)])
                               (map (fn [[i bad]]
                                      (describe-unknown (str "operations[" i "] ") bad op-acc))
                                    op-bad)))
             ". Accepted in each operation: " (listing (accepted-keys :spawn))
             ", plus batch plumbing " (listing batch-op-keys)
             ". Accepted on the outer call: " (listing batch-outer-keys)
             ", and any spawn parameter, which is shared into every operation"
             host-note)))

    nil))

;;; -------------------------------------------------------- rate limit (429)

(def ^:private subscription-providers
  "The `provider` values that name an OAuth subscription (the agent tool's
   provider enum), as the vendor the rate-limit ledger keys it under. Every
   other provider is an API key, which a subscription's 429 does not limit."
  {"anthropic" :anthropic "chatgpt" :openai "codex" :openai "kimi" :moonshot})

(defn spawn-vendor
  "The subscription vendor a spawn with PARAMS runs on, or nil (an API-key
   provider, or no model named, so the configured default decides). An
   explicit `provider` wins; otherwise the model name routes, read by the
   vendor table (hive-agent.provider.vendors/vendor-of). Pure."
  [params]
  (let [provider (some-> (param-get params "provider") key-name str/trim str/lower-case not-empty)
        model    (some-> (param-get params "model") key-name str/trim not-empty)]
    (cond
      provider (get subscription-providers provider)
      model    (vendors/vendor-of vendors/seed-table model)
      :else    nil)))

(defn- spawn-params-of
  "Each spawn the call starts, as the params it carries: the call itself for
   :spawn; for :batch-spawn each operation with the outer params shared under
   it, as the batch adapter merges them."
  [verb params]
  (case verb
    :spawn [params]
    :batch-spawn (let [shared (apply dissoc params (map keyword batch-outer-keys))]
                   (mapv #(merge shared %) (filter map? (operations-of params))))
    []))

(defn rate-limit-verdict
  "Worst applicable hold for a spawn or batch. ACCOUNT-OF is an injected
   vendor -> account ID lookup; omission keeps vendor-wide behavior. Pure
   with a pure lookup. No spawn parameter supplies an account identity."
  ([verb params ledger-value now]
   (rate-limit-verdict verb params ledger-value now ledger/default-max-delay-ms))
  ([verb params ledger-value now & [max-delay-ms account-of :as options]]
   (let [lookup (if (next options) account-of (constantly nil))]
     (->> (spawn-params-of verb params)
          (keep spawn-vendor)
          distinct
          (map #(ledger/verdict ledger-value % now max-delay-ms (lookup %)))
          ledger/worst))))

(def ^:private vendor-label
  {:anthropic "Claude (anthropic)" :openai "ChatGPT (openai)" :moonshot "Kimi (moonshot)"})

(def operator-clear-fn
  "The operator's way out of a rate-limit hold, as the refusal names it."
  "hive-agent.llm.rate-limit-ledger/operator-clear!")

(defn- local-time [ms ^java.time.ZoneId zone]
  (.format (java.time.format.DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm xxx")
           (java.time.ZonedDateTime/ofInstant (java.time.Instant/ofEpochMilli (long ms)) zone)))

(defn rate-limit-why
  "Describe a refusing verdict without account identity or other credentials."
  [{:keys [vendor retry-after-s count claim model recorded-at-ms opens-at-ms opens-by extra-usage scope]}
   zone]
  (when retry-after-s
    {:vendor        vendor
     :claim         (or claim "unknown")
     :model         (or model "unknown")
     :recorded-at   (some-> recorded-at-ms (local-time zone))
     :opens-at      (some-> opens-at-ms (local-time zone))
     :opens-by      (or opens-by :cooldown)
     :retry-after-s retry-after-s
     :extra-usage   (or extra-usage :unknown)
     :count         count
     :scope         (or scope :vendor)
     :clear-with    (str "(" operator-clear-fn " " vendor
                         (when (and claim (not= "unknown" claim)) (str " " (pr-str claim))) ")")}))

(defn rate-limit-refusal
  "The shared plain-spawn and resume refusal, including when the hold opens
   and the operator-only remedy. Pure but for the default time zone."
  ([verb verdict] (rate-limit-refusal verb verdict (java.time.ZoneId/systemDefault)))
  ([verb verdict zone]
   (when-let [{:keys [vendor claim model recorded-at opens-at opens-by retry-after-s
                      extra-usage count scope clear-with]} (rate-limit-why verdict zone)]
     (let [label (get vendor-label vendor (name vendor))]
       (str "agent " (name verb) " refused, nothing was spawned: the " label
            " subscription is rate-limited on claim " claim
            " (HTTP 429 seen " count " time" (when (not= 1 count) "s")
            ", last " (quot (long (:last-429-ms-ago verdict)) 1000) " s ago, recorded "
            recorded-at ", from model " model "). "
            "The gate opens at " opens-at " ("
            (case opens-by
              :provider-reset "the provider's reset"
              :provider-wait  "the provider's wait"
              "the cooldown")
            "; retry after " retry-after-s " s); until then it refuses EVERY " label
            " model" (when (= scope :account) " on this account") ", not only " model ". "
            (case extra-usage
              :disabled "The provider says extra usage is OFF. "
              :enabled  "The provider says extra usage is ON. "
              "Extra-usage state unknown. ")
            "A token refresh does not help. "
            (when (= scope :account) "The operator can switch to another identified account. ")
            "Spawn on another provider, or the operator (not a ling) runs " clear-with
            " to lift this hold.")))))

(defn rate-hold-answer
  "Host-facing typed refusal. :opens-at-ms is an epoch time, not an
   estimated duration. No identity is returned and no hold is modified."
  [verdict]
  (when-let [message (rate-limit-refusal :spawn verdict)]
    {:error :spawn-route/rate-limited
     :message message
     :fix (:clear-with (rate-limit-why verdict (java.time.ZoneId/systemDefault)))
     :opens-at-ms (:opens-at-ms verdict)}))

;;; ----------------------------------------------------------- host pressure

(defn- dry-run?
  "True when PARAMS ask a batch for its plan only (nothing spawns)."
  [params]
  (boolean (some #(contains? #{true "true"} (param-get params %)) ["dry_run" "dry-run"])))

(defn host-pressure-refusal
  "The refusal for VERB when SNAPSHOT (hive-agent.sixth-sense.host-pressure/
   current: the latest FRESH host reading, nil when none) is in a refusing
   state (:crit, MemAvailable under 4G), else nil. A dry run spawns nothing,
   so it is never refused. No reading is no evidence: nil. Pure."
  [verb params snapshot]
  (when-not (dry-run? params)
    (host-pressure/spawn-refusal verb snapshot)))

;;; ------------------------------------------------------- depth and fan-out

(def default-limits
  "The bound on ling recursion when config.edn names none: a ling may sit at
   lineage depth 3 (root -> lead -> worker -> worker), and one parent may hold
   6 live children.

   WHY a bound at all. Every level of the tree is a live process holding a turn
   lease, a context budget and a slot; nothing in the protocol stopped a ling
   from spawning a ling that spawned a ling, so one brief could become a tree
   nobody asked for, nobody supervises and — because the sweep that lost
   lineage (ds-rev-domain13, ds-rev-spi45 spawned with no parent) showed —
   nobody can attribute. The brief alone could not bound it: a brief is text a
   model may ignore, a gate is a refusal before any spend. Fan-out is bounded
   for the same reason at the other axis: six siblings under one lead is work
   that can be integrated by one reader, sixty is a storm.

   Both are raised in config.edn, per host, never per spawn: a spawn that could
   raise its own bound would not be bounded."
  {:max-depth 3 :max-children 6})

(def spawn-gate-config-key
  "Where config.edn carries the bounds, read by the `*limits*` port."
  [:services :agent :swarm :spawn-gate])

(def max-chain
  "How far `parent-chain` walks before it stops: a lineage deeper than this is
   already past any sane bound, and the walk must terminate on a cycle."
  8)

(defn limits
  "LIMITS with every bound filled from `default-limits`, a value that is not a
   positive integer counting as absent. Pure."
  [configured]
  (let [bound (fn [k]
                (let [v (get configured k)]
                  (if (and (integer? v) (pos? v)) (long v) (long (get default-limits k)))))]
    {:max-depth    (bound :max-depth)
     :max-children (bound :max-children)}))

(defn ling-spawn?
  "True when PARAMS spawn a ling (the only spawnable agent type). Pure."
  [params]
  (= "ling" (some-> (param-get params "type") key-name str/trim str/lower-case)))

(defn spawn-parent
  "The parent a spawn of PARAMS is attributed to: the `parent` param when it is
   not blank, else the caller the host stamped on the call (`_caller_id`), read
   exactly as hive-mcp.tools.agent.spawn/effective-parent reads it. nil when
   neither names one. Pure."
  [params]
  (or (some-> (param-get params "parent") str str/trim not-empty)
      (some-> (param-get params "_caller_id") str str/trim not-empty)))

(defn- parentless-indexes
  "The indexes of the operations of a batch that would spawn a parentless ling."
  [ops]
  (keep-indexed (fn [i op]
                  (when (and (map? op) (ling-spawn? op) (nil? (spawn-parent op))) i))
                ops))

(def ^:private parent-how
  "What to pass as a parent, as every parentless refusal names it."
  (str "Pass parent=\"<coordinator-id or ling-id>\" — the coordinator's id "
       "(e.g. coordinator:381888cc) or the id of the ling the new one works "
       "for; both count."))

(def ^:private parent-why
  "Why the parent is required, as every parentless refusal says it."
  (str "Lineage is what routes a child's shouts and its wrap to the agent that "
       "asked for it and what lets an operator see the tree; a parentless row is "
       "a ling nobody can place. A sweep lost exactly this for ds-rev-domain13 "
       "and ds-rev-spi45, which were spawned with no parent at all."))

(defn parent-required-refusal
  "The refusal of a LING spawn that names no parent, else nil. A coordinator id
   and a ling id are both parents; only a spawn with neither the `parent` param
   nor a caller the host stamped is refused, so a lane that names itself
   (`_caller_id`) needs nothing. For :batch-spawn every operation is checked
   and any parentless one refuses the whole batch, so nothing starts.

   A dry run is checked too, unlike the host-pressure and rate-limit checks: a
   missing parent is a defect of the PLAN, not of some transient machine state
   a plan is allowed to ignore. Pure."
  [verb params]
  (case verb
    :spawn
    (when (and (ling-spawn? params) (nil? (spawn-parent params)))
      (str "agent spawn refused, nothing was spawned: a ling needs a parent, and "
           "this spawn names none. " parent-how " " parent-why))

    :batch-spawn
    (let [bad (parentless-indexes (spawn-params-of verb params))]
      (when (seq bad)
        (str "agent batch-spawn refused, nothing was spawned: "
             (str/join ", " (map #(str "operations[" % "]") bad))
             " would spawn a ling with no parent. " parent-how " " parent-why)))

    nil))

(defn- slave-id
  "A registry row's :slave/id as a non-blank string, or nil. Pure."
  [row]
  (let [v (:slave/id row)
        s (cond (string? v) (str/trim v)
                (keyword? v) (name v)
                (some? v) (str v))]
    (not-empty s)))

(defn rows->index
  "{slave-id -> row} over `rows`. Pure."
  [rows]
  (into {} (keep (fn [row] (when-let [id (slave-id row)] [id row]))) rows))

(defn rows->parents
  "{child-id -> parent-id} over `rows`, by the LINEAGE normalizer
   (hive-agent.sixth-sense.lineage/slave-parents): it reads :slave/parent-id or
   :slave/parent, the latter as a plain id OR a nested entity, and drops blank
   and self-parented pairs.

   Reusing it is not tidiness. The registry hands the parent back in more than
   one shape, and a reader that understands only one of them stops the walk at
   the first hop it does not recognize — undercounting depth, which lets a spawn
   that should be refused through. That is the one direction this bound must
   never fail in, so the normalizer is the swarm's, not a second copy here.
   Pure."
  [rows]
  (lineage/slave-parents rows))

(defn parent-chain
  "The registry rows from PARENT up to its root, NEAREST FIRST: the parent's
   own row, then each ancestor. BY-ID is `rows->index`, PARENTS is
   `rows->parents` — both derived from the ONE registry read the boundary
   makes, so the chain and the fan-out count can never disagree about who
   belongs to whom.

   Empty when the parent has no row, which is no evidence rather than a deep
   chain. Cycle-safe and bounded by `max-chain`, so a corrupted parent pointer
   cannot spin here. Pure."
  ([by-id parents parent] (parent-chain by-id parents parent max-chain))
  ([by-id parents parent bound]
   (loop [id (str parent) seen #{} acc []]
     (if (or (contains? seen id) (>= (count acc) (long bound)))
       acc
       (if-let [row (get by-id id)]
         (let [acc (conj acc row)
               ;; the parent of THIS row, by the lineage normalizer, so a row
               ;; carrying :slave/parent-id or a nested :slave/parent is walked
               ;; rather than silently ending the chain
               up  (or (not-empty (str (get parents id)))
                       (not-empty (str (get (lineage/slave-parents [row]) id))))]
           (if (nil? up)
             acc
             (recur up (conj seen id) acc)))
         acc)))))

(defn live-children
  "How many live children PARENT-ID holds, read from PARENTS ({child parent}).
   A killed child is already gone from `rows`, because the registry read filters
   stale rows, so it frees its slot. Pure."
  [parents parent-id]
  (let [p (str parent-id)]
    (count (filter #(= p (val %)) parents))))

(defn parent-depth
  "The lineage depth PARENT sits at, read from its CHAIN (nearest first): the
   nearest row that records :slave/depth answers, plus that row's distance from
   the parent, so a rehydrated row without a depth is derived from its
   ancestors. A parent with no row at all is root-level (0): no evidence is not
   a reason to refuse. A chain that records no depth anywhere answers 1, a
   ling's floor and never 0 — reading an unrecorded ling as the coordinator
   would put the bound out of reach for its whole subtree, the same floor
   hive-mcp.agent.grant/depth-of takes. Pure."
  [chain]
  (let [rows (vec chain)]
    (if (empty? rows)
      0
      (or (some (fn [[i row]]
                  (when (integer? (:slave/depth row))
                    (+ (long (:slave/depth row)) (long i))))
                (map-indexed vector rows))
          1))))

(defn child-depth
  "The lineage depth a ling spawned by a parent at PARENT-DEPTH would sit at:
  one below its parent. Pure."
  [parent-depth]
  (inc (long parent-depth)))

(defn- chain-ids
  "CHAIN's roster ids, ROOT FIRST, so a refusal reads the way the tree is
   drawn. Pure."
  [chain]
  (->> chain (keep :slave/id) reverse vec))

(defn- raise-with
  "How the operator lifts a bound, as a refusal names it. Pure."
  [k n]
  (str "(config.edn " (pr-str spawn-gate-config-key) " {" (pr-str k) " " n "})"))

(defn depth-refusal
  "The refusal of a spawn of PARAMS whose PARENT-CHAIN (nearest first) would
   put the child deeper than LIMITS' :max-depth, else nil. LIMITS is
   `default-limits` filled by config.edn. CHAIN is injected, never read here.

   -> nil or {:limit :max-depth :child-depth n :parent-depth n :max-depth n
              :chain [ids root first] :raise-with s :message s}. Pure."
  [params chain limits]
  (let [p-depth (long (parent-depth chain))
        c-depth (child-depth p-depth)
        max-d   (long (:max-depth limits))]
    (when (> c-depth max-d)
      (let [ids  (chain-ids chain)
            ling (or (some-> (param-get params "name") str str/trim not-empty) "the new ling")
            raise (raise-with :max-depth c-depth)]
        {:limit       :max-depth
         :parent-depth p-depth
         :child-depth c-depth
         :max-depth   max-d
         :chain       ids
         :raise-with  raise
         :message
         (str "agent spawn refused, nothing was spawned: " ling " would sit at lineage "
              "depth " c-depth ", past the bound of " max-d
              " (root -> lead -> worker -> worker). Its chain, root first: "
              (str/join " -> " (conj (vec ids) ling)) ". Spawn under a shallower parent, "
              "or raise the bound with " raise " — the bound is per host, so no single "
              "spawn can lift it.")}))))

(defn fanout-refusal
  "The refusal of a spawn of PARAMS whose parent PARENT-ID already holds
   CHILD-COUNT live children at LIMITS' :max-children, else nil. CHILD-COUNT nil
   is no evidence — nothing was read, so nothing is refused. The count includes
   whatever earlier operations of the same batch would add, so a batch cannot
   walk past the bound one operation at a time.

   -> nil or {:limit :max-children :parent :string :child-count n
              :max-children n :raise-with s :message s}. Pure."
  [params parent-id child-count limits]
  (let [max-c (long (:max-children limits))]
    (when (and (integer? child-count) (>= (long child-count) max-c))
      (let [raise (raise-with :max-children (inc (long child-count)))]
        {:limit        :max-children
         :parent       (str parent-id)
         :child-count  (long child-count)
         :max-children max-c
         :raise-with   raise
         :message
         (str "agent spawn refused, nothing was spawned: parent " parent-id " already holds "
              (long child-count) " live children, the bound of " max-c " per parent"
              (when-let [ling (some-> (param-get params "name") str str/trim not-empty)]
                (str " (this spawn of " ling " would be one more)"))
              ". Finish or kill one of them (agent kill agent_id=\"<one of them>\"), fan the "
              "work into the children it has, or raise the bound with " raise ".")}))))

;;; ------------------------------------------------------- reserved ports

(def default-reserved-ports
  "Ports no ling may BIND, in any project. An operator override lives in
   config.edn ([:services :agent :swarm :spawn-gate :reserved-ports]), so the
   set changes without a code change.

   WHY 7924. During the 2026-11-28 sweep a child ling bound 7924 for its REPL
   and it was caught only by hand. A guard rule was the obvious home and was
   deliberately rejected: a textual input pattern fires on MENTIONS, so
   `ss reply 7924` and prose ABOUT the port would be denied. The spawn gate sees
   the child's actual brief in one place with the reserved set, which is where a
   bind can be told from a mention.

   A ling may bind 7960 or above, checked free first."
  #{7924 8131 8132 9641 7931})

(def min-ling-port
  "The lowest port a ling may bind."
  7960)

(defn reserved-ports
  "RESERVED-PORTS as a set of longs, so a refusal can be checked and a config
   that names them as numbers or strings both work. An empty or unreadable set
   falls back to `default-reserved-ports`: an operator who mis-types the key
   still gets the reserved ports, never an empty denial set. Pure."
  [configured]
  (let [s (set (keep #(cond (integer? %) %
                            (string? %) (parse-long (str/trim %))
                            :else nil)
                     (or configured default-reserved-ports)))]
    (if (seq s) s (set default-reserved-ports))))

(def ^:private port-shapes
  "How a REPL's argv actually names a port, as [regex group]. Ordered most
   specific first so a value is claimed once.

   Only BIND-DIRECTION shapes are here. A read shape is deliberately absent and
   `read-verb?` excludes an argv whose port token sits under a read verb, so
   `ss reply 7924` and `curl localhost:7924` pass."
  [[#"-Dnrepl\.port=(\d+)" 1]
   [#"--port[= ](\d+)" 1]
   [#"(?i)\b:port[= ]+(\d+)" 1]
   [#"(?i)\bport[=: ]+(\d+)" 1]
   [#"(?i)nrepl.*?\b(79\d\d|8\d{3}|9\d{3})\b" 1]])

(defn- read-verb?
  "True when ARGV is a READ of ports rather than a BIND: `ss`, `netstat`,
   `curl`, `wget`, `lsof`, `ps`, `grep`, `nc -z`, `nmap`. Its port arguments are
   mentions, not binds."
  [argv]
  (boolean (re-find #"(?i)(?:^|[|;&]\s*)(ss|netstat|curl|wget|lsof|ps|grep|rg|nc\s+-z|nmap)\b" argv)))

(defn ports-named
  "Every port PARAMS' brief would BIND, as a vector of longs, or nil when no
   brief can be read (no task/prompt, not a string, or a port-reading command).
   Pure.

   A false PASS is acceptable here — the brief carries the rule too — but a
   false DENY is not, so anything unparseable answers nil rather than a guess."
  [params]
  (let [brief (or (param-get params "task") (param-get params "prompt"))]
    (when (and (string? brief) (not (str/blank? brief)) (not (read-verb? brief)))
      (not-empty (vec (distinct (keep (fn [[re g]]
                                        (some-> (re-find re brief) (nth g nil) parse-long))
                                      port-shapes)))))))

(declare reserved-port-refusal)

(defn reserved-port-refusal-verb
  "`reserved-port-refusal` over every spawn VERB would start, so a batch cannot
   smuggle a reserved bind into one of its operations. Returns the first
   refusal, naming which operation carried it. Pure."
  [verb params reserved-ports]
  (let [spawns (spawn-params-of verb params)]
    (or (some->> spawns (keep #(reserved-port-refusal % reserved-ports)) first)
        nil)))

(defn reserved-port-refusal
  "The refusal of a spawn whose PARAMS' brief would BIND a port in
   RESERVED-PORTS (injected, never read here), else nil. It names the port, that
   it is reserved, and 7960+ as the free band.

   BIND DIRECTION ONLY. A brief that merely reads ports (`ss reply 7924`) is
   nobody's bind and passes; so does a brief naming no port at all, and one that
   cannot be parsed — the brief is a plan, and a plan is not denied for what the
   gate could not read. Pure."
  [params reserved-ports]
  (let [reserved (set reserved-ports)
        hit      (some #(when (contains? reserved %) %) (ports-named params))]
    (when hit
      {:limit          :reserved-port
       :port           hit
       :reserved       (vec (sort reserved))
       :free-band-from min-ling-port
       :message
       (str "agent spawn refused, nothing was spawned: port " hit " is RESERVED and "
            "no ling may bind it in any project (reserved: "
            (str/join ", " (sort reserved)) "). A ling may bind " min-ling-port
            " or above, checked free first — pick a free port in that band. "
            "Reading a port is fine; binding one is what this refuses.")})))

(defn depth-and-fanout-verdict
  "The one recursion refusal a spawn of PARAMS by PARENT-ID runs into, or nil
   when it is within bounds: the depth bound first (a chain that is already too
   deep is structural — no fan-out count repairs it), then the fan-out bound.

   PARENT-CHAIN and CHILD-COUNT are INJECTED, never read here: the pure reading
   of a spawn stays a function of evidence someone else gathered, so the whole
   policy is testable without a registry, a database or a running swarm."
  [params parent-id chain child-count limits]
  (or (depth-refusal params chain limits)
      (fanout-refusal params parent-id child-count limits)))

;;; ---------------------------------------------------------------- boundary

(def ^:dynamic *sleep*
  "1-arg port: sleep for ms. Rebound by tests."
  (fn [ms] (Thread/sleep (long ms))))

(defn resume-request
  "The worktree-ownership request of a :spawn that RESUMES a recorded run
   into a cwd, or nil (no resume, no cwd): {:cwd :agent :parent :ling
   :steal?}. The spawner is the host caller (`_caller_id`), the ling the
   spawn's name. Pure."
  [verb params]
  (let [resume (param-get params "resume")
        cwd    (some-> (param-get params "cwd") str str/trim not-empty)]
    (when (and (= :spawn verb) (some? resume) (not (false? resume)) cwd)
      {:cwd    cwd
       :agent  (some-> (param-get params "_caller_id") str not-empty)
       :parent (some-> (param-get params "parent") str not-empty)
       :ling   (some-> (param-get params "name") str not-empty)
       :steal? (contains? #{true "true"} (param-get params "steal_claim"))})))

(def ^:dynamic *check-resume*
  "1-arg port: the worktree-ownership refusal of a resume request, or nil
   (hive-agent.sixth-sense.worktree-collision/check-resume). Rebound by tests."
  (fn [req]
    (when-let [f (try (requiring-resolve 'hive-agent.sixth-sense.worktree-collision/check-resume)
                      (catch Throwable _absent nil))]
      (try (f req) (catch Throwable e (log/debug e "resume ownership check failed; not refusing") nil)))))

(defn resume-refusal
  "The refusal of a resume into a worktree another owner works in, or nil."
  [verb params]
  (when-let [req (resume-request verb params)]
    (*check-resume* req)))

;;; ---------------------------------------------- depth and fan-out boundary

(defn- limits-from-config
  "The bounds config.edn declares, through the host's config getter, else the
   defaults. A config the host cannot answer is the defaults: a spawned ling is
   never unbounded because a reader was missing."
  []
  (try
    (if-let [get-in-config (requiring-resolve 'hive-mcp.config.core/get-in-config)]
      (limits (get-in-config spawn-gate-config-key))
      (limits nil))
    (catch Throwable e
      (log/debug e "spawn gate: reading the recursion bounds failed; using the defaults")
      (limits nil))))

(def ^:dynamic *limits*
  "0-arg port: the recursion bounds. Rebound by tests."
  limits-from-config)

(def ^:dynamic *reserved-ports*
  "0-arg port: the ports no ling may bind. Rebound by tests."
  (fn []
    (try
      (if-let [get-in-config (requiring-resolve 'hive-mcp.config.core/get-in-config)]
        (reserved-ports (get-in-config (conj spawn-gate-config-key :reserved-ports)))
        (reserved-ports nil))
      (catch Throwable e
        (log/debug e "spawn gate: reading the reserved ports failed; using the defaults")
        (reserved-ports nil)))))

(def ^:dynamic *slave-rows*
  "0-arg registry port: every live slave row, or nil when the registry cannot
   be read. ONE read serves both the parent chain and the fan-out count, so the
   two can never disagree about who belongs to whom. Soft-resolved to
   hive-mcp.swarm.datascript/get-all-slaves by `registry-slave-rows`; rebound
   by tests."
  nil)

(defn registry-slave-rows
  "The live swarm registry read: hive-mcp.swarm.datascript/get-all-slaves,
   resolved at call time so hive-agent carries no static dependency on the host.
   That reader already filters dead and stale rows, so a killed child frees its
   fan-out slot. nil when hive-mcp is not on the classpath."
  []
  (try (requiring-resolve 'hive-mcp.swarm.datascript/get-all-slaves)
       (catch Throwable _absent nil)))

(defn- read-slave-rows
  "The live swarm registry rows, or nil when the registry cannot be read.
   FAIL-OPEN: no evidence is not a refusal."
  []
  (try (let [read (or *slave-rows* (registry-slave-rows))]
         (when read (read)))
       (catch Throwable e
         (log/debug e "spawn gate: registry read failed; not refusing")
         nil)))

(def ^:dynamic *queue-on?*
  "0-arg port: does a spawn over the host's limit wait in a line?"
  (fn [] (wip-queue/enabled?)))

(def ^:dynamic *asked-children*
  "0-arg port: the spawns that wait in the line or start from it, as
   [{:id :parent}]. Rebound by tests."
  (fn [] (wip-queue/asked-children)))

(defn- children-in-line
  "{child parent} of the spawns in the line that have no row in BY-ID yet and
   are not among RELEVANT, the ones asked about. {} while the line is off."
  [relevant by-id]
  (if (*queue-on?*)
    (let [own? (into #{} (keep #(some-> (param-get % "name") str str/trim)) relevant)]
      (into {} (comp (remove (comp own? :id)) (remove (comp by-id :id)) (map (juxt :id :parent)))
            (*asked-children*)))
    {}))

(defn- naming-the-line
  "VERDICT, saying how many of the counted children only wait in the line."
  [{:keys [limit parent] :as verdict} in-line]
  (let [n (count (filter #(= parent (val %)) in-line))]
    (cond-> verdict
      (and (= :max-children limit) (pos? n))
      (update :message str " " n " of them wait in the line (`agent spawn-queue`)."))))

(defn- batch-verdict
  "The first recursion refusal among RELEVANT spawns of one batch, given the
   live registry index BY-ID, the parents link PARENTS and BOUNDS, or nil.
   ADDED counts the siblings this batch would add per parent, so a batch
   cannot fan out past the bound either."
  [relevant by-id parents bounds]
  (loop [pending relevant
         added {}]
    (if-let [p (first pending)]
      (if-let [parent-id (spawn-parent p)]
        (let [chain   (parent-chain by-id parents parent-id)
              total   (+ (long (live-children parents parent-id))
                         (long (get added parent-id 0)))
              verdict (depth-and-fanout-verdict p parent-id chain total bounds)]
          (or verdict
              (recur (rest pending) (update added parent-id (fnil inc 0)))))
        (recur (rest pending) added)))))

(defn depth-and-fanout-refusal
  "The recursion refusal of VERB's PARAMS against the LIVE swarm registry, or
   nil. This is the boundary half of `depth-and-fanout-verdict`: it gathers the
   evidence (the parent's chain, the parent's live children) and hands it to the
   pure policy.

   ONE registry read per call. `rows->index` and `rows->parents` are both derived
   from it, and the parent link goes through the lineage normalizer
   (hive-agent.sixth-sense.lineage/slave-parents) so a row carrying
   :slave/parent-id, a nested :slave/parent entity, or a plain :slave/parent id
   is walked rather than ending the chain early. Ending a chain early
   UNDER-counts depth, which lets a spawn through that should be refused — the
   one direction this bound must never fail in.

   FAIL-OPEN, deliberately and in the same discipline as
   `host-pressure-refusal`: an unreadable registry, an absent hive-mcp, or a
   parent with no row is NO EVIDENCE, so the spawn is allowed and the failure is
   logged. A gate that refuses on a registry hiccup turns a monitoring outage
   into a swarm that cannot grow; the bounds exist to stop a runaway tree, not
   to stop work because a reader blinked.

   Spawns that wait in the line count as children too, or the line would take
   what this check refuses when their turn comes.

   A dry run is still checked (see `parent-required-refusal`): the bounds are a
   property of the plan, and a plan that would be refused should say so before
   anything runs."
  [verb params]
  (let [relevant (filter ling-spawn? (spawn-params-of verb params))]
    (when (seq relevant)
      (let [rows    (read-slave-rows)
            by-id   (rows->index rows)
            in-line (children-in-line relevant by-id)
            parents (merge in-line (rows->parents rows))]
        (when (or (seq by-id) (seq in-line))
          (some-> (batch-verdict relevant by-id parents (*limits*))
                  (naming-the-line in-line)))))))

(defn- routed-hold
  "A known account applies only on a resolved direct OAuth route. If the
   resolver, backend or tier can change the provider, use the vendor hold
   (the routed preflight still checks the provider that actually runs)."
  [params l now]
  (let [provider (param-get params "provider")
        model (param-get params "model")
        mode (param-get params "spawn_mode")
        routed (when-not (or (param-get params "tier")
                             (contains? #{"claude" "vterm" :claude :vterm} mode))
                 (try (:ok (spawn-route/route-spawn {:provider provider :model model
                                                    :agent-type :ling :spawn-mode mode}))
                      (catch Exception _ nil)))
        vendor (or (some-> (:provider routed) keyword) (spawn-vendor params))
        max-delay ledger/default-max-delay-ms]
    (when-let [candidate (ledger/verdict l vendor now max-delay)]
      (if (= :substrate/oauth-direct (:substrate routed))
        (ledger/verdict l vendor now max-delay (quota/*active-id* vendor))
        candidate))))

(defn- rate-limit-gate
  "Apply the live account-aware verdict: refuse a hard hold and wait out a
   bounded delay. The account port belongs to the host, not the params."
  [verb params]
  (let [l (ledger/snapshot)
        now (ledger/*now*)
        verdict (when (seq l)
                  (ledger/worst (map #(routed-hold % l now) (spawn-params-of verb params))))]
    (cond
      (:retry-after-s verdict)
      (do (log/info "spawn refused: subscription rate-limited"
                    (rate-limit-why verdict (java.time.ZoneId/systemDefault)))
          (rate-limit-refusal verb verdict))

      (:delay-ms verdict)
      (do (log/info "spawn delayed: subscription rate-limited" verdict)
          (*sleep* (:delay-ms verdict))
          nil)

      :else nil)))

(def ^:dynamic *admit!*
  "1-arg port: the places on this host for the asked lings
   (hive-agent.swarm.wip-queue/admit!). Rebound by tests."
  (fn [asks] (wip-queue/admit! asks)))

(defn- ordered?
  "Does an operation with these `depends_on` wait for another one? Read as
   hive-mcp.batch/normalize-op reads it: a string is one id, a sequence is a
   list of them, and anything else is none."
  [deps]
  (or (string? deps) (and (sequential? deps) (boolean (seq deps)))))

(defn- spawn-asks
  "Every ling VERB's PARAMS would start, as the line of spawns reads it."
  [verb params]
  (for [p (spawn-params-of verb params) :when (ling-spawn? p)]
    {:name        (some-> (param-get p "name") str str/trim not-empty)
     :parent      (spawn-parent p)
     :card        (some-> (param-get p "kanban_task_id") str str/trim not-empty)
     :presets     (param-get p "presets")
     :batch?      (= :batch-spawn verb)
     :depends-on? (ordered? (param-get p "depends_on"))
     :params      (into {} (keep (fn [[k v]]
                                   (when-not (contains? batch-op-keys (key-name k))
                                     [(keyword (key-name k)) v])))
                        p)}))

(defn- request-refusal
  "Checks 1 to 3: what is wrong with the request itself, a dry run included."
  [verb params]
  (or (unknown-params-refusal verb params)
      (parent-required-refusal verb params)
      (:message (reserved-port-refusal-verb verb params (*reserved-ports*)))
      (:message (depth-and-fanout-refusal verb params))))

(def ^:dynamic *host-reading*
  "0-arg port: the latest fresh host reading, or nil
   (hive-agent.sixth-sense.host-pressure/current). Rebound by tests."
  (fn [] (host-pressure/current)))

(defn- moment-refusal
  "Checks 4 to 7: why this machine cannot start it now. With the line of spawns
   on, a host at :crit makes a spawn wait instead of refusing it. With it off,
   nothing is computed for the line."
  [verb params]
  (let [line? (*queue-on?*)]
    (or (when-not line? (host-pressure-refusal verb params (*host-reading*)))
        (resume-refusal verb params)
        (rate-limit-gate verb params)
        (when line? (*admit!* (spawn-asks verb params))))))

(defn gate
  "The host's :agent/spawn-gate. VERB is :spawn or :batch-spawn, PARAMS the
   call's params. Returns a refusal string (the host answers it as an MCP
   error and spawns nothing) or nil to proceed.

   The checks run cheapest-and-most-definitive first, and each one that is
   about the PLAN runs before any that is about the machine:

   1. unknown parameters — a typo, refused without reading anything;
   2. a ling with no parent — a defect of the request itself, refused even for
      a dry run, because a plan that cannot be attributed should say so before
      it is reviewed;
   3. depth and fan-out — the recursion bound, read from the live registry and
      failing OPEN when that registry cannot be read;
   4. host memory — a starved host is handed no new ling;
   5. a resume into a worktree another owner holds;
   6. a subscription throttled for no longer than the ledger's max delay is
      waited out here first;
   7. a place on this host (hive-agent.swarm.wip-queue), OFF unless config.edn
      turns it on. A spawn over the limit is then QUEUED: the string says so,
      and the ling starts by itself later.

   A dry run spawns nothing, so it is never held back for 4 to 7. It IS still
   held to 1-3."
  [verb params]
  (or (request-refusal verb params)
      (when-not (dry-run? params) (moment-refusal verb params))))

(def Verb [:enum :spawn :batch-spawn])

(m/=> unknown-keys [:=> [:cat [:maybe :map] [:set :string]] [:vector :string]])
(m/=> unknown-params-refusal [:=> [:cat :keyword [:maybe :map]] [:maybe :string]])
(m/=> spawn-vendor [:=> [:cat [:maybe :map]] [:maybe :keyword]])
(m/=> gate [:=> [:cat Verb [:maybe :map]] [:maybe :string]])

(def RateLimitWhy
  [:maybe [:map [:vendor :keyword] [:claim :string] [:model :string]
           [:recorded-at [:maybe :string]] [:opens-at [:maybe :string]]
           [:opens-by [:enum :provider-reset :provider-wait :cooldown]]
           [:retry-after-s :int] [:extra-usage [:enum :enabled :disabled :unknown]]
           [:count :int] [:scope [:enum :vendor :account]] [:clear-with :string]]])

(m/=> rate-limit-why [:=> [:cat [:maybe :map] [:fn #(instance? java.time.ZoneId %)]] RateLimitWhy])

(m/=> rate-limit-refusal
      [:function
       [:=> [:cat :keyword [:maybe :map]] [:maybe :string]]
       [:=> [:cat :keyword [:maybe :map] [:fn #(instance? java.time.ZoneId %)]] [:maybe :string]]])

;;; -------------------------------------------- depth and fan-out: contracts

(def Limits
  "The recursion bounds: a positive depth and a positive per-parent child count."
  [:map
   [:max-depth pos-int?]
   [:max-children pos-int?]])

(def Chain
  "The parent's registry rows, nearest first. Only :slave/id and :slave/depth
   are read, and either may be absent on a rehydrated row."
  [:maybe [:sequential [:map
                        [:slave/id {:optional true} [:maybe :string]]
                        [:slave/depth {:optional true} [:maybe :int]]
                        [:slave/parent {:optional true} :any]]]])

(def RecursionRefusal
  "A depth or fan-out refusal: which bound, where the spawn would sit, and how
   the operator raises it."
  [:maybe [:map
           [:limit [:enum :max-depth :max-children]]
           [:max-depth {:optional true} pos-int?]
           [:child-depth {:optional true} pos-int?]
           [:parent-depth {:optional true} nat-int?]
           [:chain {:optional true} [:sequential :string]]
           [:parent {:optional true} :string]
           [:child-count {:optional true} nat-int?]
           [:max-children {:optional true} pos-int?]
           [:raise-with :string]
           [:message :string]]])

(m/=> limits [:=> [:cat [:maybe :map]] Limits])

(m/=> spawn-parent [:=> [:cat [:maybe :map]] [:maybe :string]])

(m/=> ling-spawn? [:=> [:cat [:maybe :map]] :boolean])

(m/=> parent-required-refusal [:=> [:cat Verb [:maybe :map]] [:maybe :string]])

(m/=> rows->index [:=> [:cat [:maybe [:sequential :map]]] [:map-of :string :map]])

(m/=> rows->parents [:=> [:cat [:maybe [:sequential :map]]] [:map-of :string :string]])

(m/=> parent-chain
      [:function
       [:=> [:cat [:map-of :string :map] [:map-of :string :string] [:maybe :string]] Chain]
       [:=> [:cat [:map-of :string :map] [:map-of :string :string] [:maybe :string] pos-int?]
        Chain]])

(m/=> live-children [:=> [:cat [:map-of :string :string] [:maybe :string]] nat-int?])

(def PortRefusal
  "A reserved-port refusal: which port, the reserved set, and the free band."
  [:maybe [:map
           [:limit [:= :reserved-port]]
           [:port pos-int?]
           [:reserved [:sequential pos-int?]]
           [:free-band-from pos-int?]
           [:message :string]]])

(m/=> reserved-ports [:=> [:cat [:maybe [:sequential :any]]] [:set pos-int?]])

(m/=> ports-named [:=> [:cat [:maybe :map]] [:maybe [:sequential pos-int?]]])

(m/=> reserved-port-refusal
      [:=> [:cat [:maybe :map] [:sequential pos-int?]] PortRefusal])

(m/=> reserved-port-refusal-verb
      [:=> [:cat Verb [:maybe :map] [:sequential pos-int?]] PortRefusal])

(m/=> parent-depth [:=> [:cat Chain] nat-int?])

(m/=> child-depth [:=> [:cat nat-int?] pos-int?])

(m/=> depth-refusal [:=> [:cat [:maybe :map] Chain Limits] RecursionRefusal])

(m/=> fanout-refusal
      [:=> [:cat [:maybe :map] [:maybe :string] [:maybe nat-int?] Limits] RecursionRefusal])

(m/=> depth-and-fanout-verdict
      [:=> [:cat [:maybe :map] [:maybe :string] Chain [:maybe nat-int?] Limits]
       RecursionRefusal])

(m/=> depth-and-fanout-refusal
      [:=> [:cat Verb [:maybe :map]] RecursionRefusal])
