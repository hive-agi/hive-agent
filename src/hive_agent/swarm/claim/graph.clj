;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; Moved from hive-mcp.swarm.claim.graph (hive-mcp).

(ns hive-agent.swarm.claim.graph
  "The `callers-fn` that `hive-mcp.swarm.claim.span` asks for, backed by carto.

   WHY THIS IS RESOLVED AND NOT REQUIRED
   =====================================
   hive-carto is an addon, and the host's deps.edn never names one:
   hive-mcp has to build and run for someone who does not have it. So the
   lookup goes through `requiring-resolve` at call time and returns nil when
   carto is absent.

   That is not a workaround, it is the contract. `span/overlap` takes nil as
   'no graph available' and drops ONLY the signature-versus-caller rule. Every
   local rule still fires. The degradation is fewer conflicts reported, never a
   wrong one, so a host without carto coordinates slightly more coarsely
   instead of failing.

   WHERE CALLERS COME FROM: A PORT, TWO ADAPTERS, ONE UNION
   ========================================================
   `CallerSource` is the port. Two adapters fill it:

     edge-source  carto's stored :depends-on edges (`q/callers`). Cheap, but
                  only as complete as the last scan wrote them.
     refs-source  live clj-kondo references over the scope's source roots,
                  the same analysis `carto refs :source live` runs. Complete
                  for literal calls, but a whole-scope analysis costs seconds.

   The default source is their UNION. Measured 2026-11-16 (an earlier bug report, docs/span-callers-measurement.md): over 20 qns in
   hive-agent and hive-mcp, live refs found 211 call-site occurrences and the
   stored edges held 0 of them, plus 1 stale edge. Edges alone made the
   signature rule silently inert. A union can only ADD callers, so it can only
   report MORE conflicts, never fewer than edges alone did.

   The refs adapter never makes a claim wait on clj-kondo: its per-scope index
   is rebuilt in the background when stale, and a lookup answers from the last
   index it has (or [] before the first one lands). A claim checked during that
   first window under-reports, which is the safe direction described above.

   CACHING
   =======
   A claim check asks for the callers of a handful of qns and does it while
   another agent may be waiting, so the answer is memoized per scope for
   `ttl-ms`. The graph moves when somebody writes a form, which is exactly when
   a stale answer is cheap: a missed edge means one conflict goes unreported
   and the write still cannot corrupt anything, because the fingerprint CAS in
   carto is what actually guards the bytes."
  (:require [clojure.string :as str]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Port
;; =============================================================================

(defprotocol CallerSource
  "Port: who calls a qualified name.

   Laws every implementation obeys (the conformance suite in
   hive-agent.swarm.claim.graph-test checks them against the stub AND the real
   adapters, so a test that uses the stub is testing something the real
   adapters also do):
     - `caller-qns` answers a vector of distinct 'ns/name' strings;
     - the qn itself is never among its own callers;
     - an unknown qn answers [];
     - the same question asked twice, with nothing changed, answers the same."
  (source-available? [src]
    "True when this source can answer at all on this host.")
  (caller-qns [src scope qn]
    "Callers of `qn` within `scope` (nil = the default scope), or throws."))

(defn- clean
  "The law-abiding shape of an answer: distinct qn strings, minus `qn`."
  [qn callers]
  (into [] (comp (map str) (remove #(= % (str qn))) (distinct)) callers))

;; =============================================================================
;; Stub adapter (tests, and hosts that want a fixed graph)
;; =============================================================================

(defrecord MapSource [graph]
  CallerSource
  (source-available? [_] true)
  (caller-qns [_ _scope qn] (clean qn (get graph (str qn) []))))

(defn map-source
  "A CallerSource answering from a literal {callee-qn [caller-qn ...]} map."
  [graph]
  (->MapSource (into {} (map (fn [[k v]] [(str k) (vec v)])) graph)))

;; =============================================================================
;; Edge adapter: carto's stored :depends-on edges
;; =============================================================================

(defn- carto-callers-fn
  "carto's `q/callers`, or nil when carto is not on the classpath."
  []
  (try
    (requiring-resolve 'hive-carto.cartography.q/callers)
    (catch Throwable t
      (log/debug "carto not available for claim graph:" (ex-message t))
      nil)))

(defrecord EdgeSource []
  CallerSource
  (source-available? [_] (some? (carto-callers-fn)))
  (caller-qns [_ scope qn]
    (if-let [f (carto-callers-fn)]
      (clean qn (keep :qn (if scope (f qn scope) (f qn))))
      [])))

(defn edge-source
  "A CallerSource over carto's stored :depends-on edges."
  []
  (->EdgeSource))

;; =============================================================================
;; Refs adapter: live clj-kondo references
;; =============================================================================

(defn usages->index
  "{callee-qn #{caller-qn ...}} from clj-kondo :var-usages.

   Only usages inside a def count (a top-level :refer or ns-form mention has
   no caller form to conflict with), and a def never calls itself here. The
   set collapses the duplicate rows clj-kondo emits per .cljc dialect."
  [var-usages]
  (persistent!
   (reduce (fn [idx {:keys [from from-var to name]}]
             (if (or (nil? to) (nil? name) (str/blank? (str from-var)))
               idx
               (let [callee (str to "/" name)
                     caller (str from "/" from-var)]
                 (if (= callee caller)
                   idx
                   (assoc! idx callee (conj (get idx callee #{}) caller))))))
           (transient {})
           var-usages)))

(defn- kondo-analyze
  "carto's pure clj-kondo run (paths -> {:var-usages ..} | {:error ..}), or nil
   when carto is absent."
  []
  (try (requiring-resolve 'hive-carto.carto-editing.kondo-cache/analyze)
       (catch Throwable _ nil)))

(defn- scope-paths
  "carto's scope -> absolute source roots, or nil when carto is absent."
  []
  (try (requiring-resolve 'hive-carto.cartography.search-paths/scope->search-paths)
       (catch Throwable _ nil)))

(defn- analyze-of
  "The injected analyzer, else carto's, resolved now (carto may load late)."
  [src]
  (or (:analyze src) (kondo-analyze)))

(defn- paths-of-fn
  "The injected scope -> paths fn, else carto's, resolved now."
  [src]
  (or (:paths-of src) (scope-paths)))

(defn- build-index
  "The callee -> callers index for `scope`, or throws."
  [src scope]
  (let [paths ((paths-of-fn src) scope)]
    (if (empty? paths)
      {}
      (let [ana ((analyze-of src) (vec paths))]
        (when (:error ana)
          (throw (ex-info (str "claim graph: refs analysis failed: " (:error ana))
                          {:scope scope})))
        (usages->index (:var-usages ana))))))

(defn- refresh!
  "Rebuild the index for `scope`. At most one rebuild per scope at a time; a
   failed rebuild keeps the previous index."
  [{:keys [state async?] :as src} scope]
  (let [[old _] (swap-vals! state update scope assoc :pending? true)]
    (when-not (get-in old [scope :pending?])
      (let [job (fn []
                  (try
                    (let [idx (build-index src scope)]
                      (swap! state assoc scope {:at (System/currentTimeMillis) :index idx}))
                    (catch Throwable t
                      (log/debug "claim graph: refs index failed for" scope (ex-message t))
                      (swap! state update scope dissoc :pending?))))]
        (if async? (future (job)) (job))))))

(defrecord RefsSource [state analyze paths-of ttl-ms async?]
  CallerSource
  (source-available? [this]
    (and (some? (analyze-of this)) (some? (paths-of-fn this))))
  (caller-qns [this scope qn]
    (if-not (source-available? this)
      []
      (let [{:keys [at]} (get @state scope)]
        (when (or (nil? at) (>= (- (System/currentTimeMillis) at) ttl-ms))
          (refresh! this scope))
        (clean qn (sort (get-in @state [scope :index (str qn)])))))))

(defn refs-source
  "A CallerSource over live clj-kondo references, indexed per scope.

   opts (all optional; absent ones resolve carto's analyzer at call time):
     :analyze   paths -> {:var-usages [..]} | {:error str}
     :paths-of  scope -> [abs source dir ...]
     :ttl-ms    index lifetime (default 60000)
     :async?    rebuild in the background (default true). false rebuilds on
                the asking thread, for tests and for a deliberate warm-up."
  ([] (refs-source nil))
  ([{:keys [analyze paths-of ttl-ms async?] :or {ttl-ms 60000 async? true}}]
   (->RefsSource (atom {}) analyze paths-of ttl-ms async?)))

;; =============================================================================
;; Union
;; =============================================================================

(defrecord UnionSource [sources]
  CallerSource
  (source-available? [_] (boolean (some source-available? sources)))
  (caller-qns [_ scope qn]
    (clean qn (mapcat (fn [s]
                        (try (when (source-available? s) (caller-qns s scope qn))
                             (catch Throwable t
                               (log/debug "claim graph: a caller source failed for" qn
                                          (ex-message t))
                               [])))
                      sources))))

(defn union-source
  "A CallerSource answering every caller any of `sources` knows. A failing
   member contributes nothing instead of failing the union."
  [sources]
  (->UnionSource (vec sources)))

(defn default-source
  "Stored edges unioned with live references: see the ns docstring."
  []
  (union-source [(edge-source) (refs-source)]))

;; =============================================================================
;; Installed source + memoized lookup
;; =============================================================================

(def ^:dynamic *ttl-ms*
  "How long a callers answer stays good. Short, because it is only ever used to
   decide whether to make an agent wait."
  10000)

(defonce ^:private cache
  ;; {[scope qn] {:at epoch-ms :callers [qn ...]}}
  (atom {}))

(defn reset-cache!
  "Drop every memoized answer. For tests, and for after a rescan."
  []
  (reset! cache {}))

(defonce ^:private installed
  (atom nil))

(defn source
  "The CallerSource in use: the installed one, else the default."
  []
  (or @installed (reset! installed (default-source))))

(defn set-source!
  "Install `src` as the CallerSource (nil restores the default on next use).
   Drops every memoized answer. Answers the previously installed source."
  [src]
  (let [[prev _] (reset-vals! installed src)]
    (reset-cache!)
    prev))

(defn available?
  "True when the signature-versus-caller rule can be evaluated at all."
  []
  (boolean (source-available? (source))))

(defn- fetch
  "Callers of `qn` as a vector of qualified-name strings, [] on any failure.

   A throwing or cold index must not fail a claim: an agent that cannot be told
   about a conflict should still be allowed to work, because the write path
   refuses a stale fingerprint regardless."
  [scope qn]
  (try
    (caller-qns (source) scope qn)
    (catch Throwable t
      (log/debug "claim graph: callers lookup failed for" qn (ex-message t))
      [])))

(defn callers
  "Memoized callers of `qn` within `scope`."
  [scope qn]
  (let [k   [scope qn]
        now (System/currentTimeMillis)
        hit (get @cache k)]
    (if (and hit (< (- now (:at hit)) *ttl-ms*))
      (:callers hit)
      (let [v (fetch scope qn)]
        (swap! cache assoc k {:at now :callers v})
        v))))

(defn callers-fn
  "A `(fn [qn] -> [qn ...])` bound to `scope`, or nil when no source can answer.

   Returning nil rather than a function that always answers [] is deliberate:
   `span/overlap` distinguishes 'no graph' from 'no callers', and only the
   first is allowed to silently skip the rule."
  [scope]
  (when (available?)
    (fn [qn] (callers scope qn))))
