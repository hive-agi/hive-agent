;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.claim.reason
  "Claim conflicts and the wait-for graph as hive-logic rules, so every
   refusal carries the rule that fired and the facts it fired on.

   WHY THIS EXISTS
   ===============
   `hive-agent.swarm.claim.span` answers WHETHER two spans collide and names a
   reason. It cannot say why in terms a second reader can check: the call
   graph edge behind a :signature-vs-caller refusal is consulted and thrown
   away. Here the same algebra is stated as rules over a finite fact set and
   run to a fixpoint by `hive-logic.fixpoint`, which records the premises each
   derived fact consumed. A conflict's `:why` is that record, rendered flat.

   span.clj stays the ORACLE. The differential property in the test suite
   holds `conflicts` here to exactly the (holder, qn, reason) set of
   `span/conflicts` for generated spans and call graphs. Where the two could
   drift (file placement), this namespace asserts the answer of
   `span/placement` as a fact instead of restating it.

   THE VOCABULARY
   ==============
   Asserted (built by `facts`):
     [:claim/span sid file qn mode]       one span, by a row-local id
     [:claim/holds holder sid]            a held row
     [:claim/wants requester sid]         a wanted span
     [:claim/placed wsid hsid place]      `span/placement`: :same | :cross-worktree
     [:claim/calls caller callee]         from `callers-fn`, signature qns only
     [:claim/waits-on agent key]          a parked request (claim.waits shape)
     [:claim/holds-key key agent]         a held key (claim.waits shape)
   Derived (by `rules`):
     [:claim/overlaps wsid hsid reason qn caller]
     [:claim/blocks requester holder wsid hsid reason qn caller]
     [:claim/warns requester holder wsid hsid underlying qn caller]
     [:claim/waits-for a b]  [:claim/reaches a b]  [:claim/deadlock a]

   Predicates are namespaced because `hive-logic.schema/Fact` requires a
   qualified head. Span ids are [:held i] and [:wanted j], so two rows on one
   span stay two rows, as they are two entries in `span/conflicts`.

   RULES
   =====
   Every rule is a positive join over the fact set. The only comparisons are
   `=` and `not=` between ground terms already present, so each rule is
   monotone and invents nothing; the fixpoint terminates on a finite universe.
   The universe stays finite because `[:claim/calls ...]` is asked only for the
   qns of :signature spans in play, and kept only when the caller is in play.

   Several rules may fire for one pair (a mutual signature edge yields both
   directions). The rules state every reason; `conflicts` reports ONE per
   held row, choosing as span.clj's `cond` does: file-claim, same-form, then
   the held span's signature before the wanted one's.

   Pure: no atoms, no IO. `callers-fn` and `ctx` arrive as arguments."
  (:require [hive-agent.swarm.claim.span :as span]
            [hive-logic.fixpoint :as fp]
            [hive-logic.rule :as rule]))

;; =============================================================================
;; Facts
;; =============================================================================

(defn- held-id [i] [:held i])
(defn- wanted-id [j] [:wanted j])

(defn- wanted-seq
  "`wanted` as a vector of loose spans: one span (a map or a path string) or a
   collection of them."
  [wanted]
  (cond
    (nil? wanted)                         []
    (or (map? wanted) (string? wanted))   [wanted]
    :else                                 (vec wanted)))

(defn- span-fact
  [sid s]
  [:claim/span sid (:span/file s) (:span/qn s) (:span/mode s)])

(defn- call-facts
  "`[:claim/calls caller callee]` for every :signature qn in `spans`, keeping
   only callers that are themselves qns of `spans`. A caller outside the spans
   in play can never meet a rule, so leaving it out changes no answer and keeps
   the universe finite."
  [callers-fn spans]
  (when callers-fn
    (let [qns    (into #{} (keep :span/qn) spans)
          callee (into #{} (comp (filter #(= :signature (:span/mode %)))
                                 (keep :span/qn))
                       spans)]
      (for [q callee
            c (distinct (callers-fn q))
            :when (contains? qns c)]
        [:claim/calls c q]))))

(defn facts
  "The asserted fact set for `held` claims against `wanted` span(s).

   `held` is a collection of maps carrying a span plus `:claim/slave`, as
   `span/conflicts` takes. `wanted` is one span or a collection. `opts`:
     :slave-id    the requester of `wanted`
     :callers-fn  qn -> callers, consulted only for :signature spans
     :ctx         {:resolver fn :cwd dir}, canonicalizes both sides as
                  `span/assess` does
     :held-keys   [{:key k :agent a}], as `claim.waits` takes
     :waiting     [{:key k :agent a}], as `claim.waits` takes"
  [held wanted {:keys [slave-id callers-fn ctx held-keys waiting]}]
  (let [hs (mapv #(span/span ctx %) held)
        ws (mapv #(span/span ctx %) (wanted-seq wanted))]
    (-> #{}
        (into (map-indexed (fn [i s] (span-fact (held-id i) s))) hs)
        (into (map-indexed (fn [j s] (span-fact (wanted-id j) s))) ws)
        (into (map-indexed (fn [i h] [:claim/holds (:claim/slave h) (held-id i)])) held)
        (into (map-indexed (fn [j _] [:claim/wants slave-id (wanted-id j)])) ws)
        (into (for [[j w] (map-indexed vector ws)
                    [i h] (map-indexed vector hs)
                    :let  [place (span/placement h w)]
                    :when place]
                [:claim/placed (wanted-id j) (held-id i) place]))
        (into (call-facts callers-fn (concat hs ws)))
        (into (map (fn [{:keys [key agent]}] [:claim/holds-key key agent])) held-keys)
        (into (map (fn [{:keys [key agent]}] [:claim/waits-on agent key])) waiting))))

;; =============================================================================
;; Rules
;; =============================================================================

(defn- index
  "`facts` grouped by predicate."
  [facts]
  (group-by first facts))

(defn- span-index
  "Span facts keyed by span id."
  [ix]
  (into {} (map (fn [f] [(nth f 1) f])) (:claim/span ix)))

(defn- file-mode? [span-fact] (= :file (nth span-fact 4)))
(defn- signature? [span-fact] (= :signature (nth span-fact 4)))
(defn- qn-of [span-fact] (nth span-fact 3))

(defn- placed-pairs
  "Every placed (wanted, held) pair with both span facts present."
  [ix]
  (let [spans (span-index ix)]
    (for [[_ w h :as pl] (:claim/placed ix)
          :let  [sw (spans w) sh (spans h)]
          :when (and sw sh)]
      {:placed pl :w w :h h :sw sw :sh sh})))

(def file-claim
  "A whole-file span is a blanket over every span in its file."
  (rule/rule
   :file-claim :claim/overlaps
   (fn [facts]
     (for [{:keys [placed w h sw sh]} (placed-pairs (index facts))
           :when (or (file-mode? sh) (file-mode? sw))]
       [[:claim/overlaps w h :file-claim (or (qn-of sh) (qn-of sw)) nil]
        [placed sh sw]]))
   "Either span of a placed pair claims the whole file."))

(def same-form
  "Two form spans on one qualified name."
  (rule/rule
   :same-form :claim/overlaps
   (fn [facts]
     (for [{:keys [placed w h sw sh]} (placed-pairs (index facts))
           :when (and (not (file-mode? sh)) (not (file-mode? sw))
                      (= (qn-of sh) (qn-of sw)))]
       [[:claim/overlaps w h :same-form (qn-of sh) nil]
        [placed sh sw]]))
   "Two form spans of a placed pair name the same form."))

(def signature-vs-caller
  "A signature span against a span on one of its callers, in both directions,
   as `span/overlap` checks a then b."
  (rule/rule
   :signature-vs-caller :claim/overlaps
   (fn [facts]
     (let [ix    (index facts)
           calls (set (:claim/calls ix))]
       (for [{:keys [placed w h sw sh]} (placed-pairs ix)
             :when (and (not (file-mode? sh)) (not (file-mode? sw))
                        (not= (qn-of sh) (qn-of sw)))
             [sig-span other-span] [[sh sw] [sw sh]]
             :let  [call [:claim/calls (qn-of other-span) (qn-of sig-span)]]
             :when (and (signature? sig-span) (contains? calls call))]
         [[:claim/overlaps w h :signature-vs-caller (qn-of sig-span) (qn-of other-span)]
          [placed sig-span other-span call]])))
   "A placed pair where one span changes a signature the other calls."))

(defn- claim-pairs
  "Overlaps joined to the agents behind them: requester of the wanted span,
   holder of the held one, distinct, on a pair placed as `place`."
  [facts place]
  (let [ix     (index facts)
        placed (into {} (map (fn [[_ w h p :as f]] [[w h] [p f]])) (:claim/placed ix))
        wants  (group-by #(nth % 2) (:claim/wants ix))
        holds  (group-by #(nth % 2) (:claim/holds ix))]
    (for [[_ w h reason qn caller :as ov] (:claim/overlaps ix)
          :let  [[p pl] (placed [w h])]
          :when (= place p)
          [_ r :as want] (wants w)
          [_ o :as hold] (holds h)
          :when (not= r o)]
      {:r r :o o :w w :h h :reason reason :qn qn :caller caller
       :premises [want hold pl ov]})))

(def blocks
  "An overlap on one checkout, between two different agents, blocks."
  (rule/rule
   :blocks :claim/blocks
   (fn [facts]
     (for [{:keys [r o w h reason qn caller premises]} (claim-pairs facts :same)]
       [[:claim/blocks r o w h reason qn caller] premises]))
   "A requester is blocked by the holder of an overlapping span in its checkout."))

(def cross-worktree
  "An overlap across two checkouts of one repository is a warning."
  (rule/rule
   :cross-worktree :claim/warns
   (fn [facts]
     (for [{:keys [r o w h reason qn caller premises]} (claim-pairs facts :cross-worktree)]
       [[:claim/warns r o w h reason qn caller] premises]))
   "The same overlap in another worktree meets at merge time; it does not block."))

(def waits-for-claim
  "A blocked want is a wait on its holder."
  (rule/rule
   :waits-for-claim :claim/waits-for
   (fn [facts]
     (for [[_ r o :as b] (:claim/blocks (index facts))]
       [[:claim/waits-for r o] [b]]))
   "A requester blocked by a holder waits for it."))

(def waits-for-key
  "A parked agent waits for the holder of its key, as `claim.waits/blocked-byo`."
  (rule/rule
   :waits-for-key :claim/waits-for
   (fn [facts]
     (let [ix      (index facts)
           holders (group-by #(nth % 1) (:claim/holds-key ix))]
       (for [[_ a k :as wo] (:claim/waits-on ix)
             [_ _ b :as hk] (holders k)
             :when (not= a b)]
         [[:claim/waits-for a b] [wo hk]])))
   "An agent parked on a key waits for a different agent holding it."))

(def reaches-edge
  "A wait is a one-step reach."
  (rule/rule
   :reaches-edge :claim/reaches
   (fn [facts]
     (for [[_ a b :as e] (:claim/waits-for (index facts))]
       [[:claim/reaches a b] [e]]))
   "waits-for a b implies reaches a b."))

(def reaches-step
  "Reach extended by one wait, left-linear so a chain reads in wait order."
  (rule/rule
   :reaches-step :claim/reaches
   (fn [facts]
     (let [ix    (index facts)
           waits (group-by #(nth % 1) (:claim/waits-for ix))]
       (for [[_ a b :as r] (:claim/reaches ix)
             [_ _ c :as e] (waits b)]
         [[:claim/reaches a c] [r e]])))
   "reaches a b and waits-for b c imply reaches a c."))

(def deadlock
  "An agent that reaches itself is on a wait cycle."
  (rule/rule
   :deadlock :claim/deadlock
   (fn [facts]
     (for [[_ a b :as r] (:claim/reaches (index facts))
           :when (= a b)]
       [[:claim/deadlock a] [r]]))
   "reaches a a implies deadlock a."))

(def conflict-rules
  "The rules that decide whether a want collides with a held claim."
  (rule/registry [file-claim same-form signature-vs-caller blocks cross-worktree]))

(def wait-rules
  "The rules of the wait-for graph and its cycles."
  (rule/registry [waits-for-claim waits-for-key reaches-edge reaches-step deadlock]))

(def rules
  "Every rule of this namespace, as one registry value."
  (merge conflict-rules wait-rules))

(defn fixpoint
  "Run `registry` (default `rules`) over `seed` to a fixpoint. Rounds are
   bounded by the seed's size: a reach chain is no longer than the agents in
   it, and a conflict needs three rounds."
  ([seed] (fixpoint rules seed))
  ([registry seed]
   (fp/run registry seed {:max-rounds (+ 8 (count seed))})))

;; =============================================================================
;; Provenance
;; =============================================================================

(defn why
  "Compact provenance of `fact` in fixpoint `fx`, from `fp/trace`.

   {:fact f :rules [rule-id ...] :premises [asserted-fact ...]}: the rules
   that fired, outermost first, and the asserted facts at the leaves. Only the
   first recorded derivation of each node is walked, which is a complete
   reason, not every reason. Do not call it on a :claim/reaches or
   :claim/deadlock fact of a dense graph: `fp/trace` expands every derivation."
  [fx fact]
  (letfn [(walk [{:keys [source via] :as t}]
            (case source
              :asserted {:rules [] :premises [(:fact t)]}
              :derived  (let [{:keys [rule-id premises]} (first via)
                              subs (mapv walk premises)]
                          {:rules    (into [rule-id] (mapcat :rules) subs)
                           :premises (into [] (mapcat :premises) subs)})
              {:rules [] :premises []}))]
    (let [{:keys [rules premises]} (walk (fp/trace fx fact))]
      {:fact     fact
       :rules    (vec (distinct rules))
       :premises (vec (distinct premises))})))

;; =============================================================================
;; Conflicts
;; =============================================================================

(def ^:private reason-rank
  "span.clj's `local-overlap` order."
  {:file-claim 0 :same-form 1 :signature-vs-caller 2})

(defn- pick
  "The one derived collision span.clj would report for a held row: the
   earliest reason, and for a signature the held span's own before the
   wanted one's."
  [held-qn fs]
  (first (sort-by (fn [[_ _ _ _ _ reason qn]]
                    [(reason-rank reason 3) (if (= qn held-qn) 0 1)])
                  fs)))

(defn- collision-map
  "The `span/conflicts` entry for a derived blocks or warns fact, including
   span.clj's :held-qn and, for :signature-vs-caller, :changer (:held when the
   held span's signature is the one changing, :wanted otherwise)."
  [fx hs ws [pred _ o w h reason qn caller :as f]]
  (let [s    (hs (second h))
        base (cond-> {:file    (:span/file s)
                      :qn      (:span/qn s)
                      :held-qn (:span/qn s)
                      :mode    (:span/mode s)
                      :held-by o}
               (span/canonical? s) (assoc :repo     (:span/repo s)
                                          :rel      (:span/rel s)
                                          :worktree (:span/worktree s)))
        why* (cond-> {:reason reason :qn qn}
               (= :signature-vs-caller reason)
               (assoc :caller  caller
                      :changer (if (= qn (:span/qn s)) :held :wanted)))
        why* (if (= :claim/warns pred)
               (assoc why*
                      :reason     :cross-worktree
                      :underlying reason
                      :severity   :warning
                      :worktrees  [(:span/worktree s)
                                   (:span/worktree (ws (second w)))])
               why*)
        m    (merge base why*)]
    (assoc m :message (span/explain m) :why (why fx f))))

(defn- collisions
  [fx hs ws pred]
  (->> (fp/facts-of fx pred)
       (group-by (fn [[_ _ _ w h]] [w h]))
       (sort-by key)
       (mapv (fn [[[_ h] fs]]
               (collision-map fx hs ws (pick (:span/qn (hs (second h))) fs))))))

(defn assess
  "Every collision between `wanted` and `held` for `slave-id`, split into
   {:conflicts [blocking...] :warnings [cross-worktree...]}, as `span/assess`
   does, each entry carrying `:message` and `:why`.

   `opts` is {:callers-fn f :ctx ctx}. `wanted` is one span or a collection;
   entries are ordered by wanted span, then by held row."
  [held wanted slave-id opts]
  (let [opts (assoc opts :slave-id slave-id)
        hs   (mapv #(span/span (:ctx opts) %) held)
        ws   (mapv #(span/span (:ctx opts) %) (wanted-seq wanted))
        fx   (fixpoint conflict-rules (facts held wanted opts))]
    {:conflicts (collisions fx hs ws :claim/blocks)
     :warnings  (collisions fx hs ws :claim/warns)}))

(defn conflicts
  "Every held claim that blocks `wanted` for `slave-id`: the contract of
   `span/conflicts` with `callers-fn` and `ctx` moved into `opts`
   ({:callers-fn f :ctx ctx}).

   Each entry is {:file :qn :mode :held-by :reason ...} exactly as span.clj
   builds it, plus `:message` (`span/explain`) and `:why`, the rules that
   fired and the asserted facts they rested on. A :signature-vs-caller entry's
   `:why` cites the `[:claim/calls caller callee]` fact; with no `callers-fn`
   that rule has nothing to fire on, so a cold graph reports fewer conflicts,
   never a wrong one."
  [held wanted slave-id opts]
  (:conflicts (assess held wanted slave-id opts)))

(defn warnings
  "Held claims on the same file as `wanted` in ANOTHER worktree, as
   `span/warnings`, with `:message` and `:why`. Never a reason to refuse."
  [held wanted slave-id opts]
  (:warnings (assess held wanted slave-id opts)))

;; =============================================================================
;; Deadlocks
;; =============================================================================

(defn- rotate
  "`cycle` rotated so its least agent (by string) comes first, the
   normal form `claim.waits/deadlocks` reports."
  [cycle]
  (let [n (count cycle)
        k (first (sort-by #(str (nth cycle %)) (range n)))]
    (vec (take n (drop k (concat cycle cycle))))))

(defn- simple-cycles
  "Every simple cycle through `start` over `succ`, each in wait order."
  [succ start]
  (letfn [(walk [node path seen]
            (mapcat (fn [nxt]
                      (cond
                        (= nxt start) [path]
                        (seen nxt)    []
                        :else         (walk nxt (conj path nxt) (conj seen nxt))))
                    (sort-by str (succ node))))]
    (walk start [start] #{start})))

(defn cycles
  "Every distinct wait cycle in fixpoint `fx`, each as
   {:cycle [a b ...] :why {...} :message s}: each agent waits for the next,
   the last for the first.

   Only agents the rules derived `[:claim/deadlock a]` for are walked. `:why`
   names that fact, the rule chain behind it (every cycle has at least two
   edges, so it always rests on :reaches-edge then :reaches-step), and per
   edge the provenance of its `[:claim/waits-for a b]` fact, so a key wait
   and a span block both show what they rest on."
  [fx]
  (let [stuck (into #{} (map second) (fp/facts-of fx :claim/deadlock))
        succ  (reduce (fn [m [_ a b]]
                        (if (and (stuck a) (stuck b)) (update m a (fnil conj #{}) b) m))
                      {}
                      (fp/facts-of fx :claim/waits-for))]
    (->> (sort-by str stuck)
         (mapcat #(simple-cycles succ %))
         (map rotate)
         distinct
         (mapv (fn [cyc]
                 (let [edges (map vector cyc (concat (rest cyc) [(first cyc)]))]
                   {:cycle   cyc
                    :why     {:fact  [:claim/deadlock (first cyc)]
                              :rules [:deadlock :reaches-step :reaches-edge]
                              :edges (mapv (fn [[a b]] (why fx [:claim/waits-for a b]))
                                           edges)}
                    :message (str "Deadlock: "
                                  (apply str (interpose " waits for "
                                                        (map str (concat cyc [(first cyc)]))))
                                  ".")}))))))

(defn deadlocks
  "Every distinct deadlock among `held` and `waiting` key facts, the input of
   `claim.waits/deadlocks`, as `cycles` entries. The `:cycle` vectors equal
   `claim.waits/deadlocks`'s, as a set.

   `opts` may add span claims ({:held-spans :wanted :slave-id :callers-fn
   :ctx}, as `facts` takes), whose blocks become waits too."
  ([held waiting] (deadlocks held waiting nil))
  ([held waiting {:keys [held-spans wanted] :as opts}]
   (cycles (fixpoint rules (facts held-spans wanted
                                  (assoc opts :held-keys held :waiting waiting))))))
