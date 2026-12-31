;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;; Moved from hive-mcp.swarm.claim.span (hive-mcp).

(ns hive-agent.swarm.claim.span
  "What a swarm agent claims, narrowed from a file to a span of one.

   WHY THIS EXISTS
   ===============
   `:claim/file` carries `:db/unique :db.unique/identity`, so the claim registry
   admits exactly ONE claim per file. Two lings touching two unrelated defns in
   a 900-line namespace serialize against each other for no reason, and the
   usual escape (a worktree per ling) trades the contention for a merge.

   Carto already knows where a form starts and stops, and already refuses a
   write whose fingerprint went stale. What was missing is a claim key at that
   same granularity. A span is that key.

   SAFETY VERSUS COORDINATION
   ==========================
   These are different jobs and only one of them is this namespace's.

   SAFETY is already solved: `carto write-form` resolves a structural address
   `@qn~fingerprint` and REFUSES to apply when the form it fingerprinted has
   changed underneath (see `sad-stale-fingerprint-address-is-refused`). A lost
   update cannot happen whether or not anybody claimed anything.

   COORDINATION is what spans buy: two agents finding out BEFORE they spend a
   model call that they are aiming at the same form, or at a form whose
   signature the other is about to change. Claims here are therefore ADVISORY.
   An expired or missing claim never makes a write unsafe, it only makes the
   collision expensive.

   THE THREE MODES
   ===============
   :file      the whole file, which is the old behaviour. Correct and necessary
              for a file carto has no index for: an .edn, a resource, a
              namespace mid-rename. A file claim conflicts with everything in
              that file, including every span inside it.
   :body      one form's interior. Conflicts only with another claim on the
              SAME qualified name. Two :body claims on different qns in one
              file do NOT conflict, which is the whole point.
   :signature the form's shape: arity, name, destructuring, the parts a caller
              can observe. Conflicts with :body and :signature on the same qn,
              AND with any claim on a CALLER of that qn, because changing an
              arity edits the callers whether or not the editor meant to.

   That last rule is why this reads the call graph. `callers-fn` is injected
   rather than required so the algebra stays pure and testable against a map,
   and so a caller can pass a carto lookup, a cached one, or a stub.

   WHERE A FILE IS
   ===============
   A raw path string is not a file identity: a relative and an absolute
   spelling of one file, or the same file seen from two git worktrees, used to
   compare unequal. `(span ctx x)` attaches the canonical identity from
   `hive-agent.swarm.claim.path` as :span/repo, :span/rel and :span/worktree,
   and `overlap` compares on repo plus rel whenever both sides carry it.

   The same repo and rel in DIFFERENT worktrees is reported as :cross-worktree,
   a WARNING and never a block: each checkout has its own bytes, so neither
   edit can clobber the other now. They meet at merge time, which is worth
   knowing before spending the tokens, not worth stopping for. `conflicts`
   returns only blocking collisions, `warnings` the cross-worktree ones, and
   `assess` both.

   `ctx` is {:resolver fn :cwd dir}; the resolver is the only IO and is
   injected, so the algebra stays pure. `default-context` wires the git-backed
   resolver. A span without the identity (a bare string through `(span x)`, a
   legacy row) keeps the old semantics, compared on its normalized path."
  (:require [clojure.string :as str]
            [hive-agent.swarm.claim.path :as path]))

;; =============================================================================
;; Schema
;; =============================================================================

(def modes
  "Claim modes, widest first. Order matters: `widen` takes the max."
  [:file :signature :body])

(def mode-rank
  "Higher rank subsumes lower. :file covers a whole file, so it outranks both
   form modes; :signature reaches callers, so it outranks :body."
  {:body 0 :signature 1 :file 2})

(def Span
  "A claimable region. `:qn` is nil exactly when `:mode` is :file.

   :span/repo, :span/rel and :span/worktree are the canonical identity, present
   only on a span built through `(span ctx x)`. A nil :span/repo with the key
   present means 'resolved, and outside any repository'."
  [:map
   [:span/file :string]
   [:span/mode (into [:enum] modes)]
   [:span/qn {:optional true} [:maybe :string]]
   [:span/repo {:optional true} [:maybe :string]]
   [:span/rel {:optional true} :string]
   [:span/worktree {:optional true} [:maybe :string]]])

;; =============================================================================
;; Construction
;; =============================================================================

(defn- clean-qn
  "A qualified name, or nil when there is not one. Whitespace is not a name:
   `not-empty` alone passes \"  \" through, which kept a :body mode alive with
   nothing to point at."
  [qn]
  (let [s (some-> qn str str/trim)]
    (when-not (str/blank? s) s)))

(defn file-span
  "The whole file. The old unit, kept because an unindexed file has no other."
  [file]
  {:span/file (str file) :span/mode :file :span/qn nil})

(defn form-span
  "One form in one file. `mode` is :body or :signature."
  ([file qn] (form-span file qn :body))
  ([file qn mode]
   {:span/file (str file)
    :span/mode (if (contains? mode-rank mode) mode :body)
    :span/qn   (clean-qn qn)}))

(defn default-context
  "The production context: the shared git-backed resolver, and `cwd` (the
   agent's working directory, which anchors relative paths) or the JVM's."
  ([] (default-context nil))
  ([cwd]
   {:resolver path/default-resolver
    :cwd      (or cwd (System/getProperty "user.dir"))}))

(defn canonical?
  "True when `s` carries a resolved identity."
  [s]
  (contains? s :span/repo))

(defn span
  "Coerce loose input into a Span. A map passes through, a bare string is a
   file claim, so every existing whole-file caller keeps working untouched.

   With a `ctx` ({:resolver fn :cwd dir}), the span also carries its canonical
   identity (:span/repo :span/rel :span/worktree). An already-canonical span is
   not re-resolved, so a held row resolved once stays resolved."
  ([x]
   (cond
     (map? x)    (let [m    (update x :span/file str)
                       qn   (clean-qn (:span/qn m))
                       mode (if (and (nil? qn) (not= :file (:span/mode m)))
                              ;; A form mode with no qn cannot name a form, so it
                              ;; degrades to the whole file rather than claiming
                              ;; nothing. Silently claiming less than asked is the
                              ;; one failure mode that loses an edit.
                              :file
                              (or (:span/mode m) :body))]
                   (assoc m :span/qn qn :span/mode mode))
     (string? x) (file-span x)
     :else       (file-span (str x))))
  ([ctx x]
   (let [s (span x)]
     (if (or (canonical? s) (nil? ctx))
       s
       (let [{:keys [repo rel worktree]}
             (path/canonical (:resolver ctx) (:cwd ctx) (:span/file s))]
         (assoc s :span/repo repo :span/rel rel :span/worktree worktree))))))

(defn key-of
  "Stable identity string for a span, for use as a registry unique key.
   A file claim keys on the path alone, so it still collides with the legacy
   `:claim/file` rows written before spans existed."
  [s]
  (let [{:span/keys [file qn mode]} (span s)]
    (if (or (= :file mode) (str/blank? (str qn)))
      file
      (str file "#" qn))))

(defn widen
  "The narrower of two modes loses. Used when one agent holds a span and asks
   to escalate it, so an escalation never silently narrows."
  [a b]
  (if (>= (get mode-rank a -1) (get mode-rank b -1)) a b))

;; =============================================================================
;; Conflict
;; =============================================================================

(defn placement
  "How two spans' files relate: nil (different files), :same (one file, one
   checkout) or :cross-worktree (one file of one repository, two checkouts).

   Canonical spans compare on repo plus rel. When either side lacks the
   identity the comparison falls back to normalized path strings, which is the
   pre-identity behaviour minus spelling noise like `./` and `x/..`.

   Public so `hive-agent.swarm.claim.reason` can assert file placement as a
   fact without restating these rules."
  [a b]
  (if (and (canonical? a) (canonical? b))
    (when (and (= (:span/repo a) (:span/repo b))
               (= (:span/rel a) (:span/rel b)))
      (if (and (:span/repo a)
               (not= (:span/worktree a) (:span/worktree b)))
        :cross-worktree
        :same))
    (when (= (path/normalize (:span/file a)) (path/normalize (:span/file b)))
      :same)))

(defn- file-mode? [s]
  (= :file (:span/mode s)))

(defn- signature? [s]
  (= :signature (:span/mode s)))

(defn- signature-reaches?
  "True when changing FROM's signature reaches TO: FROM is a :signature span
   whose callers include TO. CALLERS-FN nil disables the graph rule."
  [callers-fn from to]
  (boolean (and callers-fn from to
                (contains? (set (callers-fn from)) to))))

(defn- signature-collision
  "The :signature-vs-caller collision when one side's signature change reaches
   the other's form, else nil. The answer names WHICH side changes the
   signature as :changer, :a or :b."
  [callers-fn a b]
  (cond
    ;; Changing a's signature rewrites a's callers. If b sits on one of
    ;; them, the two edits land in the same text.
    (and (signature? a) (signature-reaches? callers-fn (:span/qn a) (:span/qn b)))
    {:reason :signature-vs-caller :qn (:span/qn a) :caller (:span/qn b) :changer :a}

    (and (signature? b) (signature-reaches? callers-fn (:span/qn b) (:span/qn a)))
    {:reason :signature-vs-caller :qn (:span/qn b) :caller (:span/qn a) :changer :b}))

(defn- local-overlap
  "The collision rules for two spans already known to share a file.

   A :signature-vs-caller answer names WHICH side changes the signature as
   :changer, :a or :b, so a refusal can say whether the holder or the
   requester is the one whose signature change reaches the other's form."
  [callers-fn a b]
  (let [qa (:span/qn a) qb (:span/qn b)]
    (cond
      ;; A whole-file claim is a blanket: it covers every span inside.
      (or (file-mode? a) (file-mode? b))
      {:reason :file-claim
       :qn     (or qa qb)}

      (= qa qb)
      {:reason :same-form :qn qa}

      :else
      (signature-collision callers-fn a b))))

(defn overlap
  "Why spans `a` and `b` collide, or nil when they do not.

   `callers-fn` maps a qualified name to a collection of qualified names that
   call it. It is consulted ONLY for a :signature span, because only a
   signature change reaches a caller. Passing nil disables the graph rule and
   leaves the purely local ones, which is the honest degradation when the carto
   index is cold: fewer conflicts reported, never a wrong one.

   Returns {:reason kw :qn s} so a refusal can say WHICH form and WHY, rather
   than the file-level 'someone else is in this file' that taught everyone to
   ignore it.

   When the two spans name one file of one repository through DIFFERENT
   worktrees, a collision that would have blocked is returned as
   {:reason :cross-worktree :severity :warning :underlying <the reason>}.
   `blocking?` is false for it."
  [callers-fn a b]
  (let [a (span a) b (span b)]
    (when-let [place (placement a b)]
      (when-let [why (local-overlap callers-fn a b)]
        (if (= :cross-worktree place)
          (assoc why
                 :reason     :cross-worktree
                 :underlying (:reason why)
                 :severity   :warning
                 :worktrees  [(:span/worktree a) (:span/worktree b)])
          why)))))

(defn blocking?
  "True when an `overlap` result forbids holding both spans at once."
  [why]
  (and (some? why) (not= :warning (:severity why))))

(defn conflicts?
  "True when two spans cannot be held at once by different agents. A
   cross-worktree overlap is a warning, so it is not a conflict."
  [callers-fn a b]
  (blocking? (overlap callers-fn a b)))

(defn- collisions
  "Each held span that collides with `wanted`, as the held span's identity
   merged with the overlap's reason. The overlap's :qn names the form the
   reason is about (for :signature-vs-caller, the form whose signature
   changes), so the held form itself is kept apart as :held-qn, and
   :changer (:held | :wanted) says which side changes the signature."
  [ctx callers-fn held wanted slave-id]
  (let [w (span ctx wanted)]
    (vec
     (for [h    held
           :let [hs  (span ctx h)
                 why (when (not= (:claim/slave h) slave-id)
                       (overlap callers-fn hs w))]
           :when why]
       (merge (cond-> {:file    (:span/file hs)
                       :qn      (:span/qn hs)
                       :held-qn (:span/qn hs)
                       :mode    (:span/mode hs)
                       :held-by (:claim/slave h)}
                (canonical? hs) (assoc :repo     (:span/repo hs)
                                       :rel      (:span/rel hs)
                                       :worktree (:span/worktree hs)))
              (cond-> why
                (:changer why) (update :changer {:a :held :b :wanted})))))))

(defn assess
  "Every collision between `wanted` and `held`, split into
   {:conflicts [blocking...] :warnings [cross-worktree...]}.

   With a `ctx`, both sides are canonicalized first, so relative, absolute and
   other-worktree spellings of one file meet. Without one, spans compare as
   given (canonical when they already carry the identity, by path otherwise)."
  ([callers-fn held wanted slave-id]
   (assess callers-fn held wanted slave-id nil))
  ([callers-fn held wanted slave-id ctx]
   (let [all (collisions ctx callers-fn held wanted slave-id)]
     {:conflicts (filterv blocking? all)
      :warnings  (filterv (complement blocking?) all)})))

(defn conflicts
  "Every held claim that blocks `wanted` for `slave-id`.

   `held` is a collection of maps carrying a span plus `:claim/slave`. A claim
   the requesting slave already holds is never a conflict with itself, which is
   what makes a re-claim idempotent and a retry cheap. Cross-worktree overlaps
   do not block and are left to `warnings`. See `assess` for `ctx`."
  ([callers-fn held wanted slave-id]
   (conflicts callers-fn held wanted slave-id nil))
  ([callers-fn held wanted slave-id ctx]
   (:conflicts (assess callers-fn held wanted slave-id ctx))))

(defn warnings
  "Held claims on the same file as `wanted` in ANOTHER worktree: edits that
   will meet at merge time. Never a reason to refuse. See `assess` for `ctx`."
  ([callers-fn held wanted slave-id]
   (warnings callers-fn held wanted slave-id nil))
  ([callers-fn held wanted slave-id ctx]
   (:warnings (assess callers-fn held wanted slave-id ctx))))

(defn explain
  "One line a refused agent can act on, naming the form and the reason."
  [{:keys [file qn held-by reason caller changer underlying worktree]}]
  (case reason
    :file-claim
    (str held-by " holds the whole of " file
         ", so no span inside it is free. That claim is either pre-span or the"
         " file is not indexed.")

    :same-form
    (str held-by " is already editing " qn " in " file ".")

    :signature-vs-caller
    (if (= :wanted changer)
      (str held-by " is editing " caller ", which calls " qn "; changing the"
           " signature of " qn " would rewrite it. Wait for that claim, or keep "
           qn "'s signature.")
      (str held-by " is changing the signature of " qn ", which rewrites its"
           " caller " caller ". Wait for that claim, or take " qn " instead."))

    :cross-worktree
    (str "Warning: " held-by " holds " (or qn file) " in another worktree"
         (when worktree (str " (" worktree ")"))
         " (" (name (or underlying :overlap)) "). Not blocking; the two edits"
         " meet at merge time.")

    (str held-by " holds a conflicting claim on " (or qn file) ".")))
