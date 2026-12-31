;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.claim.schedule
  "Waves for a set of jobs, from the spans each job will claim.

   A job is {:job/id id :job/spans [span-like] :job/depends-on [id]
   :job/agent id}. Two jobs collide when a span of one blocks a span of the
   other (`span/overlap`, cross-worktree warnings excluded). A wave holds jobs
   whose dependencies sit in earlier waves and that do not collide with each
   other. A job that declares no spans collides with nothing.

   `plan` returns the fewest waves when at most `:exact-limit` jobs are
   placeable, by dynamic programming over the set of finished jobs. Above the
   limit it packs each wave greedily in manifest order and reports
   `:optimal? false`.

   Pure. `callers-fn` and `ctx` are the ones `span/overlap` and `span/span`
   take; nil for either is accepted."
  (:require [hive-agent.swarm.claim.span :as span])
  (:import [java.util HashMap]))

(def default-exact-limit
  "Largest placeable job count solved exactly."
  16)

(def Job
  [:map
   [:job/id :any]
   [:job/spans {:optional true} [:maybe [:sequential :any]]]
   [:job/depends-on {:optional true} [:maybe [:sequential :any]]]
   [:job/agent {:optional true} :any]])

(def Plan
  [:map
   [:waves [:vector [:vector :any]]]
   [:optimal? :boolean]
   [:collisions [:vector :map]]
   [:blocked [:vector :map]]
   [:deferred [:vector :any]]
   [:unplaced [:vector :any]]])

;; =============================================================================
;; Collect: spans, collisions, dependencies
;; =============================================================================

(defn- spans-of [ctx job]
  (mapv #(span/span ctx %) (:job/spans job)))

(defn- collide
  "The first blocking overlap between two span vectors, or nil."
  [callers-fn xs ys]
  (first (for [x xs
               y ys
               :let [why (span/overlap callers-fn x y)]
               :when (span/blocking? why)]
           (assoc why :file (:span/file x)))))

(defn collision
  "Why jobs `a` and `b` cannot share a wave, as `span/overlap` reports it plus
   :file, or nil when they can."
  ([callers-fn a b] (collision callers-fn a b nil))
  ([callers-fn a b ctx]
   (collide callers-fn (spans-of ctx a) (spans-of ctx b))))

(defn- collision-pairs
  "[[i j why] ...] for every colliding pair of job indices, i < j."
  [callers-fn spans]
  (let [n (count spans)]
    (vec (for [i (range n)
               j (range (inc i) n)
               :let [why (collide callers-fn (spans i) (spans j))]
               :when why]
           [i j why]))))

(defn- adjacency
  "Vector of index sets: adjacency[i] holds every job colliding with i."
  [n pairs]
  (reduce (fn [adj [i j _]]
            (-> adj (update i conj j) (update j conj i)))
          (vec (repeat n #{}))
          pairs))

(defn- dependency-sets
  "Vector of index sets: deps[i] holds the indices job i depends on. An id
   outside `jobs` counts as satisfied."
  [jobs]
  (let [id->i (into {} (map-indexed (fn [i j] [(:job/id j) i])) jobs)]
    (mapv (fn [j] (into #{} (keep id->i) (:job/depends-on j))) jobs)))

(defn- held-conflicts
  "Blocking conflicts between each job's spans and `held`, per job index."
  [callers-fn ctx held jobs spans]
  (mapv (fn [job ss]
          (into [] (mapcat #(span/conflicts callers-fn held % (:job/agent job) ctx)) ss))
        jobs spans))

;; =============================================================================
;; Promote: which jobs can be placed at all
;; =============================================================================

(defn- closure
  "Indices of `candidates` whose dependencies are met by `satisfied` plus the
   closure itself."
  [deps candidates satisfied]
  (loop [done #{}]
    (let [more (into done
                     (filter (fn [i] (every? #(or (done %) (satisfied %)) (deps i))))
                     candidates)]
      (if (= more done) done (recur more)))))

(defn- partition-jobs
  "{:live #{i} :blocked #{i} :deferred #{i} :cyclic #{i}}. :blocked collide
   with a held claim, :deferred depend on a blocked job, :cyclic sit on or
   behind a dependency cycle."
  [n deps blocked]
  (let [all      (set (range n))
        free     (remove blocked all)
        live     (closure deps free #{})
        acyclic  (closure deps free blocked)]
    {:live     live
     :blocked  blocked
     :deferred (set (remove live acyclic))
     :cyclic   (set (remove acyclic free))}))

;; =============================================================================
;; Pipeline: greedy packing
;; =============================================================================

(defn- greedy-waves
  "Waves of `order` (indices, manifest order): each wave takes every ready job
   that collides with no job already in it."
  [adj deps order]
  (loop [done #{} remaining (vec order) acc []]
    (let [wave (reduce (fn [w i]
                         (if (and (every? done (deps i)) (not-any? (adj i) w))
                           (conj w i)
                           w))
                       []
                       remaining)]
      (if (empty? wave)
        acc
        (recur (into done wave)
               (filterv (complement (set wave)) remaining)
               (conj acc wave))))))

;; =============================================================================
;; Pipeline: exact, by dynamic programming over finished-job masks
;; =============================================================================

(defn- mask ^long [indices]
  (reduce (fn [^long m i] (bit-set m i)) 0 indices))

(defn- bits [^long m]
  (loop [m m acc []]
    (if (zero? m)
      acc
      (let [i (Long/numberOfTrailingZeros m)]
        (recur (bit-clear m i) (conj acc i))))))

(defn- maximal-independent
  "Every maximal independent subset of mask `p` under `adj` (vector of masks),
   as masks. Bron-Kerbosch with a pivot, on the complement graph."
  [adj ^long p]
  (letfn [(walk [^long r ^long p ^long x acc]
            (if (zero? (bit-or p x))
              (conj acc r)
              (let [u (Long/numberOfTrailingZeros (bit-or p x))]
                (loop [cand (bit-and p (bit-set (long (adj u)) u))
                       p    p
                       x    x
                       acc  acc]
                  (if (zero? cand)
                    acc
                    (let [v    (Long/numberOfTrailingZeros cand)
                          keep (bit-not (bit-set (long (adj v)) v))
                          acc  (walk (bit-set r v) (bit-and p keep) (bit-and x keep) acc)]
                      (recur (bit-clear cand v) (bit-clear p v) (bit-set x v) acc)))))))]
    (walk 0 p 0 [])))

(defn- exact-waves
  "The fewest waves for jobs 0..m-1 under mask vectors `adj` and `deps`, as a
   vector of index vectors. Ties keep the wave found first, which holds the
   lowest ready job."
  [m adj deps]
  (let [full  (mask (range m))
        memo  (HashMap.)
        ready (fn [^long done]
                (mask (filter (fn [i]
                                (and (not (bit-test done i))
                                     (= (long (deps i)) (bit-and (long (deps i)) done))))
                              (range m))))
        solve (fn solve [^long done]
                (cond
                  (= done full)             []
                  (.containsKey memo done)  (.get memo done)
                  :else
                  (let [best (reduce (fn [best ^long w]
                                       (let [c (into [w] (solve (bit-or done w)))]
                                         (if (or (nil? best) (< (count c) (count best)))
                                           c
                                           best)))
                                     nil
                                     (maximal-independent adj (ready done)))]
                    (.put memo done best)
                    best)))]
    (mapv bits (solve 0))))

(defn- solve-live
  "Waves over the `live` indices: exact when they fit `exact-limit`, greedy
   otherwise. {:waves [[i]] :optimal? bool}."
  [adj deps live exact-limit]
  (let [order (vec (sort live))]
    (if (<= (count order) (min 62 exact-limit))
      (let [pos   (into {} (map-indexed (fn [k i] [i k])) order)
            remap (fn [s] (mask (keep pos s)))
            waves (exact-waves (count order)
                               (mapv #(remap (adj %)) order)
                               (mapv #(remap (deps %)) order))]
        {:waves    (mapv (fn [w] (mapv order w)) waves)
         :optimal? true})
      {:waves    (greedy-waves adj deps order)
       :optimal? false})))

;; =============================================================================
;; Public
;; =============================================================================

(defn plan
  "Schedule `jobs` (manifest order) into waves.

   opts:
     :callers-fn   qn -> caller qns, for the signature-versus-caller rule
     :ctx          {:resolver :cwd}, canonical file identity
     :held         claim rows (span plus :claim/slave) held outside `jobs`
     :exact-limit  largest placeable job count solved exactly

   Returns
     :waves       [[job-id]] each wave in manifest order
     :optimal?    true when the wave count is the minimum
     :collisions  [{:jobs [a b] :reason ...}] every colliding pair
     :blocked     [{:job/id id :conflicts [...]}] jobs a held claim blocks
     :deferred    [job-id] jobs that depend on a blocked job
     :unplaced    [job-id] jobs on or behind a dependency cycle"
  ([jobs] (plan jobs nil))
  ([jobs {:keys [callers-fn ctx held exact-limit]
          :or   {exact-limit default-exact-limit}}]
   (let [jobs    (vec jobs)
         n       (count jobs)
         id      (fn [i] (:job/id (jobs i)))
         spans   (mapv #(spans-of ctx %) jobs)
         pairs   (collision-pairs callers-fn spans)
         adj     (adjacency n pairs)
         deps    (dependency-sets jobs)
         against (if (seq held)
                   (held-conflicts callers-fn ctx held jobs spans)
                   (vec (repeat n [])))
         blocked (into #{} (filter #(seq (against %))) (range n))
         {:keys [live deferred cyclic]} (partition-jobs n deps blocked)
         {:keys [waves optimal?]}       (solve-live adj deps live exact-limit)
         ids     (fn [s] (mapv id (sort s)))]
     {:waves      (mapv #(mapv id %) waves)
      :optimal?   optimal?
      :collisions (mapv (fn [[i j why]] (assoc why :jobs [(id i) (id j)])) pairs)
      :blocked    (mapv (fn [i] {:job/id (id i) :conflicts (against i)}) (sort blocked))
      :deferred   (ids deferred)
      :unplaced   (ids cyclic)})))
