(ns hive-agent.crdts.cdvcs
  "CDVCS (Commit-DAG Version Control System) CRDT wrapper.

   Git-like branching CRDT: commits form a content-addressed DAG, merges
   produce new commits with multiple parents, branches are named heads.
   Models hypothesis branches in the swarm (an earlier design decision:
   hypothesis = branch, merge = accept).

   Commit IDs: deterministic content-hashes over (parents, payload, branch).
   This makes the structure CRDT-correct: two peers that independently
   create the same logical commit produce the same id, so the union-merge
   is idempotent and commutative.

   State shape:
     {:commits  {commit-id {:parents [id...] :payload p :branch b}}
      :branches {branch-name #{commit-id...}}   ;; concurrent heads allowed
      :root     commit-id}

   Branch heads are stored as a set of concurrent tip ids — a CRDT-safe
   representation of unmerged divergence. `merge!` unifies them into a new
   commit whose parents are the prior heads.

   Stratification: pure values. No wall-clock, no IO. All ops return
   Result; never throw."
  (:refer-clojure :exclude [merge])
  (:require [clojure.set]
            [hive-dsl.result :as r]
            [hive-agent.crdts.schema :as crdtschema]
            [malli.core :as m]))

(def ^:private root-id "root")

(defn- cdvcs?
  [x]
  (and (map? x)
       (map? (:commits x))
       (map? (:branches x))
       (= root-id (:root x))))

(defn new-cdvcs
  "Create a new empty CDVCS with a single root commit on branch :main."
  []
  {:commits  {root-id {:parents [] :payload nil :branch :main}}
   :branches {:main #{root-id}}
   :root     root-id})

(defn- commit-id
  "Deterministic content-hash for a commit. Stable across peers given the
   same logical inputs."
  [parents payload branch]
  (let [s (pr-str [(vec (sort parents)) payload branch])]
    (-> (java.security.MessageDigest/getInstance "SHA-1")
        (.digest (.getBytes ^String s "UTF-8"))
        (->> (map #(format "%02x" (bit-and 0xff %))) (apply str)))))

(defn heads
  "Return map {branch-name -> #{commit-id}} of current branch heads.
   Each branch may have multiple heads if concurrent commits have not
   yet been merged. Returns Result<map>."
  [c]
  (r/try-effect*
   :crdt/cdvcs-heads
   (when-not (cdvcs? c) (throw (ex-info "not a cdvcs" {:got c})))
   (:branches c)))

(defn commit
  "Add a commit on the given branch with explicit parent ids. Parents must
   already exist in the DAG. Returns Result<{:cdvcs c :id new-id}>."
  [c branch parent-ids payload]
  (r/try-effect*
   :crdt/cdvcs-commit
   (when-not (cdvcs? c) (throw (ex-info "not a cdvcs" {:got c})))
   (let [parents (vec parent-ids)
         missing (remove #(contains? (:commits c) %) parents)]
     (when (seq missing)
       (throw (ex-info "unknown parents" {:missing missing})))
     (let [id   (commit-id parents payload branch)
           new-c (-> c
                     (assoc-in [:commits id]
                               {:parents parents :payload payload :branch branch})
                     (update-in [:branches branch]
                                (fnil clojure.set/difference #{}) (set parents))
                     (update-in [:branches branch]
                                (fnil conj #{}) id))]
       {:cdvcs new-c :id id}))))

(defn branch
  "Create a new named branch pointing at the given commit (must exist).
   Returns Result<cdvcs>."
  [c branch-name commit-id]
  (r/try-effect*
   :crdt/cdvcs-branch
   (when-not (cdvcs? c) (throw (ex-info "not a cdvcs" {:got c})))
   (when-not (contains? (:commits c) commit-id)
     (throw (ex-info "unknown commit" {:id commit-id})))
   (assoc-in c [:branches branch-name] #{commit-id})))

(defn merge
  "Three-way merge of two branch heads into a new merge commit on
   `target-branch`. The new commit has both prior heads as parents and
   replaces them.  `resolver` is a pure fn (parent-payloads) -> payload.
   Returns Result<{:cdvcs c :id new-id}>."
  [c branch-a branch-b resolver]
  (r/try-effect*
   :crdt/cdvcs-merge
   (when-not (cdvcs? c) (throw (ex-info "not a cdvcs" {:got c})))
   (let [heads-a (get-in c [:branches branch-a])
         heads-b (get-in c [:branches branch-b])
         parents (vec (concat heads-a heads-b))]
     (when (empty? parents)
       (throw (ex-info "no heads to merge" {:a branch-a :b branch-b})))
     (let [pls (mapv #(get-in c [:commits % :payload]) parents)
           payload (resolver pls)
           id (commit-id parents payload branch-a)
           new-c (-> c
                     (assoc-in [:commits id]
                               {:parents parents :payload payload :branch branch-a})
                     (assoc-in [:branches branch-a] #{id})
                     (update :branches clojure.core/dissoc branch-b))]
       {:cdvcs new-c :id id}))))

(defn log
  "Return seq of commits reachable from `branch`'s heads (DFS, no dups).
   Returns Result<vec<commit-id>>."
  [c branch]
  (r/try-effect*
   :crdt/cdvcs-log
   (when-not (cdvcs? c) (throw (ex-info "not a cdvcs" {:got c})))
   (let [heads (get-in c [:branches branch] #{})]
     (loop [stack (vec heads) seen #{} out []]
       (if (empty? stack)
         out
         (let [id (peek stack) stack' (pop stack)]
           (if (seen id)
             (recur stack' seen out)
             (let [parents (get-in c [:commits id :parents] [])]
               (recur (into stack' parents) (conj seen id) (conj out id))))))))))

(defn merge-states
  "CRDT merge of two CDVCS values: union of commits + union of per-branch
   head sets, then prune dominated heads (any head that is an ancestor of
   another head on the same branch is removed). Commutative, idempotent,
   associative. Returns Result<cdvcs>."
  [a b]
  (r/try-effect*
   :crdt/cdvcs-merge-states
   (when-not (and (cdvcs? a) (cdvcs? b))
     (throw (ex-info "not cdvcses" {:a a :b b})))
   (let [commits (clojure.core/merge (:commits a) (:commits b))
         all-branches (clojure.set/union (set (keys (:branches a)))
                                         (set (keys (:branches b))))
         ancestors (fn [id]
                     (loop [stack [id] seen #{}]
                       (if (empty? stack)
                         seen
                         (let [x (peek stack)]
                           (if (seen x)
                             (recur (pop stack) seen)
                             (recur (into (pop stack)
                                          (get-in commits [x :parents] []))
                                    (conj seen x)))))))
         prune (fn [head-set]
                 (let [anc-of (into {} (map (fn [h] [h (disj (ancestors h) h)])) head-set)]
                   (into #{} (remove (fn [h]
                                       (some (fn [other]
                                               (and (not= other h)
                                                    (contains? (anc-of other) h)))
                                             head-set)))
                         head-set)))
         branches (into {}
                        (map (fn [bn]
                               [bn (prune (clojure.set/union
                                           (get-in a [:branches bn] #{})
                                           (get-in b [:branches bn] #{})))]))
                        all-branches)]
     {:commits commits :branches branches :root root-id})))

;; Contracts — inert data until a scoped malli.instrument enables them.
;; `merge` shadows clojure.core here, hence the fully-qualified target.
(m/=> new-cdvcs [:=> [:cat] crdtschema/Cdvcs])
(m/=> heads [:=> [:cat :any] :map])
(m/=> commit [:=> [:cat :any :any :any :any] :map])
(m/=> branch [:=> [:cat :any :any :any] :map])
(m/=> hive-agent.crdts.cdvcs/merge [:=> [:cat :any :any] :map])
(m/=> log [:=> [:cat :any :any] :map])
(m/=> merge-states [:=> [:cat :any :any] :map])
