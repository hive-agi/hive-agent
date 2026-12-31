;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.kill-tree
  "Structured cancellation: the order in which a ling tree is torn down.

   Killing a ling must cancel its descendants, or they outlive the parent that
   was supposed to collect them. This namespace is the PURE half of that rule:
   given the slave rows (each naming its parent) and a root id, it answers the
   ordered kill plan. The effectful half (swarm.tools.agent.kill) walks it.

   Plan invariants:
     - every descendant of the root appears exactly once, the root last;
     - each child precedes its parent (leaves first), so no ling is left
       running under a parent that is already gone;
     - a malformed parent cycle cannot loop the walk (a visited id is skipped);
     - the walk stops `max-depth` levels below the root.")

(def default-max-depth
  "Hard bound on the descendant walk. No real ling hierarchy is near this deep;
   the bound exists so a corrupt registry cannot make a kill unbounded."
  32)

;; =============================================================================
;; Row reading
;; =============================================================================

(defn row-id
  "Slave id of a registry row."
  [row]
  (:slave/id row))

(defn row-parent
  "Parent id of a slave row. Queries normalize :slave/parent to the parent's id;
   a raw entity map nests it, and world snapshots carry :slave/parent-id."
  [row]
  (let [p (or (:slave/parent-id row) (:slave/parent row))]
    (if (map? p) (:slave/id p) p)))

(defn children-index
  "parent-id -> sorted set of child ids. Self-parented rows are ignored."
  [rows]
  (reduce (fn [idx row]
            (let [id (row-id row) parent (row-parent row)]
              (if (and id parent (not= id parent))
                (update idx parent (fnil conj (sorted-set)) id)
                idx)))
          {}
          rows))

(defn parent-index
  "child-id -> parent-id, for the rows that name a parent."
  [rows]
  (into {} (keep (fn [row]
                   (let [id (row-id row) parent (row-parent row)]
                     (when (and id parent (not= id parent)) [id parent]))))
        rows))

;; =============================================================================
;; Planning
;; =============================================================================

(defn- blank-id?
  [id]
  (or (nil? id) (and (string? id) (empty? id))))

(defn kill-plan
  "Ordered ids to kill for `root-id`: its descendants leaves first, then the
   root. A root absent from `rows` still yields [root-id]: the caller decides
   what an unknown agent means. A nil/blank root yields []."
  ([rows root-id] (kill-plan rows root-id default-max-depth))
  ([rows root-id max-depth]
   (if (blank-id? root-id)
     []
     (let [children (children-index rows)
           walk     (fn walk [[order seen] id depth]
                      (let [seen (conj seen id)
                            kids (when (< depth max-depth) (get children id))
                            [order seen] (reduce (fn [[_ seen :as acc] kid]
                                                   (if (contains? seen kid)
                                                     acc
                                                     (walk acc kid (inc depth))))
                                                 [order seen]
                                                 kids)]
                        [(conj order id) seen]))]
       (first (walk [[] #{}] root-id 0))))))

(defn kill-plan-with-processes
  "Extend the leaves-first ling plan with its recorded JVM leaves. Returns
   tagged entries; a PID leaf precedes the owning ling. This is a pure report
   plan: signal effects live at the exit hop, not in this function."
  [rows root-id process-pids-by-ling]
  (into [] (mapcat (fn [id]
                     (concat (for [pid (sort (get process-pids-by-ling id))]
                               {:kind :jvm :pid pid :owner id})
                             [{:kind :ling :id id}])))
        (kill-plan rows root-id)))

(defn batch-plan
  "Kill plan for several roots: each root's plan in turn, de-duplicated so an
   id reached from two roots is killed once, at its first (child-first)
   position."
  ([rows root-ids] (batch-plan rows root-ids default-max-depth))
  ([rows root-ids max-depth]
   (into [] (comp (mapcat #(kill-plan rows % max-depth)) (distinct)) root-ids)))

(defn cancelled-tree
  "The plan as reportable entries, in kill order: {:id :root :parent?} where
   :root is the kill root the entry was cancelled under (a root names itself).
   `plan` is a kill-plan or batch-plan over `rows` for `root-ids`."
  [rows root-ids plan]
  (let [parents (parent-index rows)
        roots   (set root-ids)
        root-of (fn root-of [id seen]
                  (cond (contains? roots id) id
                        (contains? seen id)  nil
                        :else (some-> (get parents id) (root-of (conj seen id)))))]
    (mapv (fn [id]
            (cond-> {:id id :root (or (root-of id #{}) id)}
              (get parents id) (assoc :parent (get parents id))))
          plan)))
