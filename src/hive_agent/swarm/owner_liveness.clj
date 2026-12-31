;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.owner-liveness
  "hive-agent's adapter for hive-spi.worktree IOwnerLiveness: whether a LING
   that owns a worktree is still around, read from the swarm registry and the
   park lineage.

   A ling's lineage is the ling and its successors: a resume renames it
   <id>-w-<awaiter 8>-<attempt> or <id>-r<n>
   (hive-agent.loop.park-owner/resumed-from?). The answer folds the lineage
   with hive-spi.worktree/lineage-status:
     :live    a link's row is not terminal, or a link holds a live run here
     :parked  no link runs, and an awaiter a link owns is pending, armed or
              waking: the ling parked and a successor is to come
     :dead    every link's row is terminal and no awaiter of it is live
     :unknown the registry never saw the ling, or a read failed. A parked
              ling is never :dead: when the awaiters cannot be read the
              answer is :unknown, not :dead.

   Owners it cannot answer (coordinators, lings it never saw) go to the
   adapter installed before it (hive-mcp's coordinator adapter), so the one
   slot of hive-spi.worktree.registry composes. Never throws."
  (:require [clojure.string :as str]
            [hive-agent.loop.park-owner :as park-owner]
            [hive-spi.worktree :as wt]
            [hive-spi.worktree.registry :as wreg]
            [malli.core :as m]))

(def ^:private terminal-statuses #{:terminated :dead :killed :zombie})

(def ^:private live-awaiter-statuses #{:pending :armed :waking})

(defn- kw [v] (when (some? v) (keyword (name v))))

(defn- text [v] (when (some? v) (let [s (str (if (keyword? v) (name v) v))] (when-not (= "" s) s))))

(defn in-lineage?
  "True when ling id `id` is `owner` or a resume of it. Pure."
  [owner id]
  (boolean (or (= owner id) (park-owner/resumed-from? owner id))))

(defn row-status
  "The status one registry row gives its link: :live, or :dead for a terminal
   row. `live-run?` (fn [id] -> bool) is this process's live-run claim. Pure."
  [live-run? row]
  (let [id (text (:slave/id row))]
    (if (or (live-run? id) (not (contains? terminal-statuses (kw (:slave/status row)))))
      :live
      :dead)))

(defn parked?
  "True when an awaiter in `awaiters` that a link of `owner`'s lineage owns
   is still live. Pure."
  [owner awaiters]
  (boolean
   (some (fn [a]
           (and (contains? live-awaiter-statuses (kw (:status a)))
                (in-lineage? owner (text (get-in a [:owner :ling-id]))))) awaiters)))

(defn- read-port
  "(port) or ::failed when the port is missing or throws."
  [port]
  (if port
    (try (port) (catch Throwable _ ::failed))
    ::failed))

(defn- park-link
  "The link the awaiters add: :parked, nil, or :unknown when they cannot be
   read (so a terminated lineage that may have parked is never :dead)."
  [owner awaiters]
  (cond
    (= ::failed awaiters) :unknown
    (parked? owner awaiters) :parked
    :else nil))

(defn lineage-answer
  "The status of ling `owner` from registry `rows`, `awaiters` (::failed when
   unreadable) and `live-run?`. :unknown when no row and no awaiter names the
   lineage. Pure."
  [owner rows awaiters live-run?]
  (let [links (mapv #(row-status live-run? %)
                    (filter #(in-lineage? owner (text (:slave/id %))) rows))
        park  (park-link owner awaiters)]
    (if (or (seq links) (= :parked park))
      (wt/lineage-status (cond-> links park (conj park)))
      :unknown)))

(defn coordinator-id?
  "True when `owner` names a coordinator lane (`coordinator`,
   `coordinator:<session>`, `coordinator-<project>`): hive-mcp's to answer,
   never this registry's, whatever rows or awaiters carry that id. Pure."
  [owner]
  (and (string? owner) (str/starts-with? owner "coordinator")))

(defn- measure
  "This adapter's own answer for `owner` through `ports`: :unknown for an
   owner that is not a ling, so the adapter installed before it answers."
  [{:keys [slaves awaiters live-run?]} owner]
  (let [rows (when (and (string? owner) (not (coordinator-id? owner))) (read-port slaves))]
    (if (or (nil? rows) (= ::failed rows))
      :unknown
      (try (lineage-answer owner rows (read-port awaiters) (or live-run? (constantly false)))
           (catch Throwable _ :unknown)))))

(defn- ask
  "`prev`'s answer for `owner`, kept inside the vocabulary."
  [prev owner]
  (let [s (when prev (try (wt/owner-status prev owner) (catch Throwable _ :unknown)))]
    (if (contains? wt/owner-statuses s) s :unknown)))

(defrecord LingLiveness [ports prev]
  wt/IOwnerLiveness
  (owner-status [_ owner]
    (let [own (measure ports owner)]
      (if (= :unknown own) (ask prev owner) own))))

(defn adapter?
  "True when `x` is this adapter."
  [x]
  (instance? LingLiveness x))

(defn- rr [sym] (try (requiring-resolve sym) (catch Throwable _ nil)))

(defn- host-awaiters-list
  "The host await registry's list fn, or nil off-host."
  []
  (when-let [host (rr 'hive-agent.sixth-sense.silence/host-awaiters)]
    (:list (host))))

(defn host-ports
  "The live ports: the host swarm registry, the host await registry, and this
   process's live-run claim. A port the host lacks is nil, read as a failure."
  []
  (let [all  (rr 'hive-mcp.swarm.datascript.queries/get-all-slaves)
        live (rr 'hive-agent.loop.run-guard/live)]
    {:slaves    (when all #(all))
     :awaiters  (host-awaiters-list)
     :live-run? (fn [id] (boolean (and live id (live id))))}))

(defn liveness
  "The adapter over `ports`, falling back to `prev`. A `prev` that is this
   adapter is replaced by the one it wraps, so installing twice does not
   stack."
  [ports prev]
  (->LingLiveness ports (if (adapter? prev) (:prev prev) prev)))

(defn- wrapper?
  "True when `x` is an adapter record that wraps another under :prev."
  [x]
  (and (record? x) (contains? x :prev)))

(defn- rebuild-chain
  "`x` with the first of this adapter down its :prev chain replaced by
   `(f adapter)`, or ::absent when the chain holds none. Each adapter above
   it keeps its type and gets the rebuilt chain as its :prev."
  [x f]
  (cond
    (adapter? x) (f x)
    (wrapper? x) (let [below (rebuild-chain (:prev x) f)]
                   (if (= ::absent below) ::absent (assoc x :prev below)))
    :else ::absent))

(defn install!
  "Install the adapter into hive-spi.worktree.registry over `ports` (default
   `host-ports`). When the chain already holds it, on top or under an
   adapter installed after it, it is replaced where it sits, so a re-install
   adds no second copy whatever the install order; otherwise it wraps what
   answered there before. Returns the installed top adapter."
  ([] (install! (host-ports)))
  ([ports]
   (let [current (wreg/get-liveness)
         rebuilt (rebuild-chain current #(->LingLiveness ports (:prev %)))]
     (wreg/set-liveness! (if (= ::absent rebuilt) (liveness ports current) rebuilt)))))

(defn- restore! [top]
  (if (or (nil? top) (wreg/noop? top))
    (wreg/clear-liveness!)
    (do (wreg/set-liveness! top) nil)))

(defn uninstall!
  "Take the adapter out of the chain, on top or under an adapter installed
   after it, and splice in what it wrapped (nothing when it is not
   installed). Returns nil."
  []
  (let [rebuilt (rebuild-chain (wreg/get-liveness) :prev)]
    (when-not (= ::absent rebuilt) (restore! rebuilt))
    nil))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Row [:map [:slave/id {:optional true} :any] [:slave/status {:optional true} :any]])
(def Awaiter [:map [:status {:optional true} :any]
              [:owner {:optional true} [:maybe [:map [:ling-id {:optional true} :any]]]]])
(def Ports [:map [:slaves {:optional true} [:maybe ifn?]]
            [:awaiters {:optional true} [:maybe ifn?]]
            [:live-run? {:optional true} [:maybe ifn?]]])

(m/=> in-lineage? [:=> [:cat [:maybe :string] [:maybe :string]] :boolean])
(m/=> row-status [:=> [:cat ifn? Row] [:enum :live :dead]])
(m/=> parked? [:=> [:cat [:maybe :string] [:maybe [:sequential Awaiter]]] :boolean])
(m/=> lineage-answer [:=> [:cat :string [:sequential Row] :any ifn?] wt/OwnerStatus])
(m/=> coordinator-id? [:=> [:cat :any] :boolean])
(m/=> adapter? [:=> [:cat :any] :boolean])
(m/=> host-ports [:=> [:cat] Ports])
(m/=> liveness [:=> [:cat Ports :any] wreg/Adapter])
(m/=> install! [:function [:=> [:cat] wreg/Adapter] [:=> [:cat Ports] wreg/Adapter]])
(m/=> uninstall! [:=> [:cat] :nil])
