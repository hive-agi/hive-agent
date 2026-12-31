;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.run-bounds
  "The bounds of a run (what its ling may do, and who asked for it), and the
   rule that a run which continues another one holds the same bounds or less.

   A started run records its bounds on its chat-point run (`with-bounds`). A
   spawn that resumes a run is held to them before its loop is built
   (`hold-successor!`), whoever asked for it: a wake, a coordinator, a wave.

   What a ling may do is the host's to say (hive-mcp.agent.grant), over its
   registry rows. Every host var is resolved late; without a host there are no
   rows and no bounds, and nothing is held."
  (:require [clojure.string :as str]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.grant :as grant]
            [hive-dsl.resolve :refer [try-resolve]]
            [hive-spi.swarm.spawn-store :as spawn-store]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; =============================================================================
;; L1: pure
;; =============================================================================

(defn narrower
  "The grant (wire form) within both `a` and `b`. nil is unrestricted."
  [a b]
  (cond
    (nil? a) b
    (nil? b) a
    :else    (grant/->wire (grant/meet (grant/from-wire a) (grant/from-wire b)))))

(defn- within? [wire bound]
  (grant/subset? (grant/from-wire wire) (grant/from-wire bound)))

(defn- held
  "The grant an `authority` answer amounts to now: nothing when unreadable."
  [{:keys [grant unreadable]}]
  (if unreadable (grant/->wire grant/nothing) grant))

(defn- known?
  "Does the `authority` answer rest on a recorded spawn? A row that names no
   spawner, or no row at all, says nothing about what was granted."
  [{:keys [unreadable legacy? unregistered?]}]
  (not (or unreadable legacy? unregistered?)))

(defn- vouched?
  "Did a coordinator session itself name the grant on registry `row`?"
  [{:slave/keys [grant spawned-by]}]
  (and (map? grant) (str/starts-with? (str spawned-by) "coordinator")))

(defn- unrecorded [id run-id]
  (ex-info (str "Ling " id " cannot continue run " run-id ": the run records no grant that can be read, "
                "so what it may do is not known. A coordinator session can continue it by naming one: "
                "`agent spawn` with resume={run_id: " run-id "} and grant={...} ({\"tools\": \"all\"} for a "
                "run that had no limit). The call must come from the session itself, whose caller id is "
                "coordinator:<id>; a caller without a session id gets this same answer.")
           {:error :run-bounds/unrecorded :ling-id id :run-id run-id}))

(defn- readable-grant?
  "Is `wire` a grant a ling can be held to: nil (no limit), or a map that names
   known dimensions with values of their kind?"
  [wire]
  (or (nil? wire)
      (and (map? wire) (seq wire)
           (try (m/validate grant/Grant (grant/from-wire wire))
                (catch Exception _unreadable false)))))

(defn- recorded
  "[grant] as `run` recorded it, or nil when it recorded none that can be read."
  [run]
  (let [bounds (get-in run [:run/meta :bounds])]
    (when (and (map? bounds) (contains? bounds :grant) (readable-grant? (:grant bounds)))
      [(:grant bounds)])))

(defn- row-parent
  "Who a successor of the ling on registry `row` is placed under: whoever asked
   for the ling, else the parent the row records, else nil."
  [{:slave/keys [spawned-by parent parent-id]}]
  (some #(when-not (str/blank? (str %)) (str %))
        [spawned-by (if (map? parent) (:slave/id parent) parent) parent-id]))

(defn parent-within
  "The parent of a successor under `bounds` for which `written` is asked. A ling
   with a grant does not choose it: its depth is counted from there."
  [{:keys [grant parent]} written]
  (if grant parent written))

;; =============================================================================
;; L2: over the host's registry
;; =============================================================================

(defn- authority-of
  "The host's `authority` answer for ling `id` with its registry :row, or nil
   without a host that has one."
  [id]
  (when-let [authority (try-resolve 'hive-mcp.agent.grant/authority)]
    (let [get-slave (try-resolve 'hive-mcp.agent.grant/registry-get-slave)]
      (assoc (authority get-slave id)
             :row (try (get-slave id) (catch Exception _unreadable nil))))))

(defn of
  "The bounds of ling `id`: {:known? :grant wire-or-nil :spawned-by :parent}, a
   nil :grant meaning no limit. :parent is where its successor is placed
   (`parent-within`): what the row records, else `run-parent`, the parent its run
   was started with. Bounds that are not known hold nothing. nil without a host."
  ([id] (of id nil))
  ([id run-parent]
   (when-let [authority (authority-of id)]
     {:known?     (known? authority)
      :grant      (if (known? authority) (:grant authority) (grant/->wire grant/nothing))
      :spawned-by (get-in authority [:row :slave/spawned-by])
      :parent     (or (row-parent (:row authority)) (some-> run-parent str))})))

(defn limits
  "What ling `id` is held to now, only the dimensions that are limited (wire
   form); nil for a ling without a limit, and without a host."
  [id]
  (when-let [wire (some-> (authority-of id) held)]
    (let [top (grant/->wire grant/unrestricted)]
      (not-empty (into {} (remove (fn [[k v]] (= v (get top k))))
                       (grant/->wire (grant/from-wire wire)))))))

(defn with-bounds
  "Run `meta` with the bounds of ling `id`, when they are known."
  [meta id]
  (let [bounds (of id)]
    (cond-> meta
      (:known? bounds) (assoc :bounds (dissoc bounds :known? :parent)))))

(defn child-authority
  "The registry attributes that say what a ling started by `spawner` may do, by
   the rule the host itself spawns by. Throws when that rule refuses the spawn.
   nil without a host, or when nobody is known to ask."
  [spawner]
  (when-let [decide (when-not (str/blank? (str spawner))
                      (try-resolve 'hive-mcp.agent.grant/spawn-decision))]
    (let [{:keys [grant refused]} (decide (try-resolve 'hive-mcp.agent.grant/registry-get-slave)
                                          (try-resolve 'hive-mcp.agent.grant/domain)
                                          (str spawner) nil nil)]
      (cond
        refused (throw (ex-info refused {:error :run-bounds/spawn-refused :hint refused}))
        grant   {:slave/grant grant}
        :else   {:slave/unrestricted? true}))))

(defn- hold!
  "Record grant `wire` on the registry row of ling `id` and read it back;
   throws when the host does not then hold the ling to it."
  [id wire]
  (when-let [store ((try-resolve 'hive-mcp.agent.ling.spawn-store/get-store))]
    (spawn-store/update-slave! store id {:slave/grant wire :slave/unrestricted? false}))
  (let [authority (authority-of id)]
    (when-not (and (known? authority) (within? (held authority) wire))
      (throw (ex-info (str "Ling " id " cannot be held to the grant of the run it continues")
                      {:error :run-bounds/not-held :ling-id id})))))

(defn drop-row!
  "Remove the registry row of ling `id`, whose spawn was refused after the host
   had written it. A store that fails is logged; the refusal stands."
  [id]
  (try
    (when-let [get-store (try-resolve 'hive-mcp.agent.ling.spawn-store/get-store)]
      (some-> (get-store) (spawn-store/remove-slave! id)))
    (catch Exception e
      (log/warn "The row of a refused ling stays in the registry" {:ling-id id :error (ex-message e)})))
  nil)

(defn- escalated
  "[grant] ling `member` holds now, when `run` is its own, else nil. A wave
   continues its member's run on another model: a member of a wave that names no
   spawner has recorded nothing, but its row still says what it may do."
  [run member]
  (when (and member (= member (get-in run [:run/meta :agent-id])))
    (let [{:keys [unreadable unregistered? grant] :as authority} (authority-of member)]
      (when (and authority (not unreadable) (not unregistered?))
        [grant]))))

(defn hold-successor!
  "Hold ling `id`, spawned to continue run :run-id of `store`, to the bounds
   that run recorded, or to its own where they are smaller. A run that records
   none it can read is continued by the wave that escalates its member
   (:escalates, which no tool call can set) with what that member has, else only
   under a grant a coordinator session named for this spawn; otherwise this
   throws and nothing is started. An unknown run is left to the resume, which
   refuses it."
  [id store {:keys [run-id escalates]}]
  (when-let [successor (authority-of id)]
    (when-let [run (cp/get-run store run-id)]
      (if-let [[bound] (or (recorded run) (escalated run escalates))]
        (when bound (hold! id (narrower bound (held successor))))
        (when-not (vouched? (:row successor))
          (throw (unrecorded id run-id))))))
  nil)

;; =============================================================================
;; Contracts
;; =============================================================================

(def Wire "A grant in wire form; nil is unrestricted." [:maybe :map])

(def Bounds
  [:map [:known? :boolean] [:grant Wire] [:spawned-by [:maybe :string]] [:parent [:maybe :string]]])

(m/=> narrower [:=> [:cat Wire Wire] Wire])
(m/=> parent-within [:=> [:cat [:maybe :map] :any] :any])
(m/=> of [:function
          [:=> [:cat :any] [:maybe Bounds]]
          [:=> [:cat :any :any] [:maybe Bounds]]])
(m/=> limits [:=> [:cat :any] Wire])
(m/=> drop-row! [:=> [:cat :any] :nil])
(m/=> with-bounds [:=> [:cat :map :any] :map])
(m/=> child-authority [:=> [:cat :any] [:maybe [:map
                                               [:slave/grant {:optional true} :map]
                                               [:slave/unrestricted? {:optional true} :boolean]]]])
(m/=> hold-successor! [:=> [:cat :any :any [:map [:run-id :string] [:escalates {:optional true} [:maybe :string]]]] :nil])
