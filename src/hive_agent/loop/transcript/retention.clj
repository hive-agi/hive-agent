;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.retention
  "Pure retention policy for on-disk transcript stores. No I/O, no config
   reads, no clock — every input arrives as an argument (CPPB L1: the
   effectful listing and deletion live in
   `hive-agent.loop.transcript.reaper`).

   A store is EVIDENCE when its id correlates to a run, wave or task;
   SCRATCH otherwise. Evidence keeps for `:evidence-ms` (default 30 days),
   scratch for `:scratch-ms` (default 24 hours), measured from the store's
   last modification.

   The id grammars are DATA (`id-grammars`): adding a fourth grammar is one
   entry in that vector, not a new cond branch. First match wins, so order
   is significant — a `drone-` id that also carries a kanban card id
   classifies as evidence because :kanban-card precedes :bare-drone."
  (:require [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Vocabulary
;; =============================================================================

(def StoreKind
  "What a store is FOR. :evidence correlates to a run/wave/task and is kept
   long; :scratch is ephemeral working state."
  [:enum :evidence :scratch])

(def StoreDescriptor
  "One on-disk transcript store as the boundary observed it. `:paths` holds
   every artifact across the backend roots (jsonl sidechain + fork sidecars,
   legacy datahike dir, datalevin LMDB dir); `:last-modified-ms` is the
   newest mtime across them. `:fixture?` marks a store created under a test
   fixture root — fixtures are always scratch. `:card-linked?` marks a store
   whose entries carry a :transcript/kanban-task-id (the run served a card):
   such a store is evidence whatever its id."
  [:map {:closed false}
   [:id :string]
   [:paths [:vector :string]]
   [:last-modified-ms :int]
   [:fixture? {:optional true} :boolean]
   [:card-linked? {:optional true} :boolean]])

(def RetentionWindows
  "How long each kind lives, in milliseconds from last modification."
  [:map {:closed false}
   [:evidence-ms :int]
   [:scratch-ms :int]])

(def ReapDecision
  "The policy's verdict for one store: keep or reap, with the reason and the
   numbers that produced it."
  [:map {:closed false}
   [:id :string]
   [:paths [:vector :string]]
   [:kind StoreKind]
   [:grammar [:maybe :keyword]]
   [:age-ms :int]
   [:window-ms :int]
   [:action [:enum :keep :reap]]
   [:reason :keyword]])

(reg/register-all!
 {:hive-agent.transcript/store-kind       StoreKind
  :hive-agent.transcript/store-descriptor StoreDescriptor
  :hive-agent.transcript/retention-windows RetentionWindows
  :hive-agent.transcript/reap-decision    ReapDecision})

;; =============================================================================
;; Default windows
;; =============================================================================

(def ^:const default-evidence-window-ms
  "Evidence retention: 30 days."
  (* 30 24 60 60 1000))

(def ^:const default-scratch-window-ms
  "Scratch retention: 24 hours."
  (* 24 60 60 1000))

(def default-windows
  {:evidence-ms default-evidence-window-ms
   :scratch-ms  default-scratch-window-ms})

;; =============================================================================
;; Id grammars — data, not cond branches
;; =============================================================================

(def id-grammars
  "Ordered classification rules over store ids. FIRST match wins.
   Adding a grammar is one entry here:
     {:grammar/id :my-rule :grammar/kind :evidence
      :grammar/pattern #\"^myprefix-\" :grammar/description \"...\"}"
  [{:grammar/id          :wave-run
    :grammar/kind        :evidence
    :grammar/pattern     #"^wave-"
    :grammar/description "ling-wave member stores: wave-<run-id>-mN"}
   {:grammar/id          :swarm-dag-task
    :grammar/kind        :evidence
    :grammar/pattern     #"^swarm-dag-"
    :grammar/description "DAG-wave task stores: swarm-dag--<task-slug>-<ts>"}
   {:grammar/id          :coordinator-session
    :grammar/kind        :evidence
    :grammar/pattern     #"^coordinator:[0-9a-f]+$"
    :grammar/description "ingested coordinator sessions: coordinator:<first 8 hex of the session id>"}
   {:grammar/id          :kanban-card
    :grammar/kind        :evidence
    :grammar/pattern     #"\d{14}-[0-9a-f]{8}"
    :grammar/description "any store id carrying a kanban card id"}
   {:grammar/id          :bare-drone
    :grammar/kind        :scratch
    :grammar/pattern     #"^drone-\d+-\d+$"
    :grammar/description "uncorrelated drone spawn: drone-<ts>-<n>"}])

;; =============================================================================
;; Classification
;; =============================================================================

(defn classify-store
  "Classify a store as :evidence or :scratch. Pure.
   Returns {:kind StoreKind :grammar keyword-or-nil} — the grammar that
   decided, :test-fixture for fixture stores, :card-linked for a store whose
   entries name a kanban card (`:card-linked?`, whatever its id: a named
   ling that served a card is evidence), or nil when no id grammar matched
   (unclassified ids default to scratch)."
  [{:keys [id fixture? card-linked?] :as _store}]
  (cond
    fixture?     {:kind :scratch :grammar :test-fixture}
    card-linked? {:kind :evidence :grammar :card-linked}
    :else
    (if-let [g (some (fn [{:keys [grammar/pattern] :as g}]
                       (when (and (string? id) (re-find pattern id)) g))
                     id-grammars)]
      {:kind (:grammar/kind g) :grammar (:grammar/id g)}
      {:kind :scratch :grammar nil})))

;; =============================================================================
;; Reap policy
;; =============================================================================

(defn window-for
  "Retention window (ms) for a store kind."
  [kind {:keys [evidence-ms scratch-ms]}]
  (case kind
    :evidence evidence-ms
    :scratch  scratch-ms))

(defn reap-decisions
  "Apply the retention policy to a sequence of StoreDescriptors.
   Pure: `now-ms` is an argument, never read from a clock.

   A store is reaped when its age is STRICTLY greater than its kind's
   window — a store exactly at the window is still kept (it expires one
   millisecond later).

   Returns one ReapDecision per descriptor, input order preserved."
  [stores now-ms {:keys [evidence-ms scratch-ms] :as windows}]
  (mapv (fn [{:keys [id paths last-modified-ms] :as store}]
          (let [{:keys [kind grammar]} (classify-store store)
                window  (window-for kind windows)
                age     (- now-ms last-modified-ms)
                expired? (> age window)]
            {:id        id
             :paths     paths
             :kind      kind
             :grammar   grammar
             :age-ms    age
             :window-ms window
             :action    (if expired? :reap :keep)
             :reason    (if expired? :older-than-window :within-window)}))
        stores))

(m/=> classify-store [:=> [:cat StoreDescriptor] [:map [:kind StoreKind] [:grammar [:maybe :keyword]]]])
(m/=> window-for [:=> [:cat StoreKind RetentionWindows] :int])
(m/=> reap-decisions [:=> [:cat [:sequential StoreDescriptor] :int RetentionWindows]
                      [:vector ReapDecision]])
