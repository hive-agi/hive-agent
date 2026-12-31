;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wip.schema
  "The values that go into the admission decision (hive-agent.swarm.wip) and
   come out of it, as malli schemas.")

(def State [:enum :ok :tight :low :crit])

(def Kind [:enum :builder :reader])

(def Snapshot
  "What of a host-pressure snapshot is read; nil when the reader is silent."
  [:or [:= :no-reader]
   [:maybe [:map
            [:state {:optional true} :any]
            [:load-per-core {:optional true} [:maybe number?]]
            [:swap-used-pct {:optional true} [:maybe number?]]]]])

(def Ling [:map [:id :string] [:swarm :string] [:kind Kind]])

(def Request
  [:map
   [:id :string] [:swarm :string] [:kind Kind]
   [:priority {:optional true} [:maybe :keyword]]
   [:ancestors {:optional true} [:maybe [:set :string]]]
   [:arrival {:optional true} nat-int?]
   [:at :int]])

(def Host
  [:map [:running [:sequential Ling]] [:waiting [:sequential Request]] [:now :int]])

(def Capacity
  [:map [:state State] [:reading? :boolean] [:strained [:vector [:enum :load :swap]]]
   [:total nat-int?] [:builders nat-int?]])

(def StartRule [:enum :fits :old-head :deadlock])
(def RefuseRule [:enum :twice :head-waits :ceiling :waited])
(def QueueRule [:enum :crit :limit :load :share :line])

(def Refusals
  [:vector [:map [:request Request] [:rule RefuseRule] [:reason :string]]])

(def Queue [:map [:refuse Refusals] [:waiting [:vector Request]]])

(def Look
  [:map
   [:start [:vector [:map [:request Request] [:rule StartRule]]]]
   [:refuse Refusals]
   [:waiting [:vector Request]]])

(def Decision
  [:and
   [:map [:used nat-int?] [:limit nat-int?] [:state State]]
   [:multi {:dispatch :decision}
    [:admit [:map [:rule StartRule]]]
    [:queue [:map [:rule QueueRule] [:place pos-int?] [:reason :string]]]
    [:refuse [:map [:rule RefuseRule] [:reason :string]]]]])
