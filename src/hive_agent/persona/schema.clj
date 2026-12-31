;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.persona.schema
  "Malli value objects for the persona aggregate.

   Like `hive-agent.state`, this subsystem arrived already well-formed: closed
   ADTs, pure spawn / merge-back returning Results, no throws, and existing
   property tests. The ADTs already carry per-variant field predicates
   (`{:id any? :parent nil? :state any?}`), so these schemas do NOT restate the
   field shapes — that would be the second-vocabulary mistake.

   What they add is the VARIANT SETS as malli enums derived from the ADT
   registry, so a contract can say 'a Persona' rather than ':any', and the
   coverage test can assert the derived enums still match the registry."
  (:require [hive-dsl.adt :as adt]
            [hive-spi.schema.registry :as reg]))

;; =============================================================================
;; Variant vocabularies — derived from the ADT registry
;; =============================================================================

(def PersonaVariant
  (into [:enum] (sort (adt/type-variants :Persona))))

(def PersonaConfigVariant
  (into [:enum] (sort (adt/type-variants :PersonaConfig))))

(def MergeResultVariant
  (into [:enum] (sort (adt/type-variants :MergeResult))))

;; =============================================================================
;; Values
;; =============================================================================

(def Persona
  "A persona value. The ADT's own per-variant predicates own the field shapes;
   this states the envelope every variant shares."
  [:map {:closed false}
   [:adt/type [:= :Persona]]
   [:adt/variant PersonaVariant]
   [:id :any]
   [:state :any]])

(def PersonaConfig
  [:map {:closed false}
   [:adt/type [:= :PersonaConfig]]
   [:adt/variant PersonaConfigVariant]
   [:budget :map]
   [:strategy :keyword]])

(def MergeResult
  [:map {:closed false}
   [:adt/type [:= :MergeResult]]
   [:adt/variant MergeResultVariant]])

;; =============================================================================
;; Registry
;; =============================================================================

(def registered
  {:hive-agent.persona/persona        Persona
   :hive-agent.persona/config         PersonaConfig
   :hive-agent.persona/merge-result   MergeResult
   :hive-agent.persona/variant        PersonaVariant})

(reg/register-all! registered)
