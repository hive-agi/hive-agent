;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.crdts.schema
  "Malli value objects for the replikativ-shaped CRDT wrappers.

   These namespaces were already the best-behaved code in the repo: pure
   values, every operation returns a hive-dsl Result, nothing throws past its
   own boundary, and the merge laws (commutative / idempotent / associative)
   already carry per-CRDT property tests.

   What they lacked was the state shapes as DATA. Each was documented in its ns
   docstring and re-implemented as an ad-hoc `gset?` / `lwwr?` predicate. These
   schemas are that shape stated once, so the predicate, the property test and
   any future backend agree on what a value of this type is.

   Note the deliberate absence of a `CrdtValue` union: these are four unrelated
   types that happen to share a package. Unioning them would let a merge accept
   a mismatched pair, which is exactly what each `merge-states` guards against."
  (:require [hive-spi.schema.registry :as reg]))

;; =============================================================================
;; G-Set — grow-only set
;; =============================================================================

(def GSet
  "Append-only set. Merge is union, so no removal metadata is carried."
  [:map {:closed false}
   [:elements [:set :any]]])

;; =============================================================================
;; LWW-Register — last-write-wins
;; =============================================================================

(def LwwRegister
  "Single register with a LOGICAL clock. `:ts` is an internal counter bumped on
   each write — wall-clock is never consulted, because injecting wall-clock time
   would put identity into a value. `:node`
   breaks ties between concurrent writes at the same logical time."
  [:map {:closed false}
   [:value :any]
   [:ts :int]
   [:node :any]])

;; =============================================================================
;; OR-Map — observed-remove map
;; =============================================================================

(def OrMap
  "Observed-remove map. Each key holds a set of [tag value] pairs; removal
   records the TAG in `:tombstones` rather than dropping the entry, which is
   what makes concurrent add/remove converge."
  [:map {:closed false}
   [:entries [:map-of :any [:set :any]]]
   [:tombstones [:set :any]]])

;; =============================================================================
;; CDVCS — commit DAG with concurrent heads
;; =============================================================================

(def CdvcsCommit
  [:map {:closed false}
   [:parents [:vector :any]]
   [:payload :any]
   [:branch :any]])

(def Cdvcs
  "Commit DAG. `:branches` maps a branch name to a SET of tip ids — concurrent
   heads are representable rather than an error, and `merge` unifies them into a
   commit whose parents are the prior heads."
  [:map {:closed false}
   [:commits [:map-of :any CdvcsCommit]]
   [:branches [:map-of :any [:set :any]]]
   [:root :any]])

;; =============================================================================
;; Registry
;; =============================================================================

(def registered
  {:hive-agent.crdts/gset         GSet
   :hive-agent.crdts/lww-register LwwRegister
   :hive-agent.crdts/ormap        OrMap
   :hive-agent.crdts/cdvcs        Cdvcs
   :hive-agent.crdts/cdvcs-commit CdvcsCommit})

(reg/register-all! registered)
