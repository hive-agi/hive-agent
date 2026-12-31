;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.schema
  "Value objects of sixth-sense (`ss`), malli first.

   A SENSE is one hivemind shout the coordinator should NOTICE: a ling asking,
   blocked, done, failed, or dying of context. Per-turn progress chatter is
   never a sense; it has no class to be perceived as.

   A sense MAY carry :sense/detail, a small map of whitelisted facts from the
   shout (why it stopped, which run, which task; see
   hive-agent.sixth-sense.detail). It is absent when the shout had none.
   A sense that ENDS a run carries :sense/terminal? true, read from the
   registration that perceived it (SenseClassSpec :terminal?); the log
   collapses one run's terminal senses and nothing else.

   A RECEPTOR is what a reader is tuned to: whose lings (parent), which
   projects, which sense classes. Every key is optional and an absent key
   admits everything, so the empty receptor hears the whole hive.

   Stratum: Core. No effects, no state."
  (:require [malli.core :as m]))

(def SenseClass
  "A sense class is a keyword in the `sense` namespace. The SET of classes is
   open (see hive-agent.sixth-sense.classes), so the schema checks the shape,
   never membership."
  [:and :qualified-keyword
   [:fn {:error/message "sense classes live in the :sense/ namespace"}
    #(= "sense" (namespace %))]])

(def Sense
  [:map {:closed true}
   [:sense/id :string]
   [:sense/class SenseClass]
   [:sense/agent :string]
   [:sense/project [:maybe :string]]
   [:sense/parent [:maybe :string]]
   [:sense/text :string]
   [:sense/at :int]
   [:sense/seq {:optional true} :int]
   [:sense/detail {:optional true} [:map-of :keyword some?]]
   [:sense/terminal? {:optional true} :boolean]])

(def Receptor
  [:map {:closed true}
   [:receptor/parent {:optional true} [:maybe :string]]
   [:receptor/projects {:optional true} [:maybe [:set :string]]]
   [:receptor/agents {:optional true} [:maybe [:set :string]]]
   [:receptor/classes {:optional true} [:maybe [:set SenseClass]]]])

(def Shout
  "What the hivemind fans out. Deliberately OPEN: the host adds keys over
   time (:via, fanout envelope ids, A2A context) and a sense must survive
   that. Only the identity of the speaker is required."
  [:map {:closed false}
   [:agent-id some?]])

(def SenseClassSpec
  "One registration in the class registry: a pure predicate over a Shout and
   a priority that breaks ties when several classes perceive the same shout
   (context death is also an error; it must win). :id registers a FURTHER
   way to perceive a class that already has a registration (the registry
   key is :id when present, else :sense/class). :terminal? marks a sense
   that ENDS a run (completed, truncated, error, context death): only those
   collapse per run-id in the log; an ask or a blocker of a run never does."
  [:map {:closed true}
   [:sense/class SenseClass]
   [:id {:optional true} :keyword]
   [:perceives? fn?]
   [:priority {:optional true} :int]
   [:terminal? {:optional true} :boolean]
   [:doc {:optional true} :string]])

(def Drained
  "The drain CONTRACT the bb-mcp receptor is built against."
  [:map {:closed true}
   [:senses [:vector Sense]]
   [:cursor :int]
   [:epoch :string]])

(def valid-sense?    (m/validator Sense))
(def valid-receptor? (m/validator Receptor))
(def valid-shout?    (m/validator Shout))
(def valid-class-spec? (m/validator SenseClassSpec))
(def valid-drained?  (m/validator Drained))

(defn explain-receptor [r] (m/explain Receptor r))
