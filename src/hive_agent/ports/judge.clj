(ns hive-agent.ports.judge
  "Judge port — verdict-producing evaluator of an artifact.

   Used by reviewer / critic personas. The verdict is a discrete
   :pass/:fail/:inconclusive plus supporting evidence. Personas that
   don't judge do not compose this port.

   TODO(T5): judge is intentionally stateless at the port level;
   implementations may hold state internally but the contract is a
   one-shot evaluate call per artifact."
  (:require [malli.core :as m]))

;; =============================================================================
;; Schemas
;; =============================================================================

(def Artifact
  "Thing being judged — implementations agree on shape."
  any?)

(def Verdict
  "Discrete evaluation outcome."
  [:enum :pass :fail :inconclusive])

(def Evidence
  "Opaque evidence record supporting the verdict."
  any?)

(def Judgment
  "Full judge output: verdict + vector of evidence records."
  [:map
   [:verdict Verdict]
   [:evidence [:vector Evidence]]])

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol Judge
  "Evaluate an artifact and return a structured judgment."

  (evaluate [this artifact]
    "Judge `artifact`, producing a verdict + evidence.

     Preconditions:
       - artifact is non-nil and of a shape the impl understands;
         unknown shapes MUST return err rather than throwing

     Returns Result<judgment>:
       ok  -> {:verdict :pass|:fail|:inconclusive :evidence [...]}
       err -> :judge/unreviewable, :judge/timeout, etc."))
