;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.run-guard
  "One live loop per agent id, process-wide.

   Every bb loop claims its agent id when it starts and releases it when its
   run ends. A second start under an id whose run is still live is refused,
   so two loops can never work (and commit) as the same ling. The guard is
   process-wide on purpose: a ling can be spawned through one backend
   instance and dispatched through another (the single-ling door, a wave,
   an evicted registry entry), whose session registries do not see each
   other.

   `live` answers the loop holding an id, so a dispatch that misses its own
   registry still finds the running loop and delivers into its inbox
   instead of starting a fresh one."
  (:require [taoensso.timbre :as log]))

(defonce ^:private holders
  ;; agent-id -> {:loop loop :live? (fn [] bool)}
  (atom {}))

(defn- held?
  "True when HOLDER names a run that has not ended."
  [holder]
  (boolean (and holder ((:live? holder)))))

(defn claim!
  "Claim AGENT-ID for LOOP, whose run is live while (LIVE?) is true. True
   when LOOP now holds the id (it was free, its holder had ended, or LOOP
   already held it); false when another live loop holds it. A nil id is
   never guarded."
  [agent-id loop live?]
  (if (nil? agent-id)
    true
    (let [after (swap! holders
                       (fn [m]
                         (let [h (get m agent-id)]
                           (if (and (held? h) (not (identical? (:loop h) loop)))
                             m
                             (assoc m agent-id {:loop loop :live? live?})))))
          won?  (identical? loop (:loop (get after agent-id)))]
      (when-not won?
        (log/warn "[run-guard] refused a second live loop" {:agent-id agent-id}))
      won?)))

(defn release!
  "Release AGENT-ID if LOOP holds it. Never releases another loop's claim."
  [agent-id loop]
  (when agent-id
    (swap! holders (fn [m]
                     (if (identical? loop (:loop (get m agent-id)))
                       (dissoc m agent-id)
                       m))))
  nil)

(defn live
  "The loop whose run under AGENT-ID is live, else nil."
  [agent-id]
  (let [h (get @holders agent-id)]
    (when (held? h) (:loop h))))

(defn reset-all!
  "Forget every claim. Tests only."
  []
  (reset! holders {}))
