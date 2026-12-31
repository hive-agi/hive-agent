;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wip.reason
  "The sentence that tells an asker why its request waits or is refused.

   Text only: hive-agent.swarm.wip decides the rule and measures the facts, and
   nothing is worked out here. Pure."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def ^:private advice
  "Do the work in the ling that asked, and do not send this spawn again now")

(defn minutes [ms] (str (quot ms 60000) " min"))

(defn- unread
  "What to say first when nobody could read the host, else nil."
  [{:keys [reading?]}]
  (when-not reading? "the host gives no reading, which counts as tight; "))

(defn- why-refused
  [rule {:keys [id used bound head waited-ms]}]
  (case rule
    :head-waits (str (:id head) " is first in the line and has waited " (minutes (:waited-ms head))
                     ", so no helper starts before it")
    :ceiling    (str "the lings at work hold " used " units, and " id
                     " would pass the most that may run now, " (:units bound)
                     (when (:builders-only? bound) " for builders"))
    :waited     (str id " has waited " (minutes waited-ms)
                     " for a place while the ling that asked holds one")))

(defn- why-waiting
  [rule {:keys [swarm state used limit builders strained held share ahead]}]
  (case rule
    :crit  "host memory is crit, so nothing starts"
    :share (str "swarm " swarm " holds " held " units, its share is " share
                ", so it waits behind the other swarms")
    :load  (str "builders may hold " builders " units while " (str/join " and " (map name strained))
                (if (next strained) " are" " is") " high")
    :line  (str "it would fit, but nobody overtakes " (first ahead) ", the head of the line")
    :limit (str "the lings at work hold " used " units; at host memory " (name state)
                " the limit is " limit)))

(defn twice
  "Why a request whose `id` waits or runs already is refused."
  [id]
  (str "a ling named " id " already waits or runs; use another name"))

(defn refused
  "Why the helper of `facts` will not start under `rule`, and what to do instead."
  [rule facts]
  (str (unread facts) (why-refused rule facts) ". " advice))

(defn waiting
  "Why the request of `facts` waits under `rule`, and what goes before it."
  [rule {:keys [first-starts ahead] :as facts}]
  (str (unread facts)
       (when (seq first-starts) (str (str/join ", " first-starts) " start first; "))
       (why-waiting rule facts)
       (when (seq ahead) (str "; " (count ahead) " ahead in the line"))))

(m/=> twice [:=> [:cat :string] :string])
(m/=> refused [:=> [:cat [:enum :head-waits :ceiling :waited] :map] :string])
(m/=> waiting [:=> [:cat [:enum :crit :limit :load :share :line] :map] :string])
