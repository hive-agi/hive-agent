;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.registration-trifecta-test
  "The host's single-ling door registers as a :chat-points backend, and a
   spawn's :resume and :chat-run-id reach the composed backend through it.
   Ports are stubs."
  (:require [clojure.test.check.generators :as gen]
            [hive-agent.provider.rewire :as rewire]
            [hive-agent.provider.rewire-trifecta-test :as rt]
            [hive-spi.addon.headless :as headless]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- recorder [seen]
  (reify headless/IHeadlessBackend
    (headless-id [_] :live)
    (headless-spawn! [_ ctx opts]
      (swap! seen conj (select-keys (merge ctx opts) [:resume :chat-run-id]))
      (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ _ _] nil)
    (headless-kill! [_ _] nil)
    (headless-interrupt! [_ _] nil)))

(defn registration-case
  "Rewire a host, then spawn through the door it registered with SPAWN-OPTS:
   the registration's :capabilities and :priority, and the chat-point keys
   the composed backend received."
  [spawn-opts]
  (let [seen       (atom [])
        registered (atom nil)]
    (rewire/rewire! (atom {:backend (recorder seen)})
                    {:routing-env  (fn [_] (rt/env-of #{:kimi}))
                     :register!    (fn [id b o] (reset! registered [id b o]))
                     :update-wave! (fn [& _] nil)})
    (let [[_ door opts] @registered]
      (headless/headless-spawn! door {:id "r" :model "kimi"} (assoc spawn-opts :task "t"))
      {:capabilities (:capabilities opts)
       :priority     (:priority opts)
       :seen         @seen})))

(def ^:private original registration-case)

(defn- capability-dropped [o]
  (update (original o) :capabilities disj :chat-points))

(defn- resume-dropped [o]
  (assoc (original o) :seen [{}]))

(def inputs
  [{}
   {:resume {:run-id "run-1"}}
   {:resume {:run-id "run-1" :at {:seq 3}} :chat-run-id "chat-2"}])

(deftrifecta registration
  hive-agent.provider.registration-trifecta-test/registration-case
  {:golden-path "test/golden/provider/registration.edn"
   :cases       (into {} (map (fn [o] [(pr-str o) o])) inputs)
   :gen         (gen/elements inputs)
   :pred        #(and (contains? (:capabilities %) :chat-points)
                      (= 10 (:priority %))
                      (vector? (:seen %)))
   :num-tests   20
   :mutations   [["capability-dropped" capability-dropped]
                 ["resume-dropped"     resume-dropped]]})
