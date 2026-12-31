;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.claim.grant
  "Which parked claim requests to grant, given what is held now.

   A request is {:request/agent id :request/spans [span-like]} and is granted
   whole or not at all. `decide` walks the requests in arrival order.

   Pure: `callers-fn` and `ctx` are the ones `span/conflicts` takes."
  (:require [hive-agent.swarm.claim.span :as span]))

(def Request
  [:map
   [:request/agent :any]
   [:request/spans [:sequential :any]]])

(def Decision
  [:map
   [:granted [:vector Request]]
   [:waiting [:vector [:map
                       [:request Request]
                       [:blocked-by [:vector :map]]]]]])

(defn- rows
  "The request's spans as claim rows held by its agent."
  [ctx {:request/keys [agent spans]}]
  (mapv #(assoc (span/span ctx %) :claim/slave agent) spans))

(defn- blockers
  "Every row of `taken` that blocks one of the request's spans."
  [callers-fn ctx taken {:request/keys [agent spans]}]
  (into [] (comp (mapcat #(span/conflicts callers-fn taken % agent ctx))
                 (distinct))
        spans))

(defn decide
  "Grant what can be granted from `requests` (arrival order) against `held`
   claim rows (span plus :claim/slave).

   A request is granted when none of its spans is blocked by a held claim of
   another agent or by a request granted earlier in this pass. With `:fair?`
   (default true) a request still waiting also reserves its spans, so a later
   request that collides with it waits behind it.

   opts: {:callers-fn f :ctx ctx :fair? bool}

   Returns {:granted [request] :waiting [{:request r :blocked-by [conflict]}]}."
  ([held requests] (decide held requests nil))
  ([held requests {:keys [callers-fn ctx fair?] :or {fair? true}}]
   (-> (reduce (fn [{:keys [taken] :as st} request]
                 (let [found (blockers callers-fn ctx taken request)]
                   (if (empty? found)
                     (-> st
                         (update :granted conj request)
                         (update :taken into (rows ctx request)))
                     (cond-> (update st :waiting conj {:request request :blocked-by found})
                       fair? (update :taken into (rows ctx request))))))
               {:granted [] :waiting [] :taken (vec held)}
               requests)
       (dissoc :taken))))
