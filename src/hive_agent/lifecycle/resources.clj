;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.lifecycle.resources
  "Per-ling resource ownership — channels, caches, claims.
   Implements IResourceOwner so ling kill! can iterate and release.

   Moved from hive-mcp.agent.ling.resources in task c1: hive-mcp owns the
   IResourceOwner protocol + registry; hive-agent owns this concretion and
   wires it in via IAddon.init! (requiring-resolve from spawn.clj)."
  (:require [clojure.core.async :as async]
            [hive-spi.lifecycle.ports :as lifecycle]
            [hive-spi.lifecycle.registry :as reg]
            [taoensso.timbre :as log]
            [hive-dsl.result :as result]
            [malli.core :as m]))

(defrecord LingResources [ling-id channels-atom caches-atom claims-fn]
  lifecycle/IResourceOwner
  (owner-id [_] ling-id)
  (owned-resources [_]
    {:channel-count (count @channels-atom)
     :cache-keys    (keys @caches-atom)
     :claims        (when claims-fn (claims-fn))})
  (release-all! [_]
    (log/info "LingResources release-all!" {:ling-id ling-id
                                            :channels (count @channels-atom)
                                            :caches   (count @caches-atom)})
    (doseq [ch @channels-atom]
      (result/rescue nil (async/close! ch)))
    (reset! channels-atom #{})
    (reset! caches-atom {})))

(defn make-ling-resources
  "Factory + auto-register. Returns the LingResources instance.
   Callers at spawn time should hold the returned value and pass the
   channels-atom / caches-atom to per-ling channel/cache creators."
  [ling-id claims-fn]
  (let [r (->LingResources ling-id (atom #{}) (atom {}) claims-fn)]
    (reg/register-resource-owner! ling-id r)
    r))

(def ^:private LingId
  [:string {:min 1 :gen/elements ["ling-a" "ling-b"]}])

(def ^:private Channel
  "A core.async channel."
  [:fn {:error/message "a core.async channel"
        :gen/schema    :nil
        :gen/fmap      (fn [_] (async/chan))}
   #(satisfies? clojure.core.async.impl.protocols/Channel %)])

(m/=> make-ling-resources
  [:=> [:cat LingId [:maybe [:=> [:cat] :any]]]
   [:fn {:error/message "a LingResources IResourceOwner"
         :gen/schema    :nil
         ;; an unregistered instance: generating must not touch the registry
         :gen/fmap      (fn [_] (->LingResources "gen" (atom #{}) (atom {}) nil))}
    #(satisfies? lifecycle/IResourceOwner %)]])

(defn release-ling-resources!
  "Release and unregister. Called from ling/kill!. Safe if missing."
  [ling-id]
  (when-let [r (reg/get-resource-owner ling-id)]
    (lifecycle/release-all! r)
    (reg/unregister-resource-owner! ling-id)))

(m/=> release-ling-resources!
  ;; nil when no owner is registered; else the registry's unregister answer.
  [:=> [:cat :any] :any])

(defn register-channel!
  "Attach a core.async channel to the ling's LingResources so kill closes it.
   Idempotent (channel set dedupes). Safe if ling-id isn't registered
   (degrades to no-op + debug log). Returns the channel unchanged so it
   can be used in threading / let-binding contexts."
  [ling-id ch]
  (if-let [owner (reg/get-resource-owner ling-id)]
    (do (swap! (:channels-atom owner) conj ch)
        ch)
    (do (log/debug "register-channel!: no owner for" ling-id)
        ch)))

(m/=> register-channel! [:=> [:cat :any Channel] Channel])
