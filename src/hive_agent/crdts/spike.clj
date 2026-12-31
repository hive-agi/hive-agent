(ns hive-agent.crdts.spike
  "T1 duplex spike — two `IPeerTransport` peers connected in-process.

   The spike is intentionally minimal: it exercises the protocol seam
   without binding to kabel. Once `KabelTransport` lands, this ns should
   stay valid by parameterizing `spawn-peer-pair` on a transport factory.

   Usage:
       (let [{:keys [peer-a peer-b]} (spawn-peer-pair)]
         (subscribe! peer-b (fn [m] (prn :b-saw m)))
         (send! peer-a {:type :ping}) ;; → peer-b cb fires with the same map
         (disconnect! peer-a))"
  (:require [hive-agent.crdts.transport :as transport]))

(defn spawn-peer-pair
  "Create and connect two in-memory peers. Returns
     {:peer-a IPeerTransport :peer-b IPeerTransport}
   with both already in :connected state."
  ([] (spawn-peer-pair "peer-a" "peer-b"))
  ([id-a id-b]
   (let [{:keys [peer-a peer-b]} (transport/in-memory-pair id-a id-b)]
     (transport/connect! peer-a)
     (transport/connect! peer-b)
     {:peer-a peer-a :peer-b peer-b})))
