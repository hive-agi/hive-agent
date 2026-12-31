;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.inbox-consumer
  "The port a live run reads its ling's HIVE_INBOX through (an earlier bug report, the hive-agent half).

   The host owns the one in-process consumer of HIVE_INBOX
   (hive-mcp.nats.inbox-consumer/consume!, shared with the hive-scripts
   monitor and the :inbox await source). hive-agent never names the host at
   compile time: `host-port` soft-resolves that fn at run start. Off-host, or
   on a host too old to carry it, the answer is nil, and the run keeps the
   reader it had (hive-agent.loop.nats-inbox's own jnats pull) or none.

   InboxConsumerPort is a fn map:
     :consume! (fn [inbox-id handler opts] -> stop fn)
               hands every message of the inbox, as {:id :body :meta ...},
               to (handler msg). The handler answers a Verdict: :ack (taken),
               :nak (redeliver later) or :stop (not taken: stop reading, and
               the message waits in the durable for the next reader). opts
               carries :on-stop (fn [reason]), called once when the consumer
               stops on its own. The stop fn is 0-arity and idempotent.
     :live?    (optional, fn [] -> boolean) true when a bus is there to read.
               An absent :live? counts as live. With no bus, a run attaches
               nothing.

   Tests hold a stub to this contract (`port?` plus the Verdict answers), so
   no test redefines a var to swap the transport."
  (:require [hive-agent.host.ports :as host]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def Verdict
  "What a handler answers for one message (the host's own vocabulary)."
  [:enum :ack :nak :stop])

(def InboxConsumerPort
  [:map
   [:consume! ifn?]
   [:live? {:optional true} ifn?]])

(defn port?
  "True when X has the InboxConsumerPort shape. It checks the shape only and
   invokes nothing, so asking never starts a consumer."
  [x]
  (m/validate InboxConsumerPort x))

(def host-consume-sym
  "The host's in-process consumer, resolved at run time, never required."
  'hive-mcp.nats.inbox-consumer/consume!)

(defn- soft-resolve
  [sym]
  (try (requiring-resolve sym)
       (catch Throwable _ nil)))

(defn host-port
  "The InboxConsumerPort over the host's consume!, or nil when this JVM has
   no such host (standalone, tests, an older host). Never throws. Its :live?
   is the host's NATS connection (hive-agent.host.ports), so a run that
   starts while the bus is down attaches nothing instead of spinning on
   retries. HOST-OPTS go to every consume! call as they are (e.g. the host's
   own :source / :arm! / :wait-ms ports, which a conformance test injects);
   the run's :on-stop wins over theirs."
  ([] (host-port nil))
  ([host-opts]
   (when-let [consume (soft-resolve host-consume-sym)]
     {:consume! (fn [inbox-id handler opts]
                  (consume inbox-id handler (merge host-opts (select-keys opts [:on-stop]))))
      :live?    #(some? (host/live-nats-connection))})))

(defn live?
  "True when PORT says a bus is there to read. A port without :live? is
   live; a :live? that throws counts as no bus. Never throws."
  [port]
  (if-let [f (:live? port)]
    (try (boolean (f))
         (catch Throwable t
           (log/debug "[inbox-consumer] live? failed; treating as no bus" {:error (ex-message t)})
           false))
    true))

(m/=> port? [:=> [:cat :any] :boolean])
(m/=> host-port [:function
                 [:=> [:cat] [:maybe InboxConsumerPort]]
                 [:=> [:cat [:maybe :map]] [:maybe InboxConsumerPort]]])
(m/=> live? [:=> [:cat [:maybe :map]] :boolean])
