;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.nats-inbox
  "The NATS consumer of one headless loop: it reads the ling's inbox subject
   hive.v1.inbox.<ling-id> and feeds the loop's own inbox, the queue
   headless-dispatch! fills in-process (hive-agent.loop.inbox).

   The host (hive-mcp) arms the durable inbox-<ling-id> on the HIVE_INBOX
   stream when it spawns the ling and disarms it on kill. This namespace only
   ATTACHES to it: bb-agentic's start! attaches the run, finish-run! detaches
   it. The host's :delivery chain sends to the ling over NATS only while
   `attached?` says a consumer is reading; otherwise it falls through to the
   in-process :headless-ling route.

   Dedup: a message id is remembered per ling id, process-wide, and outlives
   the attachment, so a message JetStream redelivers (ack lost, a run
   recycled or resumed under the same id) is acked and dropped, never
   offered twice. `forget!` drops the memory when the ling is gone.

   Ack discipline: a message is acked only after the loop's inbox took it. A
   closed inbox (the run is ending) naks it and the consumer stops, so the
   next run attached under this id receives it.

   Ports: the connection comes from hive-agent.host.ports (nil standalone),
   and every attachment takes an injectable :fetch-fn, so tests drive the
   consumer with scripted batches and no broker."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.host.ports :as host]
            [malli.core :as m]
            [taoensso.timbre :as log]
            [hive-agent.loop.inbox-order :as order]
            [hive-agent.loop.inbox-consumer :as ic])
  (:import [io.nats.client Connection FetchConsumeOptions Message]))

;; =============================================================================
;; Pure
;; =============================================================================

(def stream-name "HIVE_INBOX")

(defn inbox-id
  "The inbox id of LING-ID: the id with every ':' written '-', as the host
   encodes it (hive-mcp.nats.inbox/encode-inbox-id). nil when the result is
   not a valid subject token (1-64 of letters, digits, '-', '_')."
  [ling-id]
  (when (string? ling-id)
    (let [id (str/replace ling-id ":" "-")]
      (when (re-matches #"^[A-Za-z0-9_-]{1,64}$" id) id))))

(defn subject [id] (str "hive.v1.inbox." id))
(defn durable [id] (str "inbox-" id))

(defn decode
  "Stored bytes as {:id :body :meta}. A payload that is not an envelope is
   its raw text under :body with no :id (it cannot be deduplicated).

   Only :id, :body and :meta are read from the envelope: an :origin or :from
   a publisher puts on the wire is DROPPED here, so a JSON-object body can
   never choose a message's origin (H1). The origin of an inbound message is
   the transport's, not the wire's."
  [^bytes data]
  (let [s (String. data "UTF-8")
        e (try (json/read-str s :key-fn keyword) (catch Exception _ nil))]
    (if (and (map? e) (contains? e :body))
      (select-keys e [:id :body :meta])
      {:body s})))

(m/=> inbox-id [:=> [:cat :any] [:maybe :string]])

;; =============================================================================
;; Dedup memory (process-wide, per ling id)
;; =============================================================================

(def ^:private seen-cap
  "How many message ids are remembered per ling: far beyond the stream's
   2-minute duplicate window at any dispatch rate a ling sees."
  512)

(defonce ^:private seen (atom {}))

(defn seen?
  "True when message MSG-ID was already delivered to LING-ID's loop."
  [ling-id msg-id]
  (boolean (and msg-id (contains? (get-in @seen [ling-id :ids]) msg-id))))

(defn- remember!
  [ling-id msg-id]
  (when msg-id
    (swap! seen update ling-id
           (fn [{:keys [ids order] :or {ids #{} order clojure.lang.PersistentQueue/EMPTY}}]
             (if (contains? ids msg-id)
               {:ids ids :order order}
               (let [order (conj order msg-id)
                     ids   (conj ids msg-id)]
                 (if (> (count order) seen-cap)
                   {:ids (disj ids (peek order)) :order (pop order)}
                   {:ids ids :order order})))))))

(defn forget!
  "Drop LING-ID's dedup and ordering memory (the ling is gone for good)."
  [ling-id]
  (swap! seen dissoc ling-id)
  (order/forget! ling-id)
  nil)

;; =============================================================================
;; Attachments
;; =============================================================================

(defonce ^:private attachments
  ;; ling-id -> {:token obj :running? atom :stats atom :thread Thread}
  (atom {}))

(defn attached?
  "True while a consumer is attached for LING-ID: the host's :delivery chain
   reads this to decide whether the NATS route can reach the ling."
  [ling-id]
  (boolean (get @attachments ling-id)))

(defn status
  "LING-ID's consumer: {:attached? :delivered :duplicates :naked}."
  [ling-id]
  (if-let [{:keys [stats]} (get @attachments ling-id)]
    (assoc @stats :attached? true)
    {:attached? false}))

(m/=> attached? [:=> [:cat :any] :boolean])

(defn message-verdict
  "Hand ONE fetched message MSG ({:id :body :meta}) to OFFER! (fn [body] ->
   truthy when the loop's inbox took it) and answer :ack or :stop. A message
   id already seen for LING-ID answers :ack and is not offered again. A
   message stamped with a ling sequence (:meta :ling-seq) first waits until
   the message sent before it was handed off, whichever route carried that
   one (hive-agent.loop.inbox-order), and is marked handed off once offered.
   A refused offer answers :stop and remembers nothing, so the next run gets
   the message. STATS is an atom of counters. The caller acks or naks."
  [ling-id {:keys [id body meta]} offer! stats]
  (cond
    (seen? ling-id id)
    (do (swap! stats update :duplicates (fnil inc 0))
        (log/info "[nats-inbox] Dropped a redelivered message" {:ling-id ling-id :msg-id id})
        (order/release! ling-id meta)
        :ack)

    (do (when (= :timeout (order/await-turn! ling-id meta))
          (swap! stats update :out-of-order (fnil inc 0)))
        (offer! body))
    (do (remember! ling-id id)
        (order/release! ling-id meta)
        (swap! stats update :delivered (fnil inc 0))
        :ack)

    :else :stop))

(defn deliver-batch!
  "Hand each fetched message of MSGS ({:id :body :meta :ack! :nak!}) to
   OFFER! in order through `message-verdict`, acking each one taken (a
   duplicate included). A refused offer naks that message and every later
   one and answers :closed, so the caller stops. Answers :ok otherwise.
   STATS is an atom of counters."
  [ling-id msgs offer! stats]
  (loop [[msg & more] msgs]
    (cond
      (nil? msg) :ok

      (= :ack (message-verdict ling-id msg offer! stats))
      (do ((:ack! msg)) (recur more))

      :else
      (do (doseq [{nak! :nak!} (cons msg more)] (nak!))
          (swap! stats update :naked (fnil + 0) (inc (count more)))
          :closed))))

(defn- jnats-fetch
  "Default :fetch-fn: pull up to N messages from the durable inbox-<id>,
   waiting up to WAIT-MS for the first. Each message carries ack!/nak!."
  [^Connection conn id n wait-ms]
  (let [cc   (.getConsumerContext conn ^String stream-name ^String (durable id))
        opts (-> (FetchConsumeOptions/builder)
                 (.maxMessages (int n))
                 (.expiresIn (long wait-ms))
                 (.build))
        fr   (.fetch cc opts)]
    (loop [acc []]
      (if-let [^Message msg (.nextMessage fr)]
        (recur (conj acc (assoc (decode (.getData msg))
                                :ack! #(.ack msg)
                                :nak! #(.nak msg))))
        acc))))

(def ^:private idle-ms
  "The pause before the next try when there is no connection or a fetch
   failed (not armed yet, a broker blip)."
  1000)

(def fetch-wait-ms
  "How long one pull waits for a message (FetchConsumeOptions expiresIn): a
   long poll. jnats derives an idle heartbeat from expiresIn for every
   simplified-API fetch; at its 1 s minimum a pull per second per ling missed
   that heartbeat on a loaded host and logged SEVERE heartbeatAlarm, one line
   per ling per second. A long poll makes one pull, and one heartbeat
   watcher, per 15 s of quiet. detach! interrupts the waiting thread, so
   stopping stays prompt."
  15000)

(defn- pause [] (try (Thread/sleep (long idle-ms)) :ok (catch InterruptedException _ :stop)))

(defn- consume-loop
  [ling-id id running? {:keys [fetch-fn conn-fn offer! stats wait-ms]}]
  (fn []
    (loop []
      (when @running?
        (let [out (try
                    (if-let [conn (conn-fn)]
                      (deliver-batch! ling-id (fetch-fn conn id 16 wait-ms) offer! stats)
                      (pause))
                    (catch InterruptedException _ :stop)
                    (catch Throwable t
                      ;; Not armed yet, or a broker blip: try again shortly.
                      (log/debug "[nats-inbox] fetch failed" {:ling-id ling-id :error (ex-message t)})
                      (pause)))]
          (if (#{:closed :stop} out)
            (reset! running? false)
            (recur)))))))

(defn- drop-if-held
  [a ling-id token]
  (if (identical? token (get-in a [ling-id :token])) (dissoc a ling-id) a))

(defn detach!
  "Stop LING-ID's consumer when TOKEN (attach!'s or attach-port!'s answer)
   still holds it. Unacked messages stay in the durable for the next
   attachment. True when this call detached it."
  [ling-id token]
  (let [[before _] (swap-vals! attachments drop-if-held ling-id token)
        held       (get before ling-id)]
    (when (and held (identical? token (:token held)))
      (reset! (:running? held) false)
      (when-let [^Thread t (:thread held)] (.interrupt t))
      (when-let [stop! (some-> (:stop!* held) deref)]
        (try (stop!)
             (catch Throwable t
               (log/warn "[nats-inbox] port consumer stop failed" {:ling-id ling-id :error (ex-message t)}))))
      true)))

(defn attach!
  "Attach a consumer for LING-ID that hands each message body to OFFER!.
   opts: :fetch-fn (fn [conn id n wait-ms] -> [msg]) and :conn-fn (fn [] ->
   conn), defaulting to jnats and the host's live connection; :wait-ms, how
   long one pull waits (default `fetch-wait-ms`, a long poll); :thread? false
   registers the attachment without starting the reader (tests). A later
   attach! for the same id replaces this one. A reader that stops on its own
   (the loop's inbox closed) detaches itself. Answers the token `detach!`
   takes, or nil when LING-ID is no valid inbox id."
  ([ling-id offer!] (attach! ling-id offer! nil))
  ([ling-id offer! {:keys [fetch-fn conn-fn thread? wait-ms] :or {thread? true}}]
   (when-let [id (inbox-id ling-id)]
     (when-let [prev (get-in @attachments [ling-id :token])]
       (detach! ling-id prev))
     (let [token    (Object.)
           running? (atom true)
           stats    (atom {:delivered 0 :duplicates 0 :naked 0})
           thread   (when thread?
                      (doto (Thread. ^Runnable
                             (consume-loop ling-id id running?
                                           {:fetch-fn (or fetch-fn jnats-fetch)
                                            :conn-fn  (or conn-fn host/live-nats-connection)
                                            :wait-ms  (long (or wait-ms fetch-wait-ms))
                                            :offer!   offer!
                                            :stats    stats})
                             (str "ling-nats-inbox-" id))
                        (.setDaemon true)))]
       (add-watch running? ::stopped
                  (fn [_ _ _ now]
                    (when-not now (swap! attachments drop-if-held ling-id token))))
       (swap! attachments assoc ling-id {:token token :running? running? :stats stats
                                         :thread thread})
       (when thread (.start ^Thread thread))
       (log/info "[nats-inbox] Consumer attached" {:ling-id ling-id :subject (subject id)})
       token))))

(defn attach-port!
  "Attach LING-ID's consumer through PORT (an InboxConsumerPort,
   hive-agent.loop.inbox-consumer), the host's in-process HIVE_INBOX
   consumer, instead of this namespace's own jnats pull. Each message goes
   through `message-verdict`, so dedup and ling-sequence ordering hold
   whichever reader runs, and `attached?` answers for it like any
   attachment. A later attach for the same id replaces this one. A consumer
   that stops on its own (the loop's inbox closed: :stop) detaches itself.
   Answers the token `detach!` takes, or nil when LING-ID is no valid inbox
   id."
  [ling-id offer! port]
  (when-let [id (inbox-id ling-id)]
    (when-let [prev (get-in @attachments [ling-id :token])]
      (detach! ling-id prev))
    (let [token    (Object.)
          running? (atom true)
          stop!*   (atom nil)
          stats    (atom {:delivered 0 :duplicates 0 :naked 0})
          handler  (fn [msg]
                     (let [v (message-verdict ling-id msg offer! stats)]
                       (when (= :stop v) (swap! stats update :naked (fnil inc 0)))
                       v))]
      (add-watch running? ::stopped
                 (fn [_ _ _ now]
                   (when-not now (swap! attachments drop-if-held ling-id token))))
      (swap! attachments assoc ling-id {:token token :running? running? :stats stats
                                        :stop!* stop!* :via :port})
      (try
        (reset! stop!* ((:consume! port) id handler
                        {:on-stop (fn [_reason] (reset! running? false))}))
        (catch Throwable t
          ;; consume! never started: leave no attachment that claims a reader.
          (reset! running? false)
          (throw t)))
      ;; Detached while consume! was starting: stop what it started.
      (when-not @running?
        (when-let [s @stop!*] (s)))
      (log/info "[nats-inbox] Consumer attached through the host port" {:ling-id ling-id :subject (subject id)})
      token)))

(defn attach-live!
  "Attach LING-ID's consumer only when there is a bus to read: a run that
   starts with no bus (standalone, tests, a NATS outage) keeps the in-process
   route alone. PORT (default: the host's, hive-agent.loop.inbox-consumer/
   host-port) is preferred when present and live; with no port, this
   namespace's jnats reader is used when the host has a live connection.
   Answers a 0-arg detach fn, or nil. Never throws."
  ([ling-id offer!] (attach-live! ling-id offer! (ic/host-port)))
  ([ling-id offer! port]
   (try
     (if port
       (when (ic/live? port)
         (when-let [token (attach-port! ling-id offer! port)]
           #(detach! ling-id token)))
       (when (host/live-nats-connection)
         (when-let [token (attach! ling-id offer!)]
           #(detach! ling-id token))))
     (catch Throwable t
       (log/warn "[nats-inbox] attach failed; in-process route only"
                 {:ling-id ling-id :error (ex-message t)})
       nil))))

(m/=> message-verdict [:=> [:cat :any :map ifn? :any] [:enum :ack :stop]])
(m/=> attach-port! [:=> [:cat :any ifn? ic/InboxConsumerPort] :any])
(m/=> attach-live! [:function
                    [:=> [:cat :any ifn?] [:maybe ifn?]]
                    [:=> [:cat :any ifn? [:maybe :map]] [:maybe ifn?]]])
