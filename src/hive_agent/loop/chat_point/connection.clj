;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.chat-point.connection
  "The datahike connection of a chat-point store, replaced when its writer dies.

   A transaction that cannot be applied fails its own caller only. A COMMIT
   that fails (I/O error, disk full), or a java Error in the writer, fails
   every transaction under way and closes the writer until somebody connects
   again. A store keeps its connection for the life of the process, so one
   such failure once meant that no turn was recorded until a restart.

   `api` answers the functions of datahike.api. Those that take a connection
   go to the connection that stands in for it now, so a caller keeps the one it
   opened. `transact` that finds the writer closed connects again, once for all
   callers that failed on the same connection, and sends the transaction a
   second time; a second failure is thrown. The failed commit may have reached
   the disk, so a transaction must be safe to send twice. Those of the
   chat-point store are: their entities carry a unique key or an entity id.

   Datahike is resolved lazily so this ns loads without the dependency."
  (:require [clojure.core.async.impl.protocols :as async-impl]
            [taoensso.timbre :as log])
  (:import [java.util.concurrent ConcurrentHashMap]
           [java.util.concurrent.locks ReentrantReadWriteLock]
           [java.util.function Function]))

(defn- raw [sym]
  (try (requiring-resolve (symbol "datahike.api" (name sym)))
       (catch Throwable _ nil)))

(defn- stored-config-mismatch [^Throwable t]
  (loop [t t]
    (when t
      (let [data (ex-data t)]
        (case (:type data)
          ;; the store on disk was made with another history setting
          :config-does-not-match-stored-db (:stored-config data)
          ;; this JVM already holds a connection opened with the other one
          :config-does-not-match-existing-connections
          (let [c (:existing-connections-config data)]
            (if (map? c) c (first c)))
          (recur (.getCause t)))))))

(defn connect
  "Connect with `cfg`, or, when the store was created with another history
   setting, with the one it was created with: a store keeps its own."
  [cfg]
  (try ((raw 'connect) cfg)
       (catch Throwable t
         (if-let [stored (stored-config-mismatch t)]
           ((raw 'connect) (assoc cfg :keep-history? (:keep-history? stored)))
           (throw t)))))

;; connection -> its cell, an atom of {:conn :cfg}, or of {:conn nil :cfg :error}
;; after a reconnect that failed. A connection and those that replaced it share
;; the cell. Entries stay: a process opens one chat-point store and keeps it.
(defonce ^:private ^ConcurrentHashMap cells (ConcurrentHashMap.))

;; Held for reading while a connection is looked up and used, for writing while
;; one is replaced. datahike never answers a transaction sent on a released
;; connection, so nobody may be between the two then. One lock for all cells,
;; because two of them can hold the same connection: datahike hands one out to
;; every open of a database.
(defonce ^:private ^ReentrantReadWriteLock conn-lock (ReentrantReadWriteLock.))

(defn- peek-db
  "The value CONN holds, or :released. No I/O, unlike a deref of CONN."
  [conn]
  @(:wrapped-atom conn))

(defn- open? [conn] (boolean (and conn (not= :released (peek-db conn)))))

(defn- cell-of [conn]
  (.computeIfAbsent cells conn
                    (reify Function
                      (apply [_ c]
                        (atom {:conn c :cfg (when (open? c) (:config (peek-db c)))})))))

(defn- not-connected [^Throwable cause]
  (ex-info (str "The chat-point store is not connected"
                (when cause (str ": " (ex-message cause))))
           {:type :chat-point/not-connected} cause))

(defn- attempt
  "Call F with the connection of the cell. -> {:state :value}, or
   {:state :down? true :error} when there is none. F must not wait for a
   transaction: a reconnect waits for F."
  [cell f]
  (let [l (.readLock conn-lock)]
    (.lock l)
    (try (let [{:keys [conn error] :as s} @cell]
           (if (open? conn)
             {:state s :value (f conn)}
             {:state s :down? true :error (not-connected error)}))
         (finally (.unlock l)))))

(defn- writer-down?
  "Has the writer of CONN stopped, now that a transaction on it failed with T?
   A failed commit closes the queue before it answers. An Error is answered
   first and closes the queue right after."
  [conn t]
  (let [db (peek-db conn)]
    (boolean (or (instance? Error t)
                 (= :released db)
                 (some-> db :writer :transaction-queue async-impl/closed?)))))

(defn- uninterrupted
  "The value of F, run on a thread of its own. An interrupt of the caller does
   not reach F, and is set again afterwards."
  [f]
  (let [fut (future (f))]
    (loop [interrupted? false]
      (let [r (try @fut (catch InterruptedException _ ::again))]
        (if (= ::again r)
          (recur true)
          (do (when interrupted? (.interrupt (Thread/currentThread)))
              r))))))

(defn- replacement
  "The state that follows {:conn :cfg}: its connection released, for every
   holder in the process, and a new one opened. Never throws."
  [{:keys [conn cfg]} ^Throwable why]
  (let [path (get-in cfg [:store :path])]
    (log/warn "[hive-agent] chat-point store" path "lost its writer, connecting again:"
              (ex-message why))
    (try
      (when-not cfg (throw (ex-info "its connection was released before it was used" {})))
      ;; Without the release, connect answers the same dead connection. It then
      ;; waits until the old writer has ended.
      (when (open? conn) ((raw 'release) conn true))
      (let [fresh (connect cfg)]
        (log/warn "[hive-agent] chat-point store" path "is connected again")
        {:conn fresh :cfg cfg})
      (catch Throwable t
        (log/error "[hive-agent] chat-point store" path "could not connect again:" (ex-message t))
        {:conn nil :cfg cfg :error t}))))

(defn- reconnect!
  "Replace the connection of CELL, unless somebody has done so since the caller
   SAW its state: callers that fail together share one reconnect, and its
   failure."
  [cell saw why]
  (let [l (.writeLock conn-lock)]
    (.lock l)
    (try
      (when (identical? saw @cell)
        (let [{:keys [conn] :as s} (uninterrupted #(replacement saw why))]
          (when conn (.putIfAbsent cells conn cell))
          (reset! cell s)))
      (finally (.unlock l)))))

(defn- twice
  "The value of TRY-IT, a function of a cell that answers as `attempt` does. When
   the writer is down, connect again and try once more."
  [conn try-it]
  (let [cell  (cell-of conn)
        r     (try-it cell)
        final (if (:down? r)
                (do (reconnect! cell (:state r) (:error r))
                    (try-it cell))
                r)]
    (if-let [e (:error final)] (throw e) (:value final))))

(defn- send-tx
  "Send TX and wait for its commit, as `attempt` answers."
  [cell tx]
  (let [{:keys [state value down?] :as sent} (attempt cell #((raw 'transact!) % tx))]
    (if down?
      sent
      (try {:state state :value @value}
           (catch Throwable t
             {:state state :error t :down? (writer-down? (:conn state) t)})))))

(defn- transact [conn tx] (twice conn #(send-tx % tx)))

(defn- on-current
  "F of datahike.api, called with the current connection in place of the first
   argument."
  [f]
  (fn [conn & args] (twice conn (fn [cell] (attempt cell #(apply f % args))))))

(defn api
  "The function SYM of datahike.api, nil without datahike. `transact`, `db` and
   `gc-storage` take any connection the store has had (see the ns)."
  [sym]
  (when-let [f (raw sym)]
    (case sym
      transact        transact
      (db gc-storage) (on-current f)
      f)))
