;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.ss-watch
  "`bb ss-watch`: the sixth-sense fallback receptor for a session without
   Claude Code channels. Polls hive-agent.sixth-sense.api/drain-wire over the
   hive JVM's nREPL and prints one line per sense:

     [class] agent: text

   Meant for Claude Code's Monitor tool. Port: BB_MCP_NREPL_PORT (default
   7910); host: BB_MCP_NREPL_HOST (default 127.0.0.1); poll interval:
   SS_WATCH_INTERVAL_MS (default 2000). Receptor args: --parent ID (absent:
   BB_MCP_SENSE_PARENT, else CLAUDE_SWARM_SLAVE_ID; '*' or 'all': any
   parent), --project ID (repeatable), --class ask (repeatable). Survives
   server restarts by reconnecting; starts at the log's head unless
   --from-start.

   A coordinator's lings carry the raw caller id as their parent, so a
   coordinator passes --parent coordinator:<session> (the value `ss status`
   or the spawn response shows); see `parent-env-keys`.

   Every drain carries the log's :epoch. A changed epoch is accepted only
   after two consecutive polls, avoiding replay during a remount flap. A
   confirmed new epoch starts at 0 unless previously seen; returning to an
   old epoch resumes its remembered cursor. `step` is that decision, pure."
  (:require [bencode.core :as b]
            [clojure.edn :as edn]
            [clojure.string :as str])
  (:import (java.net Socket)
           (java.io PushbackInputStream)))

(defn- env [k d] (or (System/getenv k) d))

(defn- bytes->str [x] (if (bytes? x) (String. ^bytes x "UTF-8") x))

(defn- nrepl-eval
  "Eval `code` on host:port; the printed :value, or throw."
  [host port code]
  (with-open [s (Socket. ^String host (int port))]
    (.setSoTimeout s 15000)
    (let [out (.getOutputStream s)
          in  (PushbackInputStream. (.getInputStream s))
          id  (str (random-uuid))]
      (b/write-bencode out {"op" "eval" "code" code "id" id})
      (loop [value nil err nil]
        (let [msg    (update-vals (b/read-bencode in) bytes->str)
              value  (or (get msg "value") value)
              err    (or (get msg "err") (get msg "ex") err)
              status (get msg "status")]
          (if (and status (some #(= "done" (bytes->str %)) status))
            (if value value (throw (ex-info (str "nREPL eval failed: " err) {})))
            (recur value err)))))))

(defn format-sense
  "One printable line per wire sense. Pure."
  [{:strs [class agent text]}]
  (str "[" class "] " agent ": " (str/replace (or text "") #"\s+" " ")))

(def parent-env-keys
  "Env vars naming the parent to hear, in precedence order: an absent
   --parent defaults to the first one set. BB_MCP_SENSE_PARENT is the
   explicit override; CLAUDE_SWARM_SLAVE_ID lets a ling hear its own lings.
   A coordinator's lings record the raw caller id \"coordinator:<session>\",
   which no env var carries, so a coordinator passes
   --parent coordinator:<session> (the value `ss status` or the spawn
   response shows) or sets BB_MCP_SENSE_PARENT to it."
  ["BB_MCP_SENSE_PARENT" "CLAUDE_SWARM_SLAVE_ID"])

(def any-parent
  "--parent values that lift the parent filter (hear every parent)."
  #{"*" "all"})

(defn- default-parent
  [env]
  (some #(let [v (get env %)] (when-not (str/blank? v) v)) parent-env-keys))

(defn parse-args
  "argv -> watch options. Pure: `env` is the process environment as a map.
   --parent ID filters to ID's lings; --parent '*' or 'all' hears every
   parent; no --parent defaults to `parent-env-keys` (none set: no filter)."
  [env args]
  (let [opts (loop [[a v & more :as xs] args acc {:projects [] :classes []}]
               (cond
                 (empty? xs) acc
                 (= a "--parent")     (recur more (assoc acc :parent v))
                 (= a "--project")    (recur more (update acc :projects conj v))
                 (= a "--class")      (recur more (update acc :classes conj v))
                 (= a "--from-start") (recur (cons v more) (assoc acc :from-start true))
                 :else (recur (cons v more) acc)))
        parent (if (contains? opts :parent) (:parent opts) (default-parent env))]
    (assoc opts :parent (when-not (or (str/blank? parent) (any-parent parent)) parent))))

(defn drain-form
  "The form evaluated on the host. Pure."
  [cursor {:keys [parent projects classes]}]
  (pr-str
   (list 'do
         '(require 'hive-agent.sixth-sense.api)
         (list 'hive-agent.sixth-sense.api/drain-wire
               {:cursor cursor
                :receptor (cond-> {}
                            parent (assoc :parent parent)
                            (seq projects) (assoc :projects projects)
                            (seq classes) (assoc :classes classes))}))))

(defn initial-watch
  "The watcher before its first drain. --from-start drains from 0 and prints
   it; otherwise the first batch only positions the cursor at the head."
  [{:keys [from-start]}]
  {:cursor (if from-start 0 nil) :epoch nil :skip? (not from-start)})

(defn step
  "Fold one drain result into the watcher. Pure. An unfamiliar epoch must
   persist for two consecutive polls before switching; a transient remount
   never discards the old cursor. Previously visited epochs resume at their
   saved cursor rather than replaying their log. A confirming poll still used
   the old epoch's cursor, so its batch is discarded and the next poll drains
   from the selected epoch's cursor."
  [{:keys [epoch skip? pending cursors] :as watch}
   {senses :senses cursor :cursor new-epoch :epoch}]
  (cond
    (nil? epoch)
    {:watch (assoc watch :cursor cursor :epoch new-epoch :skip? false)
     :print (if skip? [] (vec senses))}

    (= epoch new-epoch)
    {:watch (cond-> (assoc watch :cursor cursor)
              pending (dissoc :pending))
     :print (vec senses)}

    (= new-epoch (:epoch pending))
    {:watch (-> watch
                (assoc :cursors (assoc cursors epoch (:cursor watch))
                       :epoch new-epoch
                       :cursor (get cursors new-epoch 0)
                       :skip? false)
                (dissoc :pending))
     :print []}

    :else
    {:watch (assoc watch :pending {:epoch new-epoch})
     :print []}))

(def max-misses
  "Consecutive unreachable polls after which the watch exits 1
   (SS_WATCH_MAX_MISSES overrides)."
  30)

(defn miss
  "Count one unreachable poll against LIMIT: {:misses n :exit 1-or-nil}. Pure."
  [{:keys [misses]} limit]
  (let [n (inc (long (or misses 0)))]
    {:misses n :exit (when (>= n limit) 1)}))

(defn hit
  "A reachable poll resets the miss count. Pure."
  [state]
  (assoc state :misses 0))

(defn -main [& args]
  (let [host     (env "BB_MCP_NREPL_HOST" "127.0.0.1")
        port     (parse-long (env "BB_MCP_NREPL_PORT" "7910"))
        interval (parse-long (env "SS_WATCH_INTERVAL_MS" "2000"))
        limit    (parse-long (env "SS_WATCH_MAX_MISSES" (str max-misses)))
        opts     (parse-args (into {} (System/getenv)) args)]
    (loop [watch (initial-watch opts) down {:misses 0}]
      (let [res (try (edn/read-string (nrepl-eval host port (drain-form (:cursor watch) opts)))
                     (catch Exception e
                       (when (zero? (:misses down))
                         (binding [*out* *err*]
                           (println "ss-watch: hive unreachable on" (str host ":" port "-") (ex-message e))))
                       ::down))]
        (if (= ::down res)
          (let [down' (miss down limit)]
            (if-let [code (:exit down')]
              (do (binding [*out* *err*]
                    (println "ss-watch: hive unreachable for" limit "polls in a row; giving up"))
                  (System/exit code))
              (do (Thread/sleep interval) (recur watch down'))))
          (let [{watch' :watch lines :print} (step watch res)]
            (when (and (:epoch watch) (not= (:epoch watch) (:epoch watch')))
              (binding [*out* *err*]
                (println "ss-watch: sense log epoch changed (hive restarted); resuming from its start")))
            (doseq [s lines] (println (format-sense s)))
            (flush)
            (Thread/sleep interval)
            (recur watch' (hit down))))))))
