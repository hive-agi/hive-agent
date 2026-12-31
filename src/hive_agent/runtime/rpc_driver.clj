(ns hive-agent.runtime.rpc-driver
  "Shared RPC execution lifecycle for subscription providers."
  (:require [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.lifetime :as lifetime]
            [hive-agent.runtime.kimi :as kimi]
            [hive-agent.runtime.codex :as codex]
            [clojure.string :as str]
            [hive-system.pattern.core :as pattern]
            [malli.core :as m]))

(defprotocol IRpcRuntimeFactory
  (open-runtime! [factory callbacks]))

(defrecord NativeRuntime [provider paths]
  IRpcRuntimeFactory
  (open-runtime! [_ callbacks]
    (case provider
      :kimi (kimi/start! paths callbacks)
      :codex (codex/start! paths callbacks)
      :agy ((requiring-resolve 'hive-agent.runtime.agy/start!) paths callbacks)
      :hermes ((requiring-resolve 'hive-agent.runtime.hermes/start!) paths callbacks)
      (throw (ex-info "Unsupported native runtime." {})))))

(defn wait-request!
  "Await one previously submitted request. Timeouts retain the same id."
  [client sent cancelled?]
  (when-not (contains? sent :ok)
    (throw (ex-info "Native request failed." {:error :driver/request-failed})))
  (loop []
    (when (cancelled?)
      (throw (ex-info "Native request cancelled." {:error :driver/cancelled})))
    (let [reply (rpc/await-response client (:ok sent) 100)]
      (cond
        (= :rpc/timeout (:error reply)) (recur)
        (contains? reply :ok)
        (do (rpc/forget-response! client (:ok sent)) (:ok reply))
        :else (throw (ex-info "Native response unavailable." {:error :driver/response-failed}))))))

(def stop-deadline-ms
  "Wall-clock bound on waiting for a native process to exit after close!.
   Past it the wait ends with :driver/exit-timeout instead of blocking the run
   forever (e.g. a locked keyring that keeps the CLI alive)."
  30000)

(defn stop-and-await!
  "Close CLIENT and wait for native exit, bounded by TIMEOUT-MS."
  ([client] (stop-and-await! client stop-deadline-ms))
  ([client timeout-ms]
   (rpc/close! client)
   (let [deadline (+ (System/nanoTime) (* 1000000 (long timeout-ms)))]
     (loop []
       (cond
         (lifetime/await-exit! client 1000) true
         (>= (System/nanoTime) deadline)
         (throw (ex-info "Native runtime did not exit after close."
                         {:error :driver/exit-timeout :timeout-ms timeout-ms}))
         :else (recur))))))

(def ^:private redaction-patterns
  (do
    (doseq [[id expr] [[:hive-agent.redact/authorization
                        "(authorization\\s*[:=]\\s*(?:bearer|basic)?\\s*)[^\\s,;]+"]
                       [:hive-agent.redact/labelled-secret
                        "((?:[a-z0-9_]*(?:token|secret|password|api[_-]?key|auth)[a-z0-9_]*|[A-Z][A-Z0-9_]*_KEY)\\s*[:=]\\s*)[^\\s,;]+"]
                       [:hive-agent.redact/opaque-token
                        "\\b(?:sk-[A-Za-z0-9_-]{8,}|[A-Za-z0-9_-]{24,})\\b"]
                       [:hive-agent.redact/sensitive-name
                        "token|secret|password|credential|auth|key"]]]
      (pattern/register-pattern! #:pattern{:id id :expr expr :flags #{:case-insensitive}}))
    [:hive-agent.redact/authorization
     :hive-agent.redact/labelled-secret
     :hive-agent.redact/opaque-token]))

(def ^:private public-error-keyword
  [:and :keyword
   [:fn (fn [k] (and (some? (namespace k))
                     (<= 1 (count (namespace k)) 40)
                     (<= 1 (count (name k)) 40)
                     (every? #(or (<= (int \a) (int %) (int \z))
                                  (<= (int \0) (int %) (int \9))
                                  (= % \-)) (rest (namespace k)))
                     (every? #(or (<= (int \a) (int %) (int \z))
                                  (<= (int \0) (int %) (int \9))
                                  (= % \-)) (rest (name k)))
                     (<= (int \a) (int (first (namespace k))) (int \z))
                     (<= (int \a) (int (first (name k))) (int \z))))]])

(defn- redact-matches
  "Replace named-pattern matches from right to left so offsets stay stable."
  [text id keep-prefix?]
  (reduce (fn [s {:match/keys [start end groups]}]
            (str (subs s 0 start)
                 (when keep-prefix? (first groups))
                 "[REDACTED]"
                 (subs s end)))
          text (reverse (:ok (pattern/scan id text)))))

(defn failure [exception]
  (if (= :driver/cancelled (:error (ex-data exception)))
    {:state :cancelled}
    (let [candidate (:error (ex-data exception))
          ;; Exception data is untrusted: never put an arbitrary keyword on the wire.
          error (if (and (m/validate public-error-keyword candidate)
                         (not (:ok (pattern/match? :hive-agent.redact/sensitive-name (str candidate)))))
                  candidate :driver/execution-failed)
          raw (ex-message exception)
          message (when (string? raw)
                    (reduce (fn [s id]
                              (redact-matches s id (not= id :hive-agent.redact/opaque-token)))
                            raw redaction-patterns))
          ;; Environment values can occur without a label in upstream errors.
          message (reduce (fn [s [k v]]
                            (if (and s (seq v)
                                     (or (>= (count v) 8)
                                         (:ok (pattern/match? :hive-agent.redact/sensitive-name k))))
                              (str/replace s v "[REDACTED]") s))
                          message (System/getenv))
          message (when message (subs message 0 (min 500 (count message))))]
      (cond-> {:state :failed :error error}
        (seq message) (assoc :message message)))))
