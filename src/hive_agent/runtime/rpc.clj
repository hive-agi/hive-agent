(ns hive-agent.runtime.rpc
  "Bounded JSON-RPC over provider-owned stdio. No shell or credential transport."
  (:require [clojure.data.json :as json]
            [hive-dsl.result :as result]
            [hive-agent.runtime.lifetime :as lifetime]
            [propolis.acp.v1.methods :as methods]
            [propolis.core.errors :as errors]
            [propolis.core.jsonrpc :as jsonrpc])
  (:import [java.io BufferedReader InputStreamReader OutputStreamWriter]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent.atomic AtomicLong]))

(defprotocol IJsonRpc
  (send-request! [this method params] "Return Result<request-id>; never retry on ambiguity.")
  (await-response [this request-id timeout-ms] "Timeout retains the same pending request.")
  (forget-response! [this request-id] "Release a completed response; refuse pending requests.")
  (notify! [this method params])
  (close! [this]))

(def max-frame-chars 1048576)
(def max-pending 64)

(defn read-frame [^BufferedReader reader]
  (let [out (StringBuilder.)]
    (loop []
      (let [c (.read reader)]
        (cond
          (= -1 c) (when (pos? (.length out))
                     (throw (ex-info "Incomplete RPC frame." {})))
          (= 10 c) (.toString out)
          (>= (.length out) max-frame-chars)
          (throw (ex-info "RPC frame too large." {}))
          :else (do (.append out (char c)) (recur)))))))

(defn write-frame! [^OutputStreamWriter writer message]
  (let [frame (json/write-str message)]
    (when (> (count frame) max-frame-chars)
      (throw (ex-info "RPC frame too large." {})))
    (locking writer
      (.write writer frame)
      (.write writer "\n")
      (.flush writer))))

(defn deny-request
  "Default reverse-RPC policy: no filesystem, terminal, or approval authority."
  [{:keys [method]}]
  (if (= method (methods/method-name :session/request-permission))
    {:result {:outcome {:outcome "cancelled"}}}
    {:error (jsonrpc/error-object (errors/code-of :jsonrpc/method-not-found)
                                  "Client capability unavailable.")}))

(defn- disconnect! [closed pending process]
  (when (compare-and-set! closed false true)
    (doseq [[_ reply] @pending]
      (deliver reply (result/err :rpc/disconnected {:execution :unknown})))
    (.destroyForcibly ^Process process)))

(defn- route-frame! [pending writer on-notification on-request frame]
  (let [message (json/read-str frame :key-fn keyword)]
    (when-not (and (map? message)
                   (or (nil? (:jsonrpc message)) (= jsonrpc/version (:jsonrpc message))))
      (throw (ex-info "Invalid RPC frame." {})))
    (cond
      (and (string? (:method message)) (contains? message :id))
      (let [reply (try (on-request (select-keys message [:method :params]))
                       (catch Exception _ {:error (jsonrpc/error-object (errors/code-of :jsonrpc/internal-error)
                                                                         "Client request failed.")}))]
        (write-frame! writer (merge {:jsonrpc jsonrpc/version :id (:id message)} reply)))

      (string? (:method message))
      (on-notification (select-keys message [:method :params]))

      (contains? message :id)
      (when-let [reply (get @pending (:id message))]
        (deliver reply
                 (cond
                   (and (contains? message :result) (not (contains? message :error)))
                   (result/ok (:result message))
                   (contains? message :error)
                   ;; Provider errors can contain credentials or request bodies.
                   (result/err :rpc/remote-error
                               {:code (when (integer? (get-in message [:error :code]))
                                        (get-in message [:error :code]))})
                   :else (result/err :rpc/invalid-response))))
      :else (throw (ex-info "Invalid RPC frame." {})))))

(defrecord StdioRpc [process writer pending counter closed workers]
  lifetime/IProcessExit
  (await-exit! [_ timeout-ms]
    (.waitFor ^Process process (long timeout-ms) java.util.concurrent.TimeUnit/MILLISECONDS))
  IJsonRpc
  (send-request! [_ method params]
    (if-not (and (string? method) (<= 1 (count method) 128) (map? params))
      (result/err :rpc/invalid-request)
      (locking pending
        (cond
          @closed (result/err :rpc/disconnected {:execution :not-started})
          (>= (count @pending) max-pending) (result/err :rpc/capacity)
          :else
          (let [id (.incrementAndGet ^AtomicLong counter)
                reply (promise)]
            (swap! pending assoc id reply)
            (try
              (write-frame! writer (jsonrpc/request id method params))
              (result/ok id)
              (catch Exception _
                (disconnect! closed pending process)
                (result/err :rpc/write-failed {:execution :unknown}))))))))
  (await-response [_ request-id timeout-ms]
    (if-not (and (integer? timeout-ms) (<= 0 timeout-ms 600000))
      (result/err :rpc/invalid-timeout)
      (if-let [reply (get @pending request-id)]
        (deref reply timeout-ms (result/err :rpc/timeout {:request-id request-id}))
        (result/err :rpc/unknown-request))))
  (forget-response! [_ request-id]
    (locking pending
      (if-let [reply (get @pending request-id)]
        (if (realized? reply)
          (do (swap! pending dissoc request-id) (result/ok nil))
          (result/err :rpc/request-pending))
        (result/ok nil))))
  (notify! [_ method params]
    (if-not (and (string? method) (<= 1 (count method) 128) (map? params))
      (result/err :rpc/invalid-request)
      (try
        (if @closed
          (result/err :rpc/disconnected)
          (do (write-frame! writer (jsonrpc/notification method params))
              (result/ok nil)))
        (catch Exception _
          (disconnect! closed pending process)
          (result/err :rpc/write-failed {:execution :unknown})))))
  (close! [_]
    (disconnect! closed pending process)
    (doseq [worker @workers] (future-cancel worker))
    (result/ok nil)))

(defn connect-process!
  "Take ownership of an already-started provider process.
   Callbacks must return promptly. Reverse requests default to denial.
   The caller owns launch policy, environment, workspace and executable selection."
  ([process] (connect-process! process {}))
  ([process {:keys [on-notification on-request on-disconnect]
             :or {on-notification (fn [_]) on-request deny-request on-disconnect (fn [_])}}]
   (let [pending (atom {})
         closed (atom false)
         workers (atom [])
         writer (OutputStreamWriter. (.getOutputStream ^Process process) StandardCharsets/UTF_8)
         client (->StdioRpc process writer pending (AtomicLong.) closed workers)
         reader (future
                  (try
                    (with-open [r (BufferedReader. (InputStreamReader.
                                                    (.getInputStream ^Process process)
                                                    StandardCharsets/UTF_8))]
                      (loop []
                        (when-let [frame (read-frame r)]
                          (when (seq frame)
                            (route-frame! pending writer on-notification on-request frame))
                          (recur))))
                    (catch Exception _)
                    (finally
                      (disconnect! closed pending process)
                      (try (on-disconnect {:execution :unknown}) (catch Exception _)))))
         stderr (future
                  (try
                    (with-open [stream (.getErrorStream ^Process process)]
                      (let [buffer (byte-array 8192)]
                        (loop []
                          (when (pos? (.read stream buffer)) (recur)))))
                    (catch Exception _)))]
     (reset! workers [reader stderr])
     client)))
