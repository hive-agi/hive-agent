(ns hive-agent.runtime.event-stream
  "Bounded JSONL event transport for native subscription runtimes."
  (:require [clojure.data.json :as json]
            [hive-agent.runtime.rpc :as rpc]
            [hive-dsl.result :as result]
            [hive-agent.runtime.lifetime :as lifetime])
  (:import [java.io BufferedReader InputStreamReader OutputStreamWriter]
           [java.nio.charset StandardCharsets]))

(defprotocol IEventStream
  (send-message! [this message])
  (close! [this]))

(defrecord StdioEvents [process writer closed workers disconnect]
  lifetime/IProcessExit
  (await-exit! [_ timeout-ms]
    (.waitFor ^Process process (long timeout-ms) java.util.concurrent.TimeUnit/MILLISECONDS))
  IEventStream
  (send-message! [_ message]
    (if-not (map? message)
      (result/err :stream/invalid-message)
      (locking writer
        (if @closed
          (result/err :stream/disconnected {:execution :not-started})
          (try
            (rpc/write-frame! writer message)
            (result/ok nil)
            (catch Exception _
              (disconnect :stream/write-failed)
              (result/err :stream/write-failed {:execution :unknown})))))))
  (close! [_]
    (disconnect :stream/closed)
    (doseq [worker @workers] (future-cancel worker))
    (result/ok nil)))

(defn connect-process!
  "Own a process with synchronous event delivery and bounded frame size.
   Callbacks must return promptly. EOF is transport closure, never task success.
   Callback errors terminate the transport without exposing provider payloads."
  [process {:keys [on-event on-disconnect]
            :or {on-event (fn [_]) on-disconnect (fn [_])}}]
  (let [closed (atom false)
        workers (atom [])
        writer (OutputStreamWriter. (.getOutputStream ^Process process) StandardCharsets/UTF_8)
        disconnect (fn [reason]
                     (when (compare-and-set! closed false true)
                       (.destroyForcibly ^Process process)
                       (try (on-disconnect {:reason reason :execution :unknown})
                            (catch Exception _))))
        client (->StdioEvents process writer closed workers disconnect)
        reader (future
                 (try
                   (with-open [r (BufferedReader. (InputStreamReader.
                                                   (.getInputStream ^Process process)
                                                   StandardCharsets/UTF_8))]
                     (loop []
                       (when-let [frame (rpc/read-frame r)]
                         (when (seq frame)
                           (let [event (json/read-str frame :key-fn keyword)]
                             (when-not (map? event)
                               (throw (ex-info "Invalid event frame." {})))
                             (on-event event)))
                         (recur))))
                   (catch Exception _ (disconnect :stream/read-failed))
                   (finally (disconnect :stream/eof))))
        stderr (future
                 (try
                   (with-open [stream (.getErrorStream ^Process process)]
                     (let [buffer (byte-array 8192)]
                       (loop []
                         (when (pos? (.read stream buffer)) (recur)))))
                   (catch Exception _)))]
    (reset! workers [reader stderr])
    client))
