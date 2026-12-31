(ns hive-agent.runtime.rpc-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.data.json :as json]
            [hive-agent.runtime.rpc :as rpc])
  (:import [java.io PipedInputStream PipedOutputStream BufferedReader
            InputStreamReader OutputStreamWriter ByteArrayInputStream]))

(defn fixture []
  (let [stdout (PipedInputStream. 8192)
        server-out (OutputStreamWriter. (PipedOutputStream. stdout))
        server-in (PipedInputStream. 8192)
        stdin (PipedOutputStream. server-in)
        destroyed (atom false)
        process (proxy [Process] []
                  (getInputStream [] stdout)
                  (getOutputStream [] stdin)
                  (getErrorStream [] (ByteArrayInputStream. (byte-array 0)))
                  (waitFor [] 0)
                  (exitValue [] (if @destroyed 0 (throw (IllegalThreadStateException.))))
                  (destroy [] (reset! destroyed true)
                    (try (.close server-out) (catch Exception _))))
        client (rpc/connect-process! process)
        reader (BufferedReader. (InputStreamReader. server-in))]
    {:client client :destroyed destroyed
     :read #(json/read-str (.readLine reader) :key-fn keyword)
     :reply (fn [value] (.write server-out (str (json/write-str value) "\n"))
              (.flush server-out))
     :close #(do (rpc/close! client) (.close reader) (.close stdout) (.close stdin))}))

(deftest timeout-retains-request-and-late-response
  (let [{:keys [client read reply close]} (fixture)]
    (try
      (let [id (:ok (rpc/send-request! client "session/prompt" {:sessionId "owned"}))]
        (is (= id (:id (read))))
        (is (= :rpc/timeout (:error (rpc/await-response client id 0))))
        (is (= :rpc/request-pending (:error (rpc/forget-response! client id))))
        (reply {:jsonrpc "2.0" :id id :result {:stopReason "end_turn"}})
        (is (= {:ok {:stopReason "end_turn"}} (rpc/await-response client id 1000)))
        (is (= {:ok {:stopReason "end_turn"}} (rpc/await-response client id 0)))
        (is (= {:ok nil} (rpc/forget-response! client id)))
        (is (= :rpc/unknown-request (:error (rpc/await-response client id 0)))))
      (finally (close)))))

(deftest reverse-calls-default-to-denial
  (let [{:keys [read reply close]} (fixture)]
    (try
      (reply {:jsonrpc "2.0" :id 7 :method "session/request_permission"
              :params {:options [{:optionId "allow" :kind "allow_always"}]}})
      (is (= {:jsonrpc "2.0" :id 7
              :result {:outcome {:outcome "cancelled"}}} (read)))
      (doseq [method ["fs/read_text_file" "fs/write_text_file" "terminal/create"]]
        (reply {:jsonrpc "2.0" :id 8 :method method :params {:path "/secret"}})
        (let [response (read)]
          (is (= -32601 (get-in response [:error :code])))
          (is (not (.contains (pr-str response) "/secret")))))
      (finally (close)))))

(deftest remote-errors-and-disconnect-are-redacted
  (let [{:keys [client read reply close destroyed]} (fixture)]
    (try
      (let [id (:ok (rpc/send-request! client "authenticate" {:methodId "login"}))]
        (read)
        (reply {:jsonrpc "2.0" :id id
                :error {:code -32000 :message "secret" :data {:token "secret"}}})
        (is (= {:error :rpc/remote-error :code -32000}
               (rpc/await-response client id 1000))))
      (let [id (:ok (rpc/send-request! client "session/prompt" {}))]
        (read)
        (rpc/close! client)
        (is (= {:error :rpc/disconnected :execution :unknown}
               (rpc/await-response client id 0)))
        (is @destroyed)
        (is (= {:error :rpc/disconnected :execution :not-started}
               (rpc/send-request! client "session/prompt" {}))))
      (finally (close)))))

(deftest request-capacity-and-input-bounds
  (let [{:keys [client read close]} (fixture)]
    (try
      (is (= :rpc/invalid-request (:error (rpc/send-request! client "" {}))))
      (is (= :rpc/invalid-request (:error (rpc/send-request! client "x" []))))
      (dotimes [_ rpc/max-pending]
        (is (integer? (:ok (rpc/send-request! client "x" {}))))
        (read))
      (is (= :rpc/capacity (:error (rpc/send-request! client "x" {}))))
      (finally (close)))))
