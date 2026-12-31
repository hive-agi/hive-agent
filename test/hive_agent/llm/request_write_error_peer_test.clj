(ns hive-agent.llm.request-write-error-peer-test
  "`Error writing to server` against a real stub peer: a local socket that
   accepts the connection and closes it without reading the body.
   HttpURLConnection (clj-http.lite, the transport every LLM POST rides)
   then throws a bare java.io.IOException naming neither the target nor the
   cause. request-handler must name the target, the body size and the cause
   chain, and the failure must classify onto a rail: a body under the
   provider limit is a dropped connection (transient, retried), one over it
   is :permanent (the same history fails the same way)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.error-evidence :as ee]
            [hive-agent.llm.request-fsm :as fsm]))

(defn- closing-peer
  "A ServerSocket on an ephemeral port that accepts up to N connections and
   closes each at once, reading nothing. Returns {:port p :close f}."
  [n]
  (let [ss (java.net.ServerSocket. 0)
        f  (future
             (try
               (dotimes [_ n] (.close (.accept ss)))
               (catch java.io.IOException _ nil)))]
    {:port  (.getLocalPort ss)
     :close (fn [] (.close ss) (future-cancel f))}))

(defn- thrown-by [f]
  (try (f) nil (catch Exception e e)))

(deftest a-peer-that-closes-mid-upload-is-named
  (let [{:keys [port close]} (closing-peer 4)
        url (str "http://127.0.0.1:" port "/v1/messages")]
    (try
      (let [body-map {:messages [(apply str (repeat (* 4 1024 1024) "x"))]}
            e (thrown-by #(fsm/request-handler {:headers {} :body-map body-map :url url} {}))
            d (ex-data e)]
        (testing "the raw transport error is the one seen live"
          (is (some #(str/includes? % "Error writing to server") (:cause-chain d))
              (pr-str (:cause-chain d))))
        (testing "the message names target, size and that the peer closed"
          (is (str/includes? (ex-message e) (str "POST http://127.0.0.1:" port "/v1/messages")))
          (is (str/includes? (ex-message e) "request body 4.0 MB"))
          (is (str/includes? (ex-message e) "peer closed the connection")))
        (testing "ex-data carries the facts"
          (is (= :request-send-failed (:error/type d)))
          (is (= (str "http://127.0.0.1:" port "/v1/messages") (:target d)))
          (is (> (:request-bytes d) (* 4 1024 1024))))
        (testing "a body under the limit is retried (transient), not a silent :unknown"
          (let [c (ee/classify (ee/exception->evidence (ex-info "handler error" {:error e})))]
            (is (= {:error/type :request-send-failed :recovery/rail :overloaded} c))
            (is (= :transient (ee/rail->class (:recovery/rail c)))))))
      (finally (close)))))

(deftest the-target-drops-query-strings
  (let [e (fsm/send-failure (java.io.IOException. "Error writing to server") 10
                            "https://api.example.com/v1/messages?key=secret")]
    (is (= "https://api.example.com/v1/messages" (:target (ex-data e))))
    (is (not (str/includes? (ex-message e) "secret")))))

(deftest the-socket-cause-is-surfaced
  (let [root (java.net.SocketException. "Broken pipe")
        e    (fsm/send-failure (java.io.IOException. "Error writing to server" root) 10
                               "https://api.anthropic.com/v1/messages")]
    (is (str/includes? (ex-message e) "cause: java.net.SocketException: Broken pipe"))))

(deftest an-oversized-body-stays-permanent
  (let [e (fsm/send-failure (java.io.IOException. "Error writing to server")
                            (inc fsm/max-request-bytes) "https://api.anthropic.com/v1/messages")]
    (is (= {:error/type :request-too-large :recovery/rail :permanent}
           (ee/classify (ee/exception->evidence e))))))
