(ns hive-agent.llm.request-send-failure-test
  "A request whose body cannot be sent (HttpURLConnection's `Error writing to
   server`) names the body size, and a body over the provider limit is
   classified :permanent, since the same history fails the same way on every
   retry and every resume. Oversized tool results are capped before they
   reach history, and a resume spawn without a task continues the run."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.error-evidence :as ee]
            [hive-agent.llm.request-fsm :as fsm]
            [hive-agent.tools.result-cap :as cap]))

(defn- write-error [] (java.io.IOException. "Error writing to server"))

(deftest a-send-failure-names-the-request-size
  (let [e (fsm/send-failure (write-error) 2048)]
    (is (str/includes? (ex-message e) "Error writing to server"))
    (is (str/includes? (ex-message e) "2048 bytes"))
    (is (= :request-send-failed (:error/type (ex-data e))))
    (is (= 2048 (:request-bytes (ex-data e))))))

(deftest an-oversized-body-is-permanent
  (let [bytes (inc fsm/max-request-bytes)
        e     (fsm/send-failure (write-error) bytes)
        ev    (ee/exception->evidence (ex-info "handler error" {:error e}))]
    (is (str/includes? (ex-message e) "over the 32 MB provider limit"))
    (is (= {:error/type :request-too-large :recovery/rail :permanent} (ee/classify ev)))
    (is (= :permanent (ee/rail->class (:recovery/rail (ee/classify ev)))))))

(deftest the-request-handler-wraps-a-write-failure
  (binding [fsm/*http-post* (fn [_ _] (throw (write-error)))]
    (let [thrown (try (fsm/request-handler {:headers {} :body-map {:messages ["x"]}} {})
                      nil
                      (catch clojure.lang.ExceptionInfo e e))]
      (is (some? thrown))
      (is (pos? (:request-bytes (ex-data thrown)))))
    (testing "a read timeout is not rewrapped"
      (binding [fsm/*http-post* (fn [_ _] (throw (java.net.SocketTimeoutException. "Read timed out")))]
        (is (thrown? java.net.SocketTimeoutException
                     (fsm/request-handler {:headers {} :body-map {}} {})))))))

(deftest tool-results-are-capped-in-history
  (let [msg {:role "tool" :tool_call_id "c" :content (apply str (repeat 50 "x"))}
        out (cap/cap-message msg 10)]
    (is (str/starts-with? (:content out) "xxxxxxxxxx\n\n[TRUNCATED"))
    (is (str/includes? (:content out) "50 characters"))
    (is (= msg (cap/cap-message msg 100)) "a result that fits is untouched")))
