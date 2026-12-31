;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.request-fsm-timeout-test
  "Every LLM POST carries connect/read timeouts, so a provider connection that
   stops sending fails instead of freezing the ling (2026-10-04 ChatGPT stalls)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.request-fsm :as fsm])
  (:import [java.net ServerSocket]))

(deftest every-request-carries-the-http-timeouts
  (let [seen (atom nil)]
    (binding [fsm/*http-post*     (fn [_url opts] (reset! seen opts) {:status 200 :body "{}"})
              fsm/*http-timeouts* {:conn-timeout 1111 :socket-timeout 2222}]
      (fsm/request-handler {:headers {} :body-map {:x 1} :stream? true} {})
      (is (= 1111 (:conn-timeout @seen)))
      (is (= 2222 (:socket-timeout @seen)))
      (is (= :stream (:as @seen)) "the stream flag still applies"))))

(deftest the-default-timeouts-are-finite
  (is (pos-int? (:conn-timeout fsm/*http-timeouts*)))
  (is (pos-int? (:socket-timeout fsm/*http-timeouts*))))

(deftest a-silent-server-fails-the-request-instead-of-hanging
  (testing "a server that accepts the connection and never answers"
    (with-open [ss (ServerSocket. 0)]
      (let [release  (promise)
            acceptor (future (try (with-open [_s (.accept ss)] (deref release 10000 nil))
                                  ;; the socket is closed under the acceptor at teardown
                                  (catch Throwable _closed-at-teardown nil)))
            t0       (System/currentTimeMillis)
            outcome  (binding [fsm/*http-timeouts* {:conn-timeout 1000 :socket-timeout 500}]
                       (deref (future
                                (try (fsm/request-handler
                                      {:headers {} :body-map {} :stream? false
                                       :url (str "http://127.0.0.1:" (.getLocalPort ss) "/v1")}
                                      {})
                                     :answered
                                     (catch Throwable e (class e))))
                              5000 :hung))
            elapsed  (- (System/currentTimeMillis) t0)]
        (deliver release :done)
        (future-cancel acceptor)
        (is (not= :hung outcome) "the request must not wait past its read timeout")
        (is (not= :answered outcome))
        (is (< elapsed 4000))))))
