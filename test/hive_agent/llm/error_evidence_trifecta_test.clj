;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.error-evidence-trifecta-test
  "Trifecta (golden + property + mutation) for the provider-failure
   classifier, hive-agent.llm.error-evidence/classify.

   Live 2026-10-03 18:24: two Anthropic lings died on
   {:error/type :unknown :recovery/rail :permanent :message \"handler error\"}.
   hive.events.fsm rewraps any exception a state handler throws as
   (ex-info \"handler error\" {:error ex}); the real cause sat in ex-data, the
   classifier saw only the words, and :unknown rode the :permanent rail, so
   llm_retries never applied.

   The contract pinned here: evidence decides the rail (provider error.type,
   HTTP status, exception class, words), every verdict is a known rail, and a
   failure with no evidence is never :permanent."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.llm.error-evidence :as ee]))

;; =============================================================================
;; Evidence as the provider produces it
;; =============================================================================

(defn- ev
  "The evidence a thrown failure `e` carries."
  [e]
  (ee/exception->evidence e))

(defn- fsm-wrapped
  "`cause` as hive.events.fsm rethrows it from a state handler."
  [cause]
  (ex-info "handler error" {:current-state-id :hive.events.fsm/start :data {} :error cause}))

(def ^:private sse-overloaded
  "opencode #39340: an Anthropic SSE error event mid-stream, no HTTP status."
  "{\"type\":\"error\",\"error\":{\"type\":\"overloaded_error\",\"message\":\"Overloaded\"}}")

(def ^:private incident-map
  "The literal error map both lings shouted."
  {:error/type :unknown :error-class :unknown :reason :llm/call-failed
   :recovery/exhausted nil :recovery/rail :permanent :provider :anthropic
   :message "handler error" :model "claude-opus-5-5"})

(defn- http-error [status body]
  (ex-info (str "Anthropic API error: " status) {:status status :body body}))

;; =============================================================================
;; Trifecta
;; =============================================================================

(def ^:private original-classify
  "The real classifier, captured before any mutant replaces the var."
  ee/classify)

(defn- verdict [e] (select-keys (ee/classify e) [:error/type :recovery/rail]))

(defn- known-verdict?
  "Every verdict names a known rail and a keyword :error/type."
  [v]
  (and (contains? ee/rails (:recovery/rail v))
       (keyword? (:error/type v))))

(defn- unknown->permanent
  "Pre-fix: a failure nobody recognised rode the :permanent rail."
  [e]
  (let [v (original-classify e)]
    (if (= :unknown (:error/type v)) (assoc v :recovery/rail :permanent) v)))

(defn- ignores-error-type
  "A classifier blind to the provider's error.type."
  [e]
  (with-redefs [ee/provider-error-type (constantly nil)]
    (original-classify (dissoc e :provider-error-type))))

(defn- five-xx->permanent
  "A classifier that gives up on server errors."
  [e]
  (let [s (:status e)]
    (if (and (integer? s) (<= 500 s 599))
      {:error/type :api-error :recovery/rail :permanent}
      (original-classify e))))

(def gen-evidence
  "Evidence maps: any subset of status, provider type, words, classes."
  (gen/fmap #(into {} (remove (comp nil? val)) %)
            (gen/hash-map
             :status              (gen/one-of [(gen/return nil) (gen/choose 100 599)])
             :provider-error-type (gen/elements (into [nil "bogus_error"] (keys ee/provider-error-types)))
             :message             (gen/one-of [(gen/return nil) gen/string-alphanumeric
                                               (gen/elements ["handler error" "Read timed out"
                                                              "Connection reset" "Overloaded"])])
             :exception-classes   (gen/one-of [(gen/return nil)
                                               (gen/vector (gen/elements ["clojure.lang.ExceptionInfo"
                                                                          "java.net.SocketTimeoutException"
                                                                          "java.lang.RuntimeException"])
                                                           0 3)]))))

(deftest explicit-rate-limit-survives-wrapping
  (let [ex (ex-info "handler error" {:error (ex-info "connection lost"
                                                    {:error/type :rate-limited
                                                     :retry-after-ms 125040000
                                                     :status 429})})
        evidence (ee/exception->evidence ex)]
    (is (= 125040000 (:retry-after-ms evidence)))
    (is (= {:error/type :rate-limited :recovery/rail :rate-limited}
           (ee/classify evidence)))))

(deftrifecta provider-failure-classifier
  hive-agent.llm.error-evidence/classify
  {:golden-path "test/golden/llm/error-classify.edn"
   :cases       {:sse-overloaded-event   (ev (ex-info sse-overloaded {}))
                 :incident-map           incident-map
                 :incident-fsm-wrapped   (ev (fsm-wrapped (java.net.SocketTimeoutException. "Read timed out")))
                 :bare-handler-error     (ev (Exception. "handler error"))
                 :status-401             (ev (http-error 401 "{\"type\":\"error\",\"error\":{\"type\":\"authentication_error\"}}"))
                 :status-400             (ev (http-error 400 "{\"type\":\"error\",\"error\":{\"type\":\"invalid_request_error\"}}"))
                 :status-429             (ev (http-error 429 ""))
                 :status-529             (ev (http-error 529 ""))
                 :status-500-overloaded  (ev (http-error 500 sse-overloaded))
                 :status-502-bare        (ev (http-error 502 "<html>bad gateway</html>"))
                 :api-error-no-status    {:body "{\"type\":\"error\",\"error\":{\"type\":\"api_error\"}}"}
                 :socket-timeout         (ev (java.net.SocketTimeoutException. "Read timed out"))
                 :connection-reset       (ev (java.net.SocketException. "Connection reset"))
                 :permission-error       {:status 403 :provider-error-type "permission_error"}
                 :context-overflow       {:status 400 :body "prompt is too long: 210000 tokens"}}
   :xf          #(select-keys % [:error/type :recovery/rail])
   :gen         gen-evidence
   :pred        known-verdict?
   :num-tests   300
   :mutations   [["unknown -> :permanent (pre-fix)" unknown->permanent]
                 ["ignores error.type"              ignores-error-type]
                 ["5xx -> :permanent"               five-xx->permanent]]})

;; =============================================================================
;; Properties over inputs
;; =============================================================================

(defspec evidence-free-failures-are-never-permanent 300
  (prop/for-all [msg gen/string-alphanumeric]
    (let [v (verdict {:message msg :exception-classes ["clojure.lang.ExceptionInfo"]})]
      (and (known-verdict? v)
           (not= :permanent (:recovery/rail v))
           (= :transient (ee/rail->class (:recovery/rail v)))))))

(defspec the-fsm-wrapper-hides-nothing 100
  (prop/for-all [status (gen/elements [429 500 502 503 529 401 400])]
    (= (verdict (ev (http-error status "")))
       (verdict (ev (fsm-wrapped (http-error status "")))))))

(deftest live-incident-regressions
  (testing "the literal incident rides a transient rail now"
    (is (= {:error/type :unknown :recovery/rail :unknown} (verdict incident-map)))
    (is (= :transient (ee/rail->class :unknown))))
  (testing "the fsm wrapper's cause is read through ex-data :error"
    (let [e (ev (fsm-wrapped (java.net.SocketTimeoutException. "Read timed out")))]
      (is (some #{"java.net.SocketTimeoutException"} (:exception-classes e)))
      (is (= ":hive.events.fsm/start" (:fsm-state e)))
      (is (= :timeout (:error/type (ee/classify e))))))
  (testing "the SSE overloaded event keeps its type without a status"
    (is (= "overloaded_error" (:provider-error-type (ev (ex-info sse-overloaded {})))))))
