;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.chatgpt-stream-idle-test
  "The ChatGPT stream fold must always terminate, and must never hand back a
   truncated reply as if it were a complete one.

   an earlier bug report, observed 2026-11-17 ~14:05Z: lings on the
   chatgpt provider (gpt-6.1-sol) stopped completing turns. ip02-obituary-r4-review
   sat 304 s after turn 67 with no turn and no error; a resume of the same run
   completed zero turns in 300 s. kimi and venice lings were fine in the same
   window, so the fault is in this provider's stream path, not in the loop.

   Three ways the fold could fail to end, each reproduced here against a stub
   transport (no socket, no network, no LLM):

     1. a body that keeps delivering bytes but no parseable event -- the shape a
        proxy or an idle Codex backend produces as SSE comments (`: ping`). The
        socket read timeout never fires, because reads keep succeeding, so the
        fold needs a deadline of its own.
     2. a body that ends without a terminal event -- EOF is not completion.
     3. a body that dies mid-flight -- an IOException was swallowed, and the
        partial text was returned as the assistant's whole answer.

   The deadline knob (`*stream-deadlines*`) is reached through `resolve` on
   purpose: an incumbent that has no such knob runs these tests with the
   production default, so case 1 fails by hanging out its own ceiling rather
   than by refusing to compile."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.chatgpt :as chatgpt]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.request-fsm :as request-fsm])
  (:import [java.io ByteArrayInputStream IOException InputStream]))

(def ^:private params
  {:model "gpt-6-sol" :messages [{:role "user" :content "q"}]})

(def ^:private stub-provider
  "The provider under test, over a stub credential: the suite never reads or
   refreshes the operator's ~/.codex/auth.json. Built by assoc rather than
   through make-provider's opts arity, so the same value runs on an incumbent
   that predates the seam."
  (assoc (chatgpt/make-provider)
         :access-fn (constantly {:token "test-token" :account-id "test-account"})
         :on-401 (fn [] nil)))

(def ^:private deadline-var-sym
  'hive-agent.llm.chatgpt/*stream-deadlines*)

;;; --------------------------------------------------------------- scaffolding

(defn- with-deadlines
  "Run F with the fold's deadlines bound to DEADLINES.

   An incumbent that declares no `*stream-deadlines*` runs F unchanged: that is
   the falsification, not an accident. `push-thread-bindings` is used instead of
   a `binding` form so the absence of the var is a value to branch on rather
   than a compile error."
  [deadlines f]
  (if-let [v (resolve deadline-var-sym)]
    (do (push-thread-bindings {v deadlines})
        (try (f) (finally (pop-thread-bindings))))
    (f)))

(defn- with-body
  "Run F with the transport answering every POST with STATUS over BODY."
  [status body f]
  (binding [request-fsm/*http-post* (fn [_url _opts]
                                      {:status status :headers {} :body body})
            ;; Generous, so a failure can never be credited to the socket
            ;; timeout: these tests are about the fold, not the read.
            request-fsm/*http-timeouts* {:conn-timeout 5000 :socket-timeout 60000}]
    (f)))

(defn- outcome
  "Run F, answering [:ok v] or [:threw t]; :hung when it outlives MS.

   A hanging turn must fail an expectation, never wedge the suite."
  [ms f]
  (let [fut (future (try [:ok (f)] (catch Throwable e [:threw e])))
        r   (deref fut ms :hung)]
    (when (= :hung r) (future-cancel fut))
    r))

(defn- turned
  "Run one whole chat-completion against BODY at STATUS, under DEADLINES and a
   ceiling of CEILING-MS. :hung when the turn outlives the ceiling."
  [deadlines ceiling-ms status body]
  (with-deadlines
    deadlines
    (fn []
      (with-body status body
        (fn []
          (outcome ceiling-ms
                   (fn []
                     (proto/chat-completion stub-provider params))))))))

(defn- threw-transient?
  "True when R is a thrown failure that declares itself retryable. Total: a
   :hung or a success is simply not a transient failure."
  [r]
  (and (vector? r)
       (= :threw (first r))
       (true? (:transient? (ex-data (second r))))))

(defn- sse [& events]
  (ByteArrayInputStream.
   (.getBytes (apply str (map (fn [e] (str "data: " e "\n\n")) events)) "UTF-8")))

(defn- keepalive-stream
  "An SSE body that delivers comment lines forever and never a parseable event:
   reads keep succeeding, so no read timeout can fire."
  []
  (let [line (.getBytes ": ping\n" "UTF-8")
        n    (alength line)
        i    (atom 0)]
    (proxy [InputStream] []
      (read
        ([]
         (let [b (aget line (mod @i n))]
           (swap! i inc)
           (Thread/sleep 2)
           (bit-and (int b) 0xff)))
        ([buf off len]
         (let [k (min len 4)]
           (dotimes [j k]
             (aset-byte buf (+ off j) (aget line (mod @i n)))
             (swap! i inc))
           (Thread/sleep 2)
           k))))))

(defn- reset-mid-body
  "An SSE body that yields one delta and then fails the read, the way a dropped
   connection does."
  []
  (let [src   (ByteArrayInputStream.
               (.getBytes
                (str "data: {\"type\":\"response.output_text.delta\",\"delta\":\"PART\"}\n\n")
                "UTF-8"))
        armed (atom true)]
    (proxy [InputStream] []
      (read
        ([]
         (let [b (.read src)]
           (if (neg? b)
             (if (compare-and-set! armed true false)
               (throw (IOException. "Connection reset by peer"))
               -1)
             b)))
        ([buf off len]
         (let [k (.read src buf off len)]
           (if (neg? k)
             (if (compare-and-set! armed true false)
               (throw (IOException. "Connection reset by peer"))
               -1)
             k)))))))

(defn- complete-stream []
  (sse "{\"type\":\"response.output_text.delta\",\"delta\":\"PROBE\"}"
       "{\"type\":\"response.completed\",\"response\":{\"output\":[]}}"))

;;; ------------------------------------------------------------------- the bug

(deftest a-live-but-eventless-stream-ends-at-the-idle-deadline
  (testing "SSE comments keep the socket warm; the fold must still give up"
    (let [t0 (System/currentTimeMillis)
          r  (turned {:idle-ms 400 :max-ms 30000} 6000 200 (keepalive-stream))
          wall (- (System/currentTimeMillis) t0)]
      (is (not= :hung r)
          (str "a stream that only sends keepalives must not hang the turn;"
               " still running after " wall " ms"))
      (is (threw-transient? r)
          (str "a turn that got no event is a failed, retryable turn: "
               (pr-str r))))))

(deftest eof-without-a-terminal-event-is-not-a-complete-answer
  (let [r (turned {:idle-ms 5000 :max-ms 30000} 6000 200
                  (sse "{\"type\":\"response.output_text.delta\",\"delta\":\"PART\"}"))]
    (is (threw-transient? r)
        (str "EOF mid-stream must fail the turn, not return the partial text: "
             (pr-str r)))))

(deftest a-body-that-dies-mid-flight-fails-the-turn
  (let [r (turned {:idle-ms 5000 :max-ms 30000} 6000 200 (reset-mid-body))]
    (is (threw-transient? r)
        (str "a swallowed IOException returned a truncated reply as the whole answer: "
             (pr-str r)))))

;;; ------------------------------------------- the fix must not overshoot

(deftest a-complete-stream-still-completes
  (let [r (turned {:idle-ms 5000 :max-ms 30000} 6000 200 (complete-stream))]
    (is (= :ok (first r)) (str "a well-formed stream must not be cut: " (pr-str r)))
    (when (= :ok (first r))
      (is (= "PROBE" (:content (second r))))
      (is (nil? (:error (second r)))))))
