(ns hive-agent.swarm.hivemind.conversation-test
  "The ask window: an answer that reaches deliver-response! before the asker
   registered, or after it registered but before it parked, must still reach
   the asker. Transport is a stub publish-fn; no NATS, no event bus."
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.swarm.hivemind.conversation :as conv]))

(use-fixtures :each (fn [f] (conv/clear-pending!) (f) (conv/clear-pending!)))

(defn- inline-responder
  "Stub transport: answers the ask synchronously, INSIDE publish, the way an
   in-process coordinator does."
  [answer]
  (fn [envelope]
    (conv/deliver-response! (:ask-id envelope) answer)))

(deftest a-responder-answering-inside-publish-is-heard
  (testing "ask! registers before publish-fn runs, so a synchronous answer lands"
    (is (= "granted"
           (conv/ask! (inline-responder "granted")
                      {:from "ling-a" :to "coordinator" :question "more turns?"}
                      :timeout-ms 1000)))
    (is (zero? (conv/pending-count)))
    (is (= {:early 0 :settled 0} (conv/window-counts))
        "nothing left behind after the asker read its answer")))

(deftest an-answer-before-registration-is-buffered-and-handed-over
  (let [ask-id "ask-early-1"]
    (is (false? (conv/deliver-response! ask-id "early"))
        "no ask registered yet: buffered, not delivered")
    (is (= 1 (:early (conv/window-counts))))
    (let [ch (conv/register-ask! {:ask-id ask-id :from "a" :to "b" :question "q"})]
      (is (= "early" (async/poll! ch)) "registration hands the buffered answer over")
      (is (zero? (:early (conv/window-counts)))))
    (is (= "early" (conv/await-response! ask-id :timeout-ms 50))
        "an asker parking by ask-id after the handover still gets it")
    (is (= {:early 0 :settled 0} (conv/window-counts)))))

(deftest an-answer-between-registering-and-parking-is-not-lost
  (let [{:keys [ask-id]} (conv/build-ask! {:from "a" :to "b" :question "q"})]
    (is (true? (conv/deliver-response! ask-id "yes")))
    (is (nil? (conv/pending-ask ask-id)) "delivery still clears the pending entry")
    (is (= "yes" (conv/await-response! ask-id :timeout-ms 50))
        "await by ask-id after delivery finds the answer, not :no-such-ask")))

(deftest await-before-registration-reads-the-buffer
  (conv/deliver-response! "ask-early-2" {:ok true})
  (is (= {:ok true} (conv/await-response! "ask-early-2" :timeout-ms 50)))
  (is (= {:no-such-ask true :ask-id "ask-early-2"}
         (conv/await-response! "ask-early-2" :timeout-ms 50))
      "the buffered answer is consumed once"))

(deftest an-expired-early-answer-is-not-handed-over
  (conv/deliver-response! "ask-stale" "old" {:now 1000 :ttl-ms 100})
  (let [ch (conv/register-ask! {:ask-id "ask-stale" :from "a" :to "b"} {:now 5000 :ttl-ms 100})]
    (is (nil? (async/poll! ch)) "past its TTL the early answer is dropped")
    (is (some? (conv/pending-ask "ask-stale")) "the ask is pending as usual")))

(deftest a-duplicate-answer-is-dropped-not-buffered
  (let [{:keys [ask-id response-chan]} (conv/build-ask! {:from "a" :to "b" :question "q"})]
    (is (true? (conv/deliver-response! ask-id "first")))
    (is (false? (conv/deliver-response! ask-id "second")))
    (is (= "first" (async/poll! response-chan)))
    (is (zero? (:early (conv/window-counts))))))

(deftest registration-is-idempotent-per-ask-id
  (let [env {:ask-id "ask-idem" :from "a" :to "b" :question "q"}
        ch1 (conv/register-ask! env)
        ch2 (conv/register-ask! env)]
    (is (identical? ch1 ch2) "a second registration returns the chan already held")
    (conv/deliver-response! "ask-idem" "v")
    (is (identical? ch1 (conv/register-ask! env))
        "after delivery too, so a double-registering boundary cannot orphan the answer")))

(deftest a-timeout-cleans-up
  (testing "ask! with a silent transport"
    (let [published (atom nil)
          result    (conv/ask! (fn [env] (reset! published env))
                               {:from "a" :to "b" :question "q"}
                               :timeout-ms 20)]
      (is (= {:timeout true :ask-id (:ask-id @published)} result))
      (is (zero? (conv/pending-count)))
      (is (= {:early 0 :settled 0} (conv/window-counts)))))
  (testing "await-response! on a registered ask nobody answers"
    (let [{:keys [ask-id]} (conv/build-ask! {:from "a" :to "b" :question "q"})]
      (is (:timeout (conv/await-response! ask-id :timeout-ms 20)))
      (is (nil? (conv/pending-ask ask-id)))))
  (testing "a throwing publish-fn propagates and still cleans up"
    (is (thrown? clojure.lang.ExceptionInfo
                 (conv/ask! (fn [_] (throw (ex-info "transport down" {})))
                            {:from "a" :to "b" :question "q"}
                            :timeout-ms 20)))
    (is (zero? (conv/pending-count)))))

(deftest the-early-buffer-is-bounded
  (testing "capacity: flooding unknown ask-ids keeps only the newest"
    (doseq [i (range 50)]
      (conv/deliver-response! (str "flood-" i) i {:now i :capacity 8}))
    (is (= 8 (:early (conv/window-counts))))
    (is (= "keep" (do (conv/deliver-response! "flood-last" "keep" {:now 100 :capacity 8})
                      (conv/await-response! "flood-last" :timeout-ms 10)))))
  (testing "TTL: an old entry is pruned on the next write"
    (conv/clear-pending!)
    (conv/deliver-response! "old" 1 {:now 0 :ttl-ms 10})
    (conv/deliver-response! "new" 2 {:now 1000 :ttl-ms 10})
    (is (= 1 (:early (conv/window-counts))))))

(deftest prune-window-is-pure
  (let [m {"a" {:at 0} "b" {:at 5} "c" {:at 9}}]
    (is (= #{"b" "c"} (set (keys (conv/prune-window m 10 {:ttl-ms 6 :capacity 10})))))
    (is (= #{"c"} (set (keys (conv/prune-window m 10 {:ttl-ms 100 :capacity 1})))))))

;; ---------------------------------------------------------------------------
;; Claim yield as a question
;; ---------------------------------------------------------------------------

(defn- holder
  "Stub holder ling: answers yield-request asks inline with `decision`."
  [decision]
  (fn [envelope]
    (when (conv/yield-request? envelope)
      (let [resp (conv/yield-response-envelope envelope "holder" decision)]
        (conv/deliver-response! (:ask-id resp) (:answer resp))))))

(deftest ask-yield-round-trip
  (is (= {:decision :yield :eta-ms 0}
         (conv/ask-yield! (holder {:decision :yield :eta-ms 0})
                          {:from "wanter" :to "holder" :resource "src/x.clj"}
                          :timeout-ms 500)))
  (is (= {:decision :hold :eta-ms 60000}
         (conv/ask-yield! (holder {:decision :hold :eta-ms 60000})
                          {:from "wanter" :to "holder" :resource "src/x.clj"
                           :reason "needs the file for a rename"}
                          :timeout-ms 500))))

(deftest ask-yield-silence-is-hold
  (let [r (conv/ask-yield! (fn [_]) {:from "w" :to "h" :resource "r"} :timeout-ms 20)]
    (is (= :hold (:decision r)))
    (is (:timeout r))
    (is (zero? (conv/pending-count)))))

(deftest ask-yield-envelope-carries-the-request
  (let [seen (atom nil)]
    (conv/ask-yield! (fn [env] (reset! seen env))
                     {:from "w" :to "h" :resource "r" :reason "why"} :timeout-ms 10)
    (is (conv/yield-request? @seen))
    (is (= {:kind :claim/yield-request :resource "r" :reason "why"} (:data @seen)))))

(deftest parse-yield-answer-normalizes
  (is (= {:decision :yield :eta-ms 5} (conv/parse-yield-answer {"decision" "yield" "eta-ms" 5})))
  (is (= {:decision :hold} (conv/parse-yield-answer {:decision ":hold"})))
  (is (= {:decision :hold :invalid "sure"} (conv/parse-yield-answer "sure")))
  (is (= {:decision :hold :invalid {:decision :maybe}}
         (conv/parse-yield-answer {:decision :maybe}))))
