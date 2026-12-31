(ns hive-agent.swarm.owned-sessions-lifecycle-test
  "The reaper's place in a host: inert by default (M4), bounded and off the
   finishing thread (M1), persisted and swept at boot (M3). Fake ports and a
   temp file only; no Emacs, no process."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.run-guard :as run-guard]
            [hive-agent.swarm.owned-sessions :as owned]
            [hive-agent.swarm.owned-sessions-effect :as effect]
            [hive-contracts.agent.ports :as agentic]))

(use-fixtures :each
  (fn [f] (owned/reset-all!) (run-guard/reset-all!) (effect/set-ports! effect/inert-ports)
    (try (f) (finally (effect/await-reaps! 8000) (effect/uninstall!)
                      (owned/reset-all!) (run-guard/reset-all!)))))

(def ^:private birth (java.time.Instant/ofEpochMilli 100000))

(defn- marked-jvm [pid port id]
  {:pid pid :exe "/usr/bin/java" :started-at birth
   :argv [(str "-Dhive.owned-session=" id) "clojure.main" "-m" "nrepl.cmdline" "--port" (str port)]})

(defn- spawn! [owner nm port id]
  (owned/record! (owned/spawn-row owner (owned/mark-spawn-args {:name nm :port port} id) nil 100000 id)))

(defn- elapsed-ms [f]
  (let [t0 (System/nanoTime)] (f) (quot (- (System/nanoTime) t0) 1000000)))

(deftest m4-the-installed-ports-start-inert
  (let [p (effect/current-ports)]
    (is (nil? ((:process-table p))) "no process table is read")
    (is (thrown? Exception ((:signal! p) 1 birth :term)) "no signal is sent")
    (is (:error ((:kill-session! p) "s")) "Emacs is not asked"))
  (testing "a reap on the default wiring proves nothing, touches nothing, and says so"
    (spawn! "ling-a" "s1" 7931 "i1")
    (let [report (effect/reap-agent! "ling-a")]
      (is (= ["i1"] (mapv :id (:unproven report))))
      (is (= "process table unreadable" (:reason (owned/row "i1")))))))

(deftest m4-install-refuses-host-ports-under-the-inert-property
  (let [prior (System/getProperty effect/inert-property)]
    (try
      (System/setProperty effect/inert-property "true")
      (is (false? (:installed? (effect/install!))))
      (is (nil? ((:process-table (effect/current-ports)))) "still inert")
      (finally (if prior
                 (System/setProperty effect/inert-property prior)
                 (System/clearProperty effect/inert-property))))))

(deftest m1-a-wedged-emacs-call-is-bounded
  (with-redefs [effect/session-port-timeout-ms 200
                effect/host-exec (fn [] (fn [& _] (Thread/sleep 5000) {:success true}))]
    (let [ports (effect/host-ports)]
      (is (< (elapsed-ms #(is (:error ((:kill-session! ports) "s")))) 1500))
      (is (< (elapsed-ms #(is (:error ((:list-sessions ports))))) 1500)))))

(defn- held-reap-ports [finish-thread entered release signals]
  {:list-sessions (fn []
                    (let [caller (Thread/currentThread)]
                      (deliver entered caller)
                      ;; Let a regression that reaps inline return and fail the
                      ;; ordering assertions instead of wedging the test.
                      (when-not (identical? caller @finish-thread) @release))
                    {:error "Emacs unavailable"})
   :process-table (constantly [(marked-jvm 4242 7931 "i")])
   :signal!       (fn [pid _ sig] (swap! signals conj [pid sig]))
   :sleep!        (fn [_])
   :live-agent?   (constantly false)
   :now-ms        (constantly 100000)})

(deftest m1-finish-and-abort-do-not-wait-for-the-reap
  (doseq [label [:completed :aborted]]
    (testing (name label)
      (owned/reset-all!)
      (let [agent-id (str "ling-" (name label))
            abort? (= :aborted label)
            finish-thread (promise)
            llm-entered (promise)
            llm-release (promise)
            reap-entered (promise)
            reap-release (promise)
            signals (atom [])
            loop (bba/make-bb-agentic-loop
                  {:agent-id agent-id :task "t" :chat-points? false
                   :llm-fn (fn [_ _]
                             (if abort?
                               (do (deliver llm-entered true) @llm-release)
                               (deliver finish-thread (Thread/currentThread)))
                             {:content "done"})
                   :stall-ms 0 :shout-fn (fn [& _]) :reap-fn (fn [_])})]
        (spawn! agent-id "s" 7931 "i")
        (effect/set-ports! (held-reap-ports finish-thread reap-entered reap-release signals))
        (try
          (agentic/start! loop {})
          (when abort?
            @llm-entered
            (deliver finish-thread (Thread/currentThread))
            (is (:aborted? (agentic/abort! loop)) "abort returns while the reap is held"))
          (is (= (if abort? :outcome/aborted :outcome/completed)
                 (:outcome-variant (agentic/collect-response! loop {:timeout-ms Long/MAX_VALUE}))))
          (is (= :reaping (:status (owned/row "i"))) "claimed before result, not yet settled")
          (is (empty? @signals) "no signal before the reap is released")
          (finally
            (deliver reap-release true)
            (deliver llm-release true)
            (is (effect/await-reaps! 8000))))
        (is (and (realized? reap-entered) (realized? finish-thread)
                 (not (identical? @finish-thread @reap-entered)))
            "the Emacs call is on a different thread")
        (is (= [[4242 :term] [4242 :kill]] @signals))
        (is (nil? (owned/row "i")) "the proven process was reaped after release")))))

(deftest m3-the-ledger-survives-a-host-restart-and-the-boot-sweep-reaps-orphans
  (let [file  (io/file (System/getProperty "java.io.tmpdir")
                       (str "owned-sessions-" (System/nanoTime) ".edn"))
        calls (atom [])
        ports {:list-sessions (fn [] {:error "down"})
               :kill-session! (fn [_] {:error "down"})
               :process-table (constantly [(marked-jvm 4242 7931 "dead-1")])
               :signal!       (fn [pid _ sig] (swap! calls conj [pid sig]))
               :sleep!        (fn [_])
               :live-agent?   #{"ling-live"}
               :rss-kb        (constantly nil)
               :now-ms        #(System/currentTimeMillis)}]
    (try
      (testing "first host: every change is written"
        (effect/install! {:ports ports :file (str file) :sweep? false})
        (spawn! "ling-gone" "s-dead" 7931 "dead-1")
        (spawn! "ling-live" "s-live" 7932 "live-1")
        (is (= #{"dead-1" "live-1"} (set (keys (owned/<-edn (slurp file))))))
        (effect/uninstall!))
      (testing "restart: the ledger comes back and the dead owner's session is stopped"
        (owned/reset-all!)
        (let [r (effect/install! {:ports ports :file (str file)})]
          (is (= 2 (:rows r)))
          (is (= 1 (:sweeping r)) "one owner without a live run"))
        (is (effect/await-reaps! 5000))
        (is (= [[4242 :term] [4242 :kill]] @calls))
        (is (nil? (owned/row "dead-1")))
        (is (= :live (:status (owned/row "live-1"))) "a live ling's session is left alone")
        (is (= #{"live-1"} (set (keys (owned/<-edn (slurp file)))))))
      (finally (io/delete-file file true)))))
