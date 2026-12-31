;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.reply-coordinator-test
  "`ss reply to=coordinator:<pid>` reaches a peer coordinator, a Claude Code
   session (often a bg one in tmux), through its tmux pane, never through
   the ling nudge (agent dispatch -> Emacs buffer -> \"no live Claude
   buffer\"). Regression for an earlier bug report. Every
   port is injected; nothing is redefined."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.api :as api]))

(def ^:private session
  {:pid "44667" :session-id "73a04b51-3295-4c2c-9049-82bb58ab7434"
   :name "hive-tmux session management" :cwd "/home/alice/PP/hive"})

(defn- port
  "A reply port: `sessions` {pid session}, `say` (fn [ref text] -> answer)
   or nil for no hive-tmux; records every call."
  [calls sessions say]
  (cond-> {:pending-ask?        #{}
           :coordinator-session (fn [pid] (swap! calls conj [:session pid]) (get sessions pid))
           :respond!            (fn [id m] (swap! calls conj [:respond id m]) {:ok true})
           :nudge!              (fn [id m] (swap! calls conj [:nudge id m])
                                  {:ok false :error "Claude terminal dispatch failed: no live Claude buffer"})}
    say (assoc :tmux-say! (fn [ref text] (swap! calls conj [:say ref text]) (say ref text)))))

(defn- nudged? [calls] (some #(= :nudge (first %)) calls))

(deftest coordinator-pid-reads-only-coordinator-ids
  (is (= "44667" (api/coordinator-pid "coordinator:44667")))
  (is (= "44667" (api/coordinator-pid "  coordinator:44667 ")))
  (is (nil? (api/coordinator-pid "lz-polish")))
  (is (nil? (api/coordinator-pid "coordinator:abc")) "not a pid")
  (is (nil? (api/coordinator-pid "ling:coordinator:1")))
  (is (nil? (api/coordinator-pid nil))))

(deftest reply-route-sends-a-coordinator-id-to-its-own-route
  (is (= :coordinator (api/reply-route #{} (constantly nil) (constantly nil) "coordinator:44667")))
  (is (= :respond (api/reply-route #{"coordinator:1"} (constantly nil) (constantly nil) "coordinator:1"))
      "a pending ask id still wins")
  (is (= :nudge (api/reply-route #{} (constantly nil) (constantly nil) "lz-polish"))
      "a ling keeps the nudge"))

(deftest a-reply-to-a-tmux-coordinator-is-typed-into-its-pane
  (let [calls (atom [])
        r     (api/reply! (port calls {"44667" session}
                                (fn [_ _] {:ok {:job-id "cc-1" :status :queued :kind :say}}))
                          {:to "coordinator:44667" :message "review point: X"})]
    (is (true? (:ok r)))
    (is (= :tmux (:routed r)))
    (is (= "cc-1" (get-in r [:job :job-id])))
    (is (= session (:session r)))
    (is (some #{[:say (:session-id session) "review point: X"]} @calls)
        "the pane is resolved by the session id, as `swarm tmux say` resolves it")
    (is (not (nudged? @calls)) "never the Emacs/vterm nudge")))

(deftest the-session-name-is-tried-when-the-session-id-names-no-pane
  (let [calls (atom [])
        say   (fn [ref _] (if (= ref (:name session))
                            {:ok {:job-id "cc-2"}}
                            {:error :tmux/no-such-pane :pane ref}))
        r     (api/reply! (port calls {"44667" session} say) {:to "coordinator:44667" :message "hi"})]
    (is (true? (:ok r)))
    (is (= "cc-2" (get-in r [:job :job-id])))))

(deftest no-pane-names-the-session-and-send-message
  (let [calls (atom [])
        r     (api/reply! (port calls {"44667" session}
                                (fn [ref _] {:error :tmux/no-such-pane :pane ref}))
                          {:to "coordinator:44667" :message "hi"})]
    (is (false? (:ok r)))
    (is (= :reply/coordinator-unreachable (:error/type r)))
    (is (re-find #"coordinator:44667 is Claude Code session \"hive-tmux session management\"" (:error r)))
    (is (re-find #"SendMessage" (:error r)))
    (is (not (re-find #"no live Claude buffer" (:error r))))
    (is (not (nudged? @calls)))))

(deftest a-busy-pane-job-refusal-is-not-reported-ok
  (let [r (api/reply! (port (atom []) {"44667" session}
                            (fn [_ _] {:ok {:error :already-running}}))
                      {:to "coordinator:44667" :message "hi"})]
    (is (false? (:ok r)))
    (is (re-find #"already-running" (:error r)))
    (is (re-find #"SendMessage" (:error r)))))

(deftest without-hive-tmux-the-error-names-the-working-route
  (let [calls (atom [])
        r     (api/reply! (port calls {"44667" session} nil) {:to "coordinator:44667" :message "hi"})]
    (is (false? (:ok r)))
    (is (re-find #"is Claude Code session" (:error r)))
    (is (re-find #"hive-tmux is not mounted" (:error r)))
    (is (re-find #"SendMessage" (:error r)))
    (is (not (nudged? @calls)))))

(deftest an-unknown-coordinator-pid-says-so-and-names-the-routes
  (let [calls (atom [])
        r     (api/reply! (port calls {} (fn [_ _] {:ok {:job-id "x"}})) {:to "coordinator:9" :message "hi"})]
    (is (false? (:ok r)))
    (is (re-find #"not a ling" (:error r)))
    (is (re-find #"no live Claude Code session was found for pid 9" (:error r)))
    (is (re-find #"SendMessage" (:error r)))
    (is (not-any? #(= :say (first %)) @calls) "nothing typed into an unrelated pane")
    (is (not (nudged? @calls)))))

(deftest claude-session-reads-sessions-json-of-a-live-pid
  (let [home (doto (io/file (System/getProperty "java.io.tmpdir") (str "cc-home-" (random-uuid)))
               (.mkdirs))
        dir  (doto (io/file home "sessions") (.mkdirs))]
    (spit (io/file dir "44667.json")
          (json/write-str {:pid 44667 :sessionId (:session-id session) :name (:name session)
                           :cwd (:cwd session) :kind "bg"}))
    (is (= (assoc session :kind "bg") (api/claude-session (str home) (constantly true) "44667")))
    (testing "a stale file of a dead process is no session"
      (is (nil? (api/claude-session (str home) (constantly false) "44667"))))
    (testing "no file, no session"
      (is (nil? (api/claude-session (str home) (constantly true) "1"))))))

(deftest the-host-port-carries-the-coordinator-route
  (let [p (api/host-reply-port)]
    (is (fn? (:coordinator-session p)))
    (is (contains? p :tmux-say!) "nil off-host, a fn when hive-tmux is mounted")))

;; ---------------------------------------------------------------------------
;; Delivery ack: a queued say job is not a delivered message.
;; Regression for an earlier bug report: ss reply answered
;; {:ok true :routed :tmux :job {:status :queued}}, the job was then skipped
;; as :pending-human-input, and nothing arrived.
;; ---------------------------------------------------------------------------

(defn- clock
  "A fake clock: now-ms reads it, sleep! advances it. No real waiting."
  []
  (let [t (atom 0)]
    {:now-ms #(deref t) :sleep! #(swap! t + %)}))

(defn- job-port
  "A reply port whose say job starts queued and then reads as `outcomes`, one
   per poll (the last repeats), through the stubbed hive-tmux job registry."
  [calls outcomes & {:as extra}]
  (let [polls (atom outcomes)]
    (merge (port calls {"44667" session}
                 (fn [_ _] {:ok {:job-id "cc-b6d4cfa6" :status :queued :kind :say :steps []}}))
           (clock)
           {:ack-wait-ms 5000 :ack-poll-ms 100
            :tmux-job (fn [id]
                        (swap! calls conj [:job id])
                        (let [[j & more] @polls]
                          (when more (reset! polls more))
                          (assoc j :job-id id)))}
           extra)))

(deftest a-say-job-skipped-for-pending-input-is-not-reported-delivered
  (let [calls (atom [])
        r     (api/reply! (job-port calls [{:status :running :steps [{:step :wait-idle}]}
                                           {:status :skipped :reason :pending-human-input
                                            :error {:during :say :input "half-typed"}}])
                          {:to "coordinator:44667" :message "review point: X"})]
    (is (false? (:ok r)) "never ok when nothing was delivered")
    (is (false? (:delivered? r)))
    (is (= :skipped (:delivery r)))
    (is (= :pending-human-input (:reason r)))
    (is (= :reply/coordinator-not-delivered (:error/type r)))
    (is (re-find #"NOT delivered" (:error r)))
    (is (re-find #"prompt line" (:error r)))
    (is (re-find #"SendMessage to \"hive-tmux session management\"" (:error r))
        "names the Claude session to SendMessage")
    (is (= "cc-b6d4cfa6" (get-in r [:job :job-id])))
    (is (some #{[:job "cc-b6d4cfa6"]} @calls) "the job outcome was awaited")))

(deftest a-say-job-skipped-by-the-human-draft-guard-names-the-human-reason
  ;; hive-tmux S3 renamed :pending-human-input
  ;; to :human-typing and added :open-dialog; both are human reasons.
  (testing ":human-typing reads as a draft on the prompt line"
    (let [r (api/reply! (job-port (atom []) [{:status :skipped :reason :human-typing
                                              :error {:during :say :input "half-typed"}}])
                        {:to "coordinator:44667" :message "hi"})]
      (is (false? (:ok r)))
      (is (false? (:delivered? r)))
      (is (= [:skipped :human-typing] [(:delivery r) (:reason r)]))
      (is (re-find #"prompt line" (:error r)))
      (is (re-find #"SendMessage" (:error r)))))
  (testing ":open-dialog reads as a dialog, never as a draft"
    (let [r (api/reply! (job-port (atom []) [{:status :skipped :reason :open-dialog
                                              :error {:during :say :status :waiting}}])
                        {:to "coordinator:44667" :message "hi"})]
      (is (false? (:ok r)))
      (is (= [:skipped :open-dialog] [(:delivery r) (:reason r)]))
      (is (re-find #"dialog is open" (:error r)))
      (is (re-find #"tmux answer" (:error r)))
      (is (not (re-find #"prompt line" (:error r))))
      (is (re-find #"SendMessage" (:error r)))))
  (testing "the note is nil for a reason that is not a human's"
    (is (nil? (api/human-reason-note :busy)))
    (is (nil? (api/human-reason-note nil)))
    (is (= (api/human-reason-note :human-typing) (api/human-reason-note :pending-human-input)))))

(deftest a-say-job-that-ran-is-reported-sent
  (let [r (api/reply! (job-port (atom []) [{:status :running}
                                           {:status :done :delivered true :started? true}])
                      {:to "coordinator:44667" :message "hi"})]
    (is (true? (:ok r)))
    (is (true? (:delivered? r)))
    (is (= :sent (:delivery r)))
    (is (nil? (:error r)))))

(deftest a-say-job-skipped-busy-or-failed-is-not-ok
  (doseq [[job delivery reason] [[{:status :skipped :reason :busy} :skipped :busy]
                                 [{:status :failed :reason :timeout} :failed :timeout]]]
    (let [r (api/reply! (job-port (atom []) [job]) {:to "coordinator:44667" :message "hi"})]
      (is (false? (:ok r)))
      (is (false? (:delivered? r)))
      (is (= delivery (:delivery r)))
      (is (= reason (:reason r)))
      (is (re-find #"SendMessage" (:error r))))))

(deftest a-say-job-still-waiting-after-the-bound-is-queued-not-delivered
  (let [calls (atom [])
        r     (api/reply! (job-port calls [{:status :running :steps [{:step :wait-idle}]}])
                          {:to "coordinator:44667" :message "hi"})]
    (is (false? (:delivered? r)) "queued is never claimed as delivered")
    (is (= :queued (:delivery r)))
    (is (= :busy (:reason r)) "waiting for a working pane to go idle")
    (is (re-find #"NOT delivered yet" (:note r)))
    (is (re-find #"swarm tmux job job_id=cc-b6d4cfa6" (:note r)))
    (is (re-find #"SendMessage" (:note r)))
    (testing "the wait is bounded: 5000 ms at 100 ms a poll"
      (is (<= (count (filter #(= :job (first %)) @calls)) 50)))))

(deftest without-a-job-reader-a-queued-job-is-not-claimed-delivered
  (let [r (api/reply! (port (atom []) {"44667" session}
                            (fn [_ _] {:ok {:job-id "cc-1" :status :queued}}))
                      {:to "coordinator:44667" :message "hi"})]
    (is (= :queued (:delivery r)))
    (is (false? (:delivered? r)))))

(deftest a-pane-already-running-a-job-is-skipped-busy
  (let [r (api/reply! (port (atom []) {"44667" session}
                            (fn [_ _] {:ok {:error :already-running}}))
                      {:to "coordinator:44667" :message "hi"})]
    (is (false? (:ok r)))
    (is (false? (:delivered? r)))
    (is (= :skipped (:delivery r)))
    (is (= :busy (:reason r)))))

(deftest job-delivery-reads-each-status
  (is (= {:delivery :sent} (api/job-delivery {:status :done})))
  (is (= {:delivery :skipped :reason :pending-human-input}
         (api/job-delivery {:status :skipped :reason :pending-human-input})))
  (is (= {:delivery :failed :reason :threw} (api/job-delivery {:status :failed :reason :threw})))
  (is (= {:delivery :queued} (api/job-delivery {:status :queued :steps []})))
  (is (= {:delivery :queued :reason :busy}
         (api/job-delivery {:status :running :steps [{:step :wait-idle}]}))))

(deftest the-host-port-reads-hive-tmux-jobs
  (is (contains? (api/host-reply-port) :tmux-job) "nil off-host, a fn when hive-tmux is mounted"))

;; ---------------------------------------------------------------------------
;; Session-id coordinators. Regression for an earlier bug report:
;; `ss reply to=coordinator:72216f39` (a session-id prefix, not a pid) fell
;; through to the ling nudge and answered {:routed :nudge :ok true} while
;; nothing landed; for another coordinator it answered "neither a pending ask
;; ... nor a known agent" although its pane was live.
;; ---------------------------------------------------------------------------

(def ^:private sid-session
  {:pid "1140516" :session-id "72216f39-6434-42dd-9047-3ecf890ef793"
   :name "caveman catchup workflow" :cwd "/home/alice/PP/hive" :kind "bg"})

(deftest coordinator-token-reads-pid-and-session-prefix-ids
  (is (= {:token "44667" :kind :pid} (api/coordinator-token "coordinator:44667")))
  (is (= {:token "72216f39" :kind :session-prefix} (api/coordinator-token "coordinator:72216f39")))
  (is (= {:token "72216f39" :kind :session-prefix} (api/coordinator-token " coordinator:72216f39-hive ")))
  (is (= :unknown (:kind (api/coordinator-token "coordinator:abc"))))
  (is (nil? (api/coordinator-token "coordinator")))
  (is (nil? (api/coordinator-token "lz-polish")))
  (is (nil? (api/coordinator-token "ling:coordinator:1")))
  (is (nil? (api/coordinator-token nil))))

(deftest a-session-id-coordinator-is-never-nudged
  (is (= :coordinator (api/reply-route #{} (constantly nil) (constantly nil) "coordinator:72216f39")))
  (let [calls (atom [])
        r     (api/reply! (port calls {"72216f39" sid-session}
                                (fn [_ _] {:ok {:job-id "cc-7a1b2c3d" :status :queued :kind :say}}))
                          {:to "coordinator:72216f39" :message "land #321"})]
    (is (not (nudged? @calls)) "the ling nudge that answered ok while nothing landed")
    (is (some #{[:session "72216f39"]} @calls) "the session is resolved by its prefix")
    (is (some #{[:say (:session-id sid-session) "land #321"]} @calls))
    (is (= :tmux (:routed r)))
    (is (= "cc-7a1b2c3d" (:job-id r)) "the say job id is returned at top level")))

(deftest an-unresolvable-session-id-coordinator-fails-loudly
  (let [calls (atom [])
        r     (api/reply! (port calls {} (fn [_ _] {:ok {:job-id "x"}}))
                          {:to "coordinator:70c30521" :message "hi"})]
    (is (false? (:ok r)))
    (is (= :no-session (:reason r)))
    (is (= :reply/coordinator-unreachable (:error/type r)))
    (is (re-find #"session id 70c30521" (:error r)))
    (is (re-find #"Nothing was sent" (:error r)))
    (is (not-any? #(= :say (first %)) @calls))
    (is (not (nudged? @calls)))))

(deftest every-coordinator-failure-names-a-reason
  (doseq [[desc say expected] [["no pane"        (fn [ref _] {:error :tmux/no-such-pane :pane ref}) :no-pane]
                               ["busy pane"      (fn [_ _] {:ok {:error :already-running}})         :busy]
                               ["no job id"      (fn [_ _] {:ok {:status :queued}})                 :no-job-id]
                               ["hive-tmux gone" nil                                                :hive-tmux-absent]]]
    (testing desc
      (let [r (api/reply! (port (atom []) {"44667" session} say) {:to "coordinator:44667" :message "hi"})]
        (is (false? (:ok r)))
        (is (false? (:delivered? r)))
        (is (= expected (:reason r)))
        (is (string? (:error r)))))))

(deftest a-say-answer-without-a-job-id-is-never-ok
  (let [r (api/reply! (port (atom []) {"44667" session} (fn [_ _] {:ok {:status :queued}}))
                      {:to "coordinator:44667" :message "hi"})]
    (is (false? (:ok r)))
    (is (= :reply/coordinator-not-delivered (:error/type r)))
    (is (re-find #"without a job id" (:error r)))))

(deftest a-sent-or-queued-reply-carries-the-job-id
  (let [r (api/reply! (job-port (atom []) [{:status :done}]) {:to "coordinator:44667" :message "hi"})]
    (is (true? (:ok r)))
    (is (= "cc-b6d4cfa6" (:job-id r))))
  (let [r (api/reply! (job-port (atom []) [{:status :running :steps [{:step :wait-idle}]}])
                      {:to "coordinator:44667" :message "hi"})]
    (is (= :queued (:delivery r)))
    (is (= "cc-b6d4cfa6" (:job-id r)))))

(deftest claude-session-resolves-a-unique-session-id-prefix
  (let [home (doto (io/file (System/getProperty "java.io.tmpdir") (str "cc-home-" (random-uuid)))
               (.mkdirs))
        dir  (doto (io/file home "sessions") (.mkdirs))
        put! (fn [pid sid] (spit (io/file dir (str pid ".json"))
                                 (json/write-str {:pid pid :sessionId sid :name (str "s" pid) :cwd "/x"})))]
    (put! 1140516 "72216f39-6434-42dd-9047-3ecf890ef793")
    (put! 1099622 "70c30521-0ef2-4561-825b-fc6ebe9017ef")
    (spit (io/file dir "1099622.abc.key") "not a session")
    (is (= "1140516" (:pid (api/claude-session (str home) (constantly true) "72216f39"))))
    (is (= "72216f39-6434-42dd-9047-3ecf890ef793"
           (:session-id (api/claude-session (str home) (constantly true) "72216f39"))))
    (testing "a dead process is no session"
      (is (nil? (api/claude-session (str home) (constantly false) "72216f39"))))
    (testing "an unknown prefix is no session"
      (is (nil? (api/claude-session (str home) (constantly true) "deadbeef"))))
    (testing "an ambiguous prefix picks nothing"
      (put! 2 "72216f39-0000-0000-0000-000000000000")
      (is (nil? (api/claude-session (str home) (constantly true) "72216f39"))))
    (testing "a pid token still reads its own file"
      (is (= "1099622" (:pid (api/claude-session (str home) (constantly true) "1099622")))))))
