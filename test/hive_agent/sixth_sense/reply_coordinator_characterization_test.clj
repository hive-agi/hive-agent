;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.reply-coordinator-characterization-test
  "Characterization of `api/coordinator-reply`: every branch pinned as the
   WHOLE answer map, so a restructuring that changes one key, one route or
   one character of an error text fails here. Every port is injected;
   nothing is redefined."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.api :as api]))

(def ^:private sid "73a04b51-3295-4c2c-9049-82bb58ab7434")

(def ^:private session
  {:pid "44667" :session-id sid :name "hive-tmux session management" :cwd "/home/alice/PP/hive"})

(def ^:private to "coordinator:44667")

(def ^:private label
  (str "coordinator:44667 is Claude Code session \"hive-tmux session management\" (session id " sid ")"))

(def ^:private hint "Use SendMessage to \"hive-tmux session management\".")

(defn- clock []
  (let [t (atom 0)]
    {:now-ms #(deref t) :sleep! #(swap! t + %) :ack-wait-ms 300 :ack-poll-ms 100}))

(defn- port
  "A coordinator port over `sessions` {token session}; `say` (fn [ref text])
   or nil for no hive-tmux; `job` (fn [job-id]) or nil for no job reader.
   Records every call in `calls`."
  [calls sessions say job]
  (cond-> (merge (clock)
                 {:coordinator-session (fn [token] (swap! calls conj [:session token]) (get sessions token))})
    say (assoc :tmux-say! (fn [ref text] (swap! calls conj [:say ref text]) (say ref text)))
    job (assoc :tmux-job (fn [id] (swap! calls conj [:job id]) (job id)))))

(def ^:private unreachable
  {:ok false :delivered? false :routed :coordinator :error/type :reply/coordinator-unreachable})

(defn- no-session-error [to what suffix]
  (str to " is a coordinator (a Claude Code session, " what "), not a ling, so it has no "
       "Emacs/vterm buffer to nudge; and no live Claude Code session was found for "
       what suffix ". Nothing was sent. Reach it with SendMessage, or `swarm tmux panes` "
       "to find its pane and `swarm tmux say pane=<pane> text=...`."))

(def ^:private prefix-suffix " (no single live sessions/<pid>.json whose sessionId starts with it)")

(deftest no-session-branches
  (testing "a pid token with no session file"
    (let [calls (atom [])]
      (is (= (assoc unreachable :to "coordinator:9" :reason :no-session
                    :error (no-session-error "coordinator:9" "pid 9" " (no sessions/9.json)"))
             (api/coordinator-reply (port calls {} (fn [_ _] {:ok {:job-id "x"}}) nil)
                                    "coordinator:9" "hi")))
      (is (= [[:session "9"]] @calls) "nothing is typed anywhere")))
  (testing "a session-id prefix token with no live session"
    (is (= (assoc unreachable :to "coordinator:70c30521" :reason :no-session
                  :error (no-session-error "coordinator:70c30521" "session id 70c30521*" prefix-suffix))
           (api/coordinator-reply (port (atom []) {} (fn [_ _] {:ok {:job-id "x"}}) nil)
                                  "coordinator:70c30521" "hi"))))
  (testing "a token of unknown kind reads as a session id"
    (is (= (assoc unreachable :to "coordinator:abc" :reason :no-session
                  :error (no-session-error "coordinator:abc" "session id abc*" prefix-suffix))
           (api/coordinator-reply (port (atom []) {} (fn [_ _] {:ok {:job-id "x"}}) nil)
                                  "coordinator:abc" "hi"))))
  (testing "an id that is no coordinator id resolves no token and asks for no session"
    (let [calls (atom [])]
      (is (= (assoc unreachable :to "lz-polish" :reason :no-session
                    :error (no-session-error "lz-polish" "session id *" prefix-suffix))
             (api/coordinator-reply (port calls {} (fn [_ _] {:ok {:job-id "x"}}) nil)
                                    "lz-polish" "hi")))
      (is (= [] @calls))))
  (testing "a port without :coordinator-session finds no session"
    (is (= (assoc unreachable :to to :reason :no-session
                  :error (no-session-error to "pid 44667" " (no sessions/44667.json)"))
           (api/coordinator-reply (dissoc (port (atom []) {} (fn [_ _] {:ok {:job-id "x"}}) nil)
                                          :coordinator-session)
                                  to "hi")))))

(deftest a-token-of-unknown-kind-still-resolves-its-session
  (let [calls (atom [])
        r     (api/coordinator-reply (port calls {"abc" session} nil nil) "coordinator:abc" "hi")]
    (is (= :hive-tmux-absent (:reason r)))
    (is (= [[:session "abc"]] @calls))))

(deftest hive-tmux-absent-branch
  (testing "the label and hint name the session by its name"
    (is (= (assoc unreachable :to to :session session :reason :hive-tmux-absent
                  :error (str label "; ss reply reaches a coordinator through its tmux pane, but "
                              "hive-tmux is not mounted. Nothing was sent. " hint))
           (api/coordinator-reply (port (atom []) {"44667" session} nil nil) to "hi"))))
  (testing "a session with no name is named by its session id"
    (let [s (dissoc session :name)]
      (is (= (assoc unreachable :to to :session s :reason :hive-tmux-absent
                    :error (str "coordinator:44667 is Claude Code session \"" sid "\" (session id " sid ")"
                                "; ss reply reaches a coordinator through its tmux pane, but "
                                "hive-tmux is not mounted. Nothing was sent. "
                                "Use SendMessage to \"" sid "\"."))
             (api/coordinator-reply (port (atom []) {"44667" s} nil nil) to "hi")))))
  (testing "a session with no session id has no session id clause"
    (let [s (dissoc session :session-id)]
      (is (= (assoc unreachable :to to :session s :reason :hive-tmux-absent
                    :error (str "coordinator:44667 is Claude Code session \"hive-tmux session management\""
                                "; ss reply reaches a coordinator through its tmux pane, but "
                                "hive-tmux is not mounted. Nothing was sent. " hint))
             (api/coordinator-reply (port (atom []) {"44667" s} nil nil) to "hi"))))))

(deftest pane-refs-are-tried-session-id-then-name-and-stop-at-the-first-start
  (testing "the session id took it: the name is never tried"
    (let [calls (atom [])]
      (api/coordinator-reply (port calls {"44667" session} (fn [_ _] {:ok {:job-id "cc-1" :status :queued}}) nil)
                             to "hi")
      (is (= [[:session "44667"] [:say sid "hi"]] @calls))))
  (testing "the session id failed: the name is tried next"
    (let [calls (atom [])]
      (api/coordinator-reply (port calls {"44667" session}
                                   (fn [ref _] (if (= ref sid) {:error :tmux/no-such-pane} {:ok {:job-id "cc-2"}}))
                                   nil)
                             to "hi")
      (is (= [[:session "44667"] [:say sid "hi"] [:say "hive-tmux session management" "hi"]] @calls))))
  (testing "a name equal to the session id is tried once"
    (let [calls (atom [])]
      (api/coordinator-reply (port calls {"44667" (assoc session :name sid)}
                                   (fn [_ _] {:error :tmux/no-such-pane}) nil)
                             to "hi")
      (is (= [[:session "44667"] [:say sid "hi"]] @calls))))
  (testing "a nil say answer does not stop the tries"
    (let [calls (atom [])]
      (api/coordinator-reply (port calls {"44667" session} (fn [_ _] nil) nil) to "hi")
      (is (= [[:session "44667"] [:say sid "hi"] [:say "hive-tmux session management" "hi"]] @calls)))))

(deftest no-job-id-branch
  (let [say-answer {:ok {:status :queued}}]
    (is (= (assoc unreachable :to to :session session :tmux say-answer :reason :no-job-id
                  :error/type :reply/coordinator-not-delivered
                  :error (str label ": `swarm tmux say` answered without a job id, so nothing proves "
                              "the message was queued; treat it as NOT delivered. " hint))
           (api/coordinator-reply (port (atom []) {"44667" session} (fn [_ _] say-answer) nil) to "hi")))))

(deftest no-job-id-reports-the-last-try
  (let [r (api/coordinator-reply (port (atom []) {"44667" session}
                                       (fn [ref _] (if (= ref sid) {:error :tmux/no-such-pane} {:ok {:status :x}}))
                                       nil)
                                 to "hi")]
    (is (= :no-job-id (:reason r)))
    (is (= {:ok {:status :x}} (:tmux r)))))

(defn- delivered [job-reader]
  (api/coordinator-reply (port (atom []) {"44667" session}
                               (fn [_ _] {:ok {:job-id "cc-1" :status :queued}}) job-reader)
                         to "hi"))

(deftest sent-branch
  (is (= {:routed :tmux :to to :session session :job {:job-id "cc-1" :status :done} :job-id "cc-1"
          :delivery :sent :ok true :delivered? true}
         (delivered (fn [id] {:job-id id :status :done}))))
  (testing "a job state without its id keeps the started job's id"
    (is (= {:routed :tmux :to to :session session :job {:status :done} :job-id "cc-1"
            :delivery :sent :ok true :delivered? true}
           (delivered (fn [_] {:status :done}))))))

(defn- queued-note [status busy?]
  (str "NOT delivered yet: the say job cc-1 is still " status
       (when busy? " (waiting for the pane to go idle)")
       ". Poll `swarm tmux job job_id=cc-1` for the outcome; do not resend while it runs. If it ends "
       "skipped or failed: " hint))

(deftest queued-branch
  (testing "no job reader: the started job is the answer"
    (is (= {:routed :tmux :to to :session session :job {:job-id "cc-1" :status :queued} :job-id "cc-1"
            :delivery :queued :ok true :delivered? false :note (queued-note "queued" false)}
           (delivered nil))))
  (testing "still waiting for the pane to go idle when the bound runs out"
    (let [job {:job-id "cc-1" :status :running :steps [{:step :wait-idle}]}]
      (is (= {:routed :tmux :to to :session session :job job :job-id "cc-1"
              :delivery :queued :reason :busy :ok true :delivered? false :note (queued-note "running" true)}
             (delivered (constantly job))))))
  (testing "a job with no status reads as queued"
    (let [r (api/coordinator-reply (port (atom []) {"44667" session} (fn [_ _] {:ok {:job-id "cc-1"}}) nil)
                                   to "hi")]
      (is (= {:routed :tmux :to to :session session :job {:job-id "cc-1"} :job-id "cc-1"
              :delivery :queued :ok true :delivered? false :note (queued-note "queued" false)}
             r)))))

(defn- not-delivered-error [delivery reason note]
  (str label ": the say job cc-1 was " delivery " (" reason ")" note "; the message was NOT delivered. " hint))

(deftest skipped-and-failed-branches
  (testing "skipped for a human typing"
    (let [job {:job-id "cc-1" :status :skipped :reason :human-typing}]
      (is (= {:routed :tmux :to to :session session :job job :job-id "cc-1" :delivery :skipped
              :reason :human-typing :ok false :delivered? false
              :error/type :reply/coordinator-not-delivered
              :error (not-delivered-error "skipped" "human-typing"
                                          (api/human-reason-note :human-typing))}
             (delivered (constantly job))))))
  (testing "skipped for an open dialog"
    (let [job {:job-id "cc-1" :status :skipped :reason :open-dialog}]
      (is (= (not-delivered-error "skipped" "open-dialog" (api/human-reason-note :open-dialog))
             (:error (delivered (constantly job)))))))
  (testing "skipped busy carries no human note"
    (let [job {:job-id "cc-1" :status :skipped :reason :busy}]
      (is (= (not-delivered-error "skipped" "busy" nil) (:error (delivered (constantly job)))))))
  (testing "failed with no reason reads unknown"
    (let [job {:job-id "cc-1" :status :failed}]
      (is (= {:routed :tmux :to to :session session :job job :job-id "cc-1" :delivery :failed
              :reason :unknown :ok false :delivered? false
              :error/type :reply/coordinator-not-delivered
              :error (not-delivered-error "failed" "unknown" nil)}
             (delivered (constantly job)))))))

(defn- no-pane-error [code]
  (str label ", but it has no tmux pane `swarm tmux say` could reach (" (pr-str code) "). Nothing was sent. " hint))

(deftest no-pane-and-busy-branches
  (testing "no pane: the first try's refusal is reported"
    (let [calls (atom [])]
      (is (= (assoc unreachable :to to :session session :tmux {:error :tmux/no-such-pane :pane sid}
                    :reason :no-pane :error (no-pane-error :tmux/no-such-pane))
             (api/coordinator-reply (port calls {"44667" session}
                                          (fn [ref _] {:error :tmux/no-such-pane :pane ref}) nil)
                                    to "hi")))
      (is (= 3 (count @calls)) "both refs were tried")))
  (testing "a pane already running a job is skipped busy"
    (is (= (assoc unreachable :to to :session session :tmux {:ok {:error :already-running}}
                  :reason :busy :delivery :skipped :error (no-pane-error :already-running))
           (api/coordinator-reply (port (atom []) {"44667" session}
                                        (fn [_ _] {:ok {:error :already-running}}) nil)
                                  to "hi"))))
  (testing "a job refusal other than already-running is no pane"
    (is (= (assoc unreachable :to to :session session :tmux {:ok {:error :other}}
                  :reason :no-pane :error (no-pane-error :other))
           (api/coordinator-reply (port (atom []) {"44667" session} (fn [_ _] {:ok {:error :other}}) nil)
                                  to "hi"))))
  (testing "an answer with neither :error nor a job map is reported whole"
    (is (= (assoc unreachable :to to :session session :tmux {:ok "weird"}
                  :reason :no-pane :error (no-pane-error {:ok "weird"}))
           (api/coordinator-reply (port (atom []) {"44667" session} (fn [_ _] {:ok "weird"}) nil)
                                  to "hi"))))
  (testing "a nil say answer reads as no ref"
    (is (= (assoc unreachable :to to :session session :tmux {:error :tmux/no-ref}
                  :reason :no-pane :error (no-pane-error :tmux/no-ref))
           (api/coordinator-reply (port (atom []) {"44667" session} (fn [_ _] nil) nil) to "hi"))))
  (testing "a session with neither session id nor name tries nothing"
    (let [calls (atom [])
          s     {:pid "44667"}]
      (is (= (assoc unreachable :to to :session s :tmux {:error :tmux/no-ref} :reason :no-pane
                    :error (str "coordinator:44667 is Claude Code session \"\", but it has no tmux pane "
                                "`swarm tmux say` could reach (:tmux/no-ref). Nothing was sent. "
                                "Use SendMessage to \"\"."))
             (api/coordinator-reply (port calls {"44667" s} (fn [_ _] {:ok {:job-id "x"}}) nil) to "hi")))
      (is (= [[:session "44667"]] @calls)))))
