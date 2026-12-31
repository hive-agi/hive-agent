;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.substrate-observation-test
  "The OAuth backend's status has three answers: the run's state, nil for an id
   it holds no run of, and :unobserved (with the error) for a run it holds but
   cannot observe. A host reads nil as \"gone\", so nil may mean only that."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-spi.addon.headless :as headless]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.ref :as ref]
            [hive-agent.provider.substrate :as sub]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.provider.wave :as pwave]
            [hive-agent.swarm.ling-wave :as lw]))

(defn- run-control
  "A run-control that admits every run, observes with `(observe)` and answers
   a cancel with `(cancel)`."
  ([observe] (run-control observe (constantly {:ok {:run/state :cancelled :run/cursor {:turn 1}}})))
  ([observe cancel]
   (reify
     run/IRunSubmit
     (submit! [_ spec]
       {:ok {:run/id (str "run-" (:run/agent-id spec)) :run/adapter (:run/adapter spec)
             :run/transcript-ref {:agent-id (:run/agent-id spec) :cursor {:turn 0}}}})
     run/IRunContinue
     (continue! [_ parent _] {:ok parent})
     run/IRunObserve
     (observe-run [_ _] (observe))
     run/IRunCancel
     (cancel! [_ _] (cancel)))))

(def ^:private key-backend
  "A key backend that knows no session, as hive-agent's own answers then."
  (reify headless/IHeadlessBackend
    (headless-id [_] :key-stub)
    (headless-spawn! [_ ctx _] (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ _ _] nil)
    (headless-kill! [_ ctx] {:killed? false :id (:id ctx) :reason :unknown})
    (headless-interrupt! [_ ctx] {:success? false :ling-id (:id ctx)})))

(defn- status [backend id]
  (headless/headless-status backend {:id id} nil))

(defn- backend-holding
  "The oauth backend over `observe`, holding a run of \"held\"."
  [observe]
  (doto (sub/oauth-backend (run-control observe) (constantly :claude))
    (headless/headless-spawn! {:id "held"} {:task "t"})))

(defn- router-holding
  "The composed router over control `rc`, holding an OAuth run of \"held\"."
  [rc]
  (doto (sub/compose-wave-backend key-backend rc)
    (headless/headless-spawn! {:id "held" :provider :claude
                               :provider/ref (ref/->ref :anthropic :substrate/oauth)}
                              {:task "t"})))

(def ^:private unobservable
  "Why an observation fails -> [the observe fn, the :error/type answered]."
  {"the port refuses"         [(constantly {:error :run/not-found}) :run/not-found]
   "the port throws"          [#(throw (ex-info "boom" {})) :run/observe-exception]
   "the port answers nothing" [(constantly nil) :run/unreadable-status]
   "the state is not known"   [(constantly {:ok {:run/state :paused :run/cursor {:turn 1}}})
                               :run/unreadable-status]})

(deftest a-held-run-that-cannot-be-observed-is-not-an-unknown-id
  (doseq [[why [observe error-type]] unobservable]
    (testing why
      (let [st (try (status (backend-holding observe) "held")
                    (catch Exception e {:thrown (ex-message e)}))]
        (is (= {:slave/id "held" :slave/status :unobserved}
               (select-keys st [:slave/id :slave/status :thrown])))
        (is (= error-type (get-in st [:run/error :error/type])))
        (is (string? (get-in st [:run/error :error/message])))))))

(deftest an-unknown-id-is-nil-and-an-observed-run-is-its-state
  (doseq [[why [observe _]] unobservable]
    (is (nil? (status (backend-holding observe) "ghost")) why))
  (doseq [[state slave-status] sub/state->slave-status
          :let [st (status (backend-holding (constantly {:ok {:run/state state :run/cursor {:turn 1}}}))
                           "held")]]
    (is (= [state slave-status] ((juxt :run/state :slave/status) st)))
    (is (not (contains? st :run/error)))))

(deftest a-run-is-observed-again-once-the-port-answers
  (let [reply (atom {:error :run/adapter-exception})
        b     (backend-holding #(deref reply))]
    (is (= :unobserved (:slave/status (status b "held"))))
    (reset! reply {:ok {:run/state :running :run/cursor {:turn 2}}})
    (is (= :working (:slave/status (status b "held"))))))

(deftest the-router-passes-all-three-answers-through
  (let [r (router-holding (run-control (constantly {:error :run/not-found})))]
    (is (= :unobserved (:slave/status (status r "held"))))
    (is (nil? (status r "ghost")))))

(deftest a-refused-kill-does-not-make-the-run-unknown
  (let [cancelled (atom {:error :run/not-found})
        r (router-holding (run-control (constantly {:ok {:run/state :running :run/cursor {:turn 1}}})
                                       #(deref cancelled)))]
    (is (false? (:killed? (headless/headless-kill! r {:id "held"}))))
    (is (= :working (:slave/status (status r "held"))) "still held, still running")
    (reset! cancelled {:ok {:run/state :cancelled :run/cursor {:turn 1}}})
    (is (true? (:killed? (headless/headless-kill! r {:id "held"}))) "a second kill reaches it")))

(def ^:private wave-opts
  (pwave/substrate-opts vendors/seed-table
                        (cat/catalog {:table vendors/seed-table
                                      :subscriptions {:archive-directory "/tmp/substrate-observation-test"
                                                      :providers {:claude {:binary "/nonexistent/claude"}}}
                                      :key-vendors [:groq]})))

(deftest a-wave-member-that-cannot-be-observed-is-pending-not-ended
  (let [reply (atom {:error :run/not-found})
        wave  (lw/->ling-wave (sub/compose-wave-backend key-backend (run-control #(deref reply)))
                              wave-opts)]
    (try
      (let [{:keys [wave-id]} (lw/launch! wave {:task "t" :providers [{:provider :claude}]})
            collect #(first (lw/wave-collect! wave wave-id {:timeout-ms % :poll-ms 20}))]
        (binding [lw/status-grace-ms 0]
          (is (= [:unobserved] (mapv :status (lw/wave-status wave wave-id))))
          (is (= :pending (:status (collect 100))))
          (reset! reply {:ok {:run/state :succeeded :run/cursor {:turn 3}}})
          (is (= :completed (:status (collect 5000))))))
      (finally (lw/dispose! wave)))))
