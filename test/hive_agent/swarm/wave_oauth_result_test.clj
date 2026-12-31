;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.wave-oauth-result-test
  "An OAuth-substrate member never emits :headless/dispatch-completed, so the
   wave recovers its outcome from backend status. The answer text lives in the
   run's transcript archive: with the transcript-reader port injected, the
   status of a succeeded run carries the trailing assistant rows, and collect
   returns them instead of :result nil."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-spi.addon.headless :as headless]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.substrate :as sub]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.provider.wave :as pwave]
            [hive-agent.swarm.ling-wave :as lw]))

(def ^:private subscriptions
  {:archive-directory "/tmp/wave-oauth-result-test"
   :providers         {:claude {:binary "/nonexistent/claude"}}})

(def ^:private opts
  (pwave/substrate-opts vendors/seed-table
                        (cat/catalog {:table vendors/seed-table
                                      :subscriptions subscriptions
                                      :key-vendors [:groq]})))

(defn- succeeded-run-control
  "A run-control whose every run has already succeeded."
  []
  (reify
    run/IRunSubmit
    (submit! [_ spec]
      {:ok {:run/id (str "run-" (:run/agent-id spec)) :run/adapter (:run/adapter spec)
            :run/transcript-ref {:agent-id (:run/agent-id spec) :cursor {:turn 0}}}})
    run/IRunContinue
    (continue! [_ parent _] {:ok parent})
    run/IRunObserve
    (observe-run [_ _] {:ok {:run/state :succeeded :run/cursor {:turn 3}}})
    run/IRunCancel
    (cancel! [_ _] {:ok {:run/state :cancelled :run/cursor {:turn 3}}})))

(def ^:private key-backend
  (reify headless/IHeadlessBackend
    (headless-id [_] :key-stub)
    (headless-spawn! [_ ctx _] (:id ctx))
    (headless-dispatch! [_ _ _] true)
    (headless-status [_ ctx _] {:slave/id (:id ctx) :slave/status :working})
    (headless-kill! [_ ctx] {:killed? true :id (:id ctx)})
    (headless-interrupt! [_ ctx] {:success? false :ling-id (:id ctx)})))

(defn- row [turn role content]
  {:transcript/turn turn :transcript/role role :transcript/content content})

(defn- archive-reader
  "A transcript-reader port over {agent-id rows}, paging the way the archive
   does: rows after (:turn cursor), at most `limit`. Records each request."
  [archive requests]
  (fn [{:keys [agent-id cursor limit] :as request}]
    (swap! requests conj request)
    {:ok (->> (get archive agent-id)
              (filter #(> (:transcript/turn %) (:turn cursor)))
              (take limit)
              vec)}))

(defn- collect-one
  "Launch one :claude member over the composed backend and collect it."
  [reader]
  (let [backend (if reader
                  (sub/compose-wave-backend key-backend (succeeded-run-control) false
                                            {:transcript-reader reader})
                  (sub/compose-wave-backend key-backend (succeeded-run-control)))
        wave    (lw/->ling-wave backend opts)]
    (try
      (let [h (lw/launch! wave {:task "say PONG" :providers [{:provider :claude}]})]
        (binding [lw/status-grace-ms 0]
          [(get-in h [:members 0 :ling-id])
           (first (lw/wave-collect! wave (:wave-id h) {:timeout-ms 5000 :poll-ms 20}))]))
      (finally (lw/dispose! wave)))))

(deftest a-succeeded-oauth-member-collects-its-streamed-answer
  ;; Kimi streams its answer as several assistant rows ("P" + "ONG"). The
  ;; ling id is minted at launch, so this archive answers for any partition.
  (let [requests (atom [])
        rows     [(row 1 :user "say PONG") (row 2 :assistant "P") (row 3 :assistant "ONG")]
        reader   (fn [{:keys [agent-id] :as req}]
                   ((archive-reader {agent-id rows} requests) req))
        [id m]   (collect-one reader)]
    (is (= :completed (:status m)))
    (is (= :status (:recovered-from m)))
    (is (= "PONG" (get-in m [:result :result]))
        "the trailing assistant rows, concatenated")
    (is (= id (:agent-id (first @requests))) "read from the member's own partition")))

(deftest without-a-reader-the-status-fallback-keeps-no-text
  (let [[_ m] (collect-one nil)]
    (is (= :completed (:status m)))
    (is (nil? (:result m)))))

(deftest final-assistant-text-takes-only-the-trailing-assistant-rows
  (is (= "PONG" (sub/final-assistant-text [(row 1 :user "q") (row 2 :assistant "old")
                                           (row 3 :tool "x") (row 4 :assistant "P")
                                           (row 5 :assistant "ONG")])))
  (is (nil? (sub/final-assistant-text [(row 1 :user "q") (row 2 :assistant "a")
                                       (row 3 :tool "t")]))
      "a run that ended on a tool row has no final answer")
  (is (nil? (sub/final-assistant-text []))))

(deftest a-long-transcript-is-paged-to-its-end
  (let [requests (atom [])
        rows     (conj (mapv #(row % :tool "t") (range 1 251))
                       (row 251 :assistant "done"))
        reader   (archive-reader {"ling-x" rows} requests)]
    (is (= "done" (sub/run-result-text reader "ling-x")))
    (is (= [0 100 200] (mapv (comp :turn :cursor) @requests))
        "full pages advance the cursor; a short page is the end")
    (testing "a reader error yields no text, never a throw"
      (is (nil? (sub/run-result-text (constantly {:error :archive/read-failed}) "ling-x")))
      (is (nil? (sub/run-result-text (fn [_] (throw (ex-info "boom" {}))) "ling-x"))))))
