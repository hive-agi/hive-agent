;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.run-context-resume-test
  "A run that no longer fits the window of its model is not continued, by hand
   or by a wake: nothing is started, and the refusal names the size and the way
   out.

   The runs are real ones: a ling runs through the headless backend against a
   scripted provider that reports the usage, and what it recorded is resumed."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.config :as config]
            [hive-agent.llm.format :as llm-format]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-mcp.agent.grant :as host-grant]
            [hive-mcp.agent.ling.spawn-store :as spawn-store]
            [hive-mcp.await.ports :as await-ports]
            [hive-mcp.await.resumers.hive-agent-run :as resumer]
            [hive-spi.addon.headless :as headless]))

(def ^:private model "claude-opus-5-6")

(def ^:private ^:dynamic *rows* nil)
(def ^:private ^:dynamic *store* nil)
(def ^:private ^:dynamic *recorded* nil)

(defn- recorded-promise [recorded run-id]
  (get (swap! recorded update run-id #(or % (promise))) run-id))

(defn- telling-store
  "A memory store that tells RECORDED when a run has messages."
  [recorded]
  (let [store (cp/memory-store)]
    (reify cp/IChatPointStore
      (put-run! [_ run] (cp/put-run! store run))
      (get-run [_ id] (cp/get-run store id))
      (append-messages! [_ id messages]
        (let [n (cp/append-messages! store id messages)]
          (deliver (recorded-promise recorded id) true)
          n))
      (run-messages [_ id] (cp/run-messages store id))
      (list-runs [_] (cp/list-runs store)))))

(use-fixtures :each
  (fn [f]
    (let [recorded (atom {})
          store    (telling-store recorded)]
      (binding [*rows* (atom #{}) *store* store *recorded* recorded]
        (with-redefs [config/resolve-chat-point-store (fn [] store)]
          (try (f)
               (finally
                 (run! #(spawn-store/remove-slave! (spawn-store/get-store) %) @*rows*))))))))

(defn- row!
  "The registry row the host writes for ling ID before it asks the backend."
  [id]
  (swap! *rows* conj id)
  (let [rows (spawn-store/get-store)]
    (spawn-store/add-slave! rows id {:status :working :depth 1 :cwd "/tmp"})
    (spawn-store/update-slave! rows id {:slave/unrestricted? true :slave/spawned-by "coordinator:s1"})))

(defn- run-of [id] (str "run-of-" id))

(defn- spawn!
  "Spawn ling ID as the host does; the provider answers once, with USAGE."
  [id usage {:keys [resume] :as over}]
  (row! id)
  (headless/headless-spawn!
   (adapter/make-agentic-loop-backend
    (bba/make-bb-loop-factory
     {:provider (bb-provider/->echo [(cond-> {:content "done"} usage (assoc :usage usage))])})
    :hive-agent #{:cap/multi-turn})
   (cond-> (merge {:id id :cwd "/tmp" :model model :provider :anthropic :chat-run-id (run-of id)}
                  (dissoc over :resume))
     resume (assoc :resume resume))
   {:task "work" :first-turn-grace-ms 0}))

(defn- recorded!
  "The run id of ling ID once its run has recorded an answer."
  [id]
  (when-not (deref (recorded-promise *recorded* (run-of id)) 60000 nil)
    (throw (ex-info "the run recorded nothing" {:ling id})))
  (run-of id))

(defn- ran!
  "Run ling ID to its recorded answer with USAGE; its run id."
  ([id usage] (ran! id usage {}))
  ([id usage over] (spawn! id usage over) (recorded! id)))

(defn- outcome
  "What resuming RESUME as ling ID does: the refusal, or :started."
  ([id resume] (outcome id resume {}))
  ([id resume over]
   (try (spawn! id nil (assoc over :resume resume))
        (recorded! id)
        :started
        (catch clojure.lang.ExceptionInfo e e))))

(defn- refused? [o] (instance? clojure.lang.ExceptionInfo o))

(deftest a-full-run-is-not-resumed-by-hand
  (let [run-id (ran! "rc-full" {:prompt_tokens 990000 :completion_tokens 10})
        o      (outcome "rc-full-r1" {:run-id run-id})]
    (is (refused? o))
    (is (nil? (cp/get-run *store* (run-of "rc-full-r1"))) "no run was started")
    (is (nil? (host-grant/registry-get-slave "rc-full-r1")) "no row is left")
    (when (refused? o)
      (is (= :run-context/full (:error (ex-data o))))
      (is (str/includes? (ex-message o) run-id)))))

(deftest a-full-run-is-not-resumed-by-a-wake
  (let [run-id (ran! "rc-parked" {:prompt_tokens 990000 :completion_tokens 10})
        names  (atom [])
        owner  {:kind :hive-agent-run :run-id run-id :cwd "/tmp" :ling-id "rc-parked"
                :model model :provider "anthropic"}
        ;; the host's spawn: row, backend, and the text of a refusal as its answer
        spawn  (fn [{:keys [name resume] :as params}]
                 (swap! names conj name)
                 (try (spawn! name nil {:model (:model params) :provider (keyword (:provider params))
                                        :resume {:run-id (:run_id resume) :prompt (:prompt resume)}})
                      {:type "text" :text "{\"success\":true}"}
                      (catch Exception e
                        {:type "text" :isError true :text (str "Failed to spawn ling: " (ex-message e))})))
        was    @resumer/spawn-fn
        answer (try
                 (reset! resumer/spawn-fn spawn)
                 ((await-ports/open-resumer owner) {:awaiter {:id "aw"} :prompt "the event came"})
                 (catch clojure.lang.ExceptionInfo e e)
                 (finally (reset! resumer/spawn-fn was)))]
    (is (refused? answer))
    (is (= 1 (count @names)))
    (is (nil? (cp/get-run *store* (run-of (first @names)))) "no run was started")
    (when (refused? answer)
      (doseq [part [run-id "990," "1,000,000" "99%" "fresh ling" "card" "workspace"]]
        (is (str/includes? (ex-message answer) part) part)))))

(deftest cached-input-counts-as-input
  (let [usage  (llm-format/anthropic-usage {:input_tokens 1000 :cache_read_input_tokens 980000
                                            :cache_creation_input_tokens 9000 :output_tokens 10})
        run-id (ran! "rc-cached" usage)]
    (is (refused? (outcome "rc-cached-r1" {:run-id run-id})))))

(deftest what-was-added-since-the-last-answer-counts
  (let [run-id (ran! "rc-added" {:prompt_tokens 800000 :completion_tokens 10})]
    (is (= :started (outcome "rc-added-r1" {:run-id run-id})))
    (is (refused? (outcome "rc-added-r2" {:run-id run-id :prompt (apply str (repeat 400000 "x"))}))
        "the prompt it is resumed with")))

(deftest a-run-that-fits-or-is-not-known-is-resumed
  (testing "below the limit"
    (let [run-id (ran! "rc-half" {:prompt_tokens 500000 :completion_tokens 10})]
      (is (= :started (outcome "rc-half-r1" {:run-id run-id})))))
  (testing "a run that recorded no usage"
    (let [run-id (ran! "rc-silent" nil)]
      (is (= :started (outcome "rc-silent-r1" {:run-id run-id})))))
  (testing "a model whose window is not known"
    (let [run-id (ran! "rc-other" {:prompt_tokens 990000} {:model "no-such-model"})]
      (is (= :started (outcome "rc-other-r1" {:run-id run-id} {:model "no-such-model"}))))))
