;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.single-ling-door-test
  "The host's single-ling door routes every spawn AND every dispatch: a
   dispatch runs on the route its spawn took, an id the door never spawned is
   routed afresh, and kill forgets the id's route."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-spi.addon.headless :as headless]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.catalog :as catalog]
            [hive-agent.provider.ref :as ref]
            [hive-agent.provider.substrate :as substrate]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.provider.wave :as pwave]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.provider.rewire :as rewire]))

(def env
  {:table           vendors/seed-table
   :catalog         (catalog/catalog {:table                  vendors/seed-table
                                      :subscriptions          {:providers {:claude {} :kimi {}}}
                                      :key-vendors            [:groq :anthropic]
                                      :direct-oauth-providers #{:anthropic :chatgpt :kimi}})
   :key-of          (fn [_entry] "env-key")
   :fallbacks       (fn [] ["moonshotai/kimi-k2.6" "claude-opus-5-5"])
   :default-request {:provider :anthropic}})

;;; ------------------------------------------------------------ door-call

(defn- observed
  "What the backend is called with for one op, or the refusal keyword."
  [verb res]
  (if-let [{c :ctx} (:ok res)]
    [verb (some-> (:provider/ref c) ref/render) (:provider c) (:model c)
     (:auth-mode c) (some? (:api-key c)) (:fallback-models c)]
    [verb (:error res)]))

(defn- trace-with
  "OPS folded through CALL (door-call's shape) from an empty door: one
   observation per op."
  [call ops]
  (first
   (reduce (fn [[out routes] [verb ctx opts]]
             (let [res (call env (get routes (:id ctx)) verb ctx opts)
                   k   (get-in res [:ok :keep])]
               [(conj out (observed verb res))
                (if (:ok res)
                  (if k (assoc routes (:id ctx) k) (dissoc routes (:id ctx)))
                  routes)]))
           [[] {}]
           ops)))

(defn trace
  "Observations of OPS through the real door-call."
  [ops]
  (trace-with pwave/door-call ops))

(def scenarios
  {:kimi-cli       [[:spawn {:id "a" :provider [:moonshot :oauth] :model "kimi"} {:task "t"}]
                    [:dispatch {:id "a" :provider :kimi :model "kimi"} {:task "u"}]]
   :claude         [[:spawn {:id "b" :model "claude"} {:task "t" :api-key "host"}]
                    [:dispatch {:id "b" :provider :anthropic :model "claude-sonnet-4-6" :api-key "host"}
                     {:task "u"}]]
   :unknown-id     [[:dispatch {:id "c" :provider :anthropic :model "claude-opus-5-5"} {:task "u"}]]
   :kill-forgets   [[:spawn {:id "d" :model "claude"} {:task "t"}]
                    [:kill {:id "d"} nil]
                    [:dispatch {:id "d" :model "kimi"} {:task "u"}]]
   :key-vendor     [[:spawn {:id "e" :provider :groq :model "llama"} {:api-key "host"}]
                    [:dispatch {:id "e" :provider :groq :model "llama"} {:task "u"}]]
   :api-key-spawn  [[:spawn {:id "f" :model "claude"} {:task "t" :auth "api-key"}]
                    [:dispatch {:id "f" :model "claude"} {:task "u"}]]
   :refused        [[:dispatch {:id "g" :model "mystery"} {:task "u"}]]})

(defn- dispatch-unrouted
  "Pre-fix: dispatch passed the host's ctx straight through."
  [env routed verb ctx opts]
  (if (= :dispatch verb)
    (r/ok {:ctx ctx :opts opts :keep routed})
    (pwave/door-call env routed verb ctx opts)))

(defn- routed-entry-leaked-after-kill
  "Kill keeps the id's route, so a later dispatch of that id reuses it."
  [env routed verb ctx opts]
  (if (= :kill verb)
    (r/ok {:ctx ctx :opts opts :keep routed})
    (pwave/door-call env routed verb ctx opts)))

(defn- every-dispatch-routed?
  "Every dispatch the backend sees carries a ref and an auth mode, or was refused."
  [obs]
  (every? (fn [[verb & more]]
            (or (not= :dispatch verb)
                (= 2 (count (cons verb more)))
                (and (some? (first more)) (some? (nth more 3)))))
          obs))

(deftrifecta door-call
  hive-agent.provider.single-ling-door-test/trace
  {:golden-path "test/golden/provider/single-ling-door.edn"
   :cases       scenarios
   :gen         (gen/elements (vals scenarios))
   :pred        every-dispatch-routed?
   :num-tests   50
   :mutations   [["dispatch-unrouted"              (partial trace-with dispatch-unrouted)]
                 ["routed-entry-leaked-after-kill" (partial trace-with routed-entry-leaked-after-kill)]]})

;;; ------------------------------------------------------------ the door shell

(defn- recording-backend
  "IHeadlessBackend recording [verb ctx opts] for spawn and dispatch."
  [seen]
  (reify headless/IHeadlessBackend
    (headless-id [_] :key)
    (headless-spawn! [_ ctx opts] (swap! seen conj [:spawn ctx opts]) (:id ctx))
    (headless-dispatch! [_ ctx opts] (swap! seen conj [:dispatch ctx opts]) true)
    (headless-status [_ _ _] nil)
    (headless-kill! [_ ctx] {:killed? true :id (:id ctx)})
    (headless-interrupt! [_ _] nil)))

(defrecord RecordingRunControl [models]
  run/IRunSubmit
  (submit! [_ spec]
    (swap! models conj (get-in spec [:run/opts :model]))
    {:ok {:run/id (str "run-" (:run/agent-id spec)) :run/adapter (:run/adapter spec)}})
  run/IRunContinue
  (continue! [_ parent spec]
    (swap! models conj (get-in spec [:run/opts :model]))
    {:ok parent})
  run/IRunCancel
  (cancel! [_ handle]
    {:ok {:run/id (:run/id handle) :run/state :cancelled}}))

(defn- door [seen run-control]
  (pwave/single-ling-backend
   (substrate/compose-wave-backend (recording-backend seen) run-control true)
   (pwave/substrate-opts env)))

;;; ------------------------------------------------------------ two doors, one store

(defn- run-ops!
  "Apply OPS [door-index verb ctx opts] to DOORS."
  [doors ops]
  (doseq [[d verb ctx opts] ops]
    (case verb
      :spawn    (headless/headless-spawn! (doors d) ctx opts)
      :dispatch (headless/headless-dispatch! (doors d) ctx opts)
      :kill     (headless/headless-kill! (doors d) ctx))))

(defn- handoff-with
  "The models the run port sees for OPS through two doors over one composed
   backend, each door's routes atom being (STORE-FOR shared-atom)."
  [store-for ops]
  (let [models  (atom [])
        backend (substrate/compose-wave-backend (recording-backend (atom []))
                                                (->RecordingRunControl models) true)
        shared  (atom {})
        doors   (vec (repeatedly 2 #(pwave/single-ling-backend
                                     backend (pwave/substrate-opts env) (store-for shared))))]
    (run-ops! doors ops)
    @models))

(defn handoff
  "Run-port models for OPS through two doors sharing one routes store."
  [ops]
  (handoff-with identity ops))

(defn- fresh-store-per-door
  "Pre-fix: a rewire or remount built its door over a fresh, empty store."
  [ops]
  (handoff-with (fn [_] (atom {})) ops))

(def handoff-scenarios
  {:spawn-door-1-dispatch-door-2
   [[0 :spawn {:id "k" :provider [:moonshot :oauth] :model "kimi"} {:task "t"}]
    [1 :dispatch {:id "k" :provider :kimi :model "kimi"} {:task "u"}]]
   :same-door
   [[0 :spawn {:id "k" :provider [:moonshot :oauth] :model "kimi"} {:task "t"}]
    [0 :dispatch {:id "k" :provider :kimi :model "kimi"} {:task "u"}]]
   :alternating
   [[0 :spawn {:id "k" :provider [:moonshot :oauth] :model "kimi"} {:task "t"}]
    [1 :dispatch {:id "k" :provider :kimi :model "kimi"} {:task "u"}]
    [0 :dispatch {:id "k" :provider :kimi :model "kimi"} {:task "v"}]]
   :kill-through-the-other-door
   [[0 :spawn {:id "k" :provider [:moonshot :oauth] :model "kimi"} {:task "t"}]
    [1 :kill {:id "k"} nil]
    [0 :dispatch {:id "k" :provider :kimi :model "kimi"} {:task "u"}]]})

(deftrifecta door-handoff
  hive-agent.provider.single-ling-door-test/handoff
  {:golden-path "test/golden/provider/single-ling-door-handoff.edn"
   :cases       handoff-scenarios
   :gen         (gen/elements (vals handoff-scenarios))
   :pred        #(and (seq %) (apply = "kimi-code/k3" %))
   :num-tests   20
   :mutations   [["fresh-store-per-door" fresh-store-per-door]]})

(deftest a-rewired-door-keeps-the-route-a-ling-spawned-with
  (let [models (atom [])
        state  {:backend     (substrate/compose-wave-backend (recording-backend (atom []))
                                                             (->RecordingRunControl models) true)
                :door-routes (atom {})}
        before (:headless-backend (rewire/plan state env))
        after  (:headless-backend (rewire/plan state env))]
    (headless/headless-spawn! before {:id "k" :provider [:moonshot :oauth] :model "kimi"} {:task "t"})
    (headless/headless-dispatch! after {:id "k" :provider :kimi :model "kimi"} {:task "u"})
    (is (= ["kimi-code/k3" "kimi-code/k3"] @models))))

(deftest a-kimi-cli-dispatch-sends-the-native-cli-model
  (let [models (atom [])
        b      (door (atom []) (->RecordingRunControl models))]
    (headless/headless-spawn! b {:id "k" :provider [:moonshot :oauth] :model "kimi"} {:task "t"})
    (headless/headless-dispatch! b {:id "k" :provider :kimi :model "kimi"} {:task "u"})
    (is (= ["kimi-code/k3" "kimi-code/k3"] @models)
        "the run port sees the routed CLI id on submit and on continue")))

(deftest a-claude-dispatch-stays-on-oauth
  (let [seen (atom [])
        b    (door seen nil)]
    (headless/headless-spawn! b {:id "c" :model "claude"} {:task "t" :api-key "host"})
    (headless/headless-dispatch! b {:id "c" :provider :anthropic :model "claude-sonnet-4-6" :api-key "host"}
                                 {:task "u"})
    (let [[verb ctx] (last @seen)]
      (is (= :dispatch verb))
      (is (= :oauth (:auth-mode ctx)))
      (is (not (contains? ctx :api-key)) "the host's key never reaches an OAuth dispatch")
      (is (= [:anthropic :substrate/oauth-direct] (ref/render (:provider/ref ctx))))
      (is (= ["claude-opus-5-5"] (:fallback-models ctx)) "the spawn's filtered chain"))))

(deftest a-dispatch-to-an-unknown-id-is-routed-and-the-adapter-rebuild-inherits-it
  (let [seen (atom [])
        b    (door seen nil)]
    (headless/headless-dispatch! b {:id "z" :provider :anthropic :model "claude-opus-5-5" :api-key "host"}
                                 {:task "u"})
    (let [[_ ctx] (last @seen)
          rebuilt (spawn/build-spawn-config ctx {:task "u"} ["moonshotai/kimi-k2.6"])]
      (is (= [:anthropic :substrate/oauth-direct] (ref/render (:provider/ref ctx))))
      (testing "the bb adapter's evicted-session rebuild reads this ctx"
        (is (= :oauth (:auth-mode rebuilt)))
        (is (not (contains? rebuilt :api-key)))
        (is (= "claude-opus-5-5" (:model rebuilt)))
        (is (= ["claude-opus-5-5"] (:fallback-models rebuilt))
            "the routed chain, not the host default")))))

(deftest kill-forgets-the-route
  (let [seen (atom [])
        b    (door seen nil)]
    (headless/headless-spawn! b {:id "x" :model "claude"} {:task "t"})
    (headless/headless-kill! b {:id "x"})
    (headless/headless-dispatch! b {:id "x" :model "kimi"} {:task "u"})
    (is (= [:moonshot :substrate/oauth-direct]
           (ref/render (:provider/ref (second (last @seen))))))))

(deftest a-refused-dispatch-throws-before-the-backend
  (let [seen (atom [])
        b    (door seen nil)
        e    (try (headless/headless-dispatch! b {:id "q" :model "mystery"} {:task "u"}) nil
                  (catch clojure.lang.ExceptionInfo e e))]
    (is (= :route/unknown-vendor (:cause (ex-data e))))
    (is (empty? @seen))))
