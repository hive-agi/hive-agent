(ns hive-agent.loop.transcript.decorators-test
  "Store-decorator seam: trifecta over the fold, then stub decorators proving
   pass-through, wrap and fail-closed refusal end to end, and the store
   property suite against an identity-decorated store. Stubs only through the
   registry and the event-observer port; no with-redefs."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.java.io :as io]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-dsl.result :as r]
            [hive-agent.events.dispatch :as dispatch]
            [hive-agent.loop.bb-agentic]
            [hive-agent.loop.init :as init]
            [hive-agent.loop.transcript.decorators :as d]
            [hive-agent.loop.transcript.handlers :as th]
            [hive-agent.loop.transcript.store :as store]
            [hive-agent.loop.transcript.jsonl-writer :as jsonl]
            [hive-agent.loop.transcript.datalevin-store :as dl]
            [hive-agent.loop.transcript.store-property-test :as suite]
            [hive-agent.test-support :refer [cleanup-store!]]))

;; =============================================================================
;; Stub kit
;; =============================================================================

(def stub-decorators
  "Named stub decorators the trifecta cases refer to by keyword."
  {:pass       (fn [_] (r/ok nil))
   :wrap       (fn [{:keys [store]}] (r/ok [:wrapped store]))
   :refuse     (fn [_] (r/err :enclave/not-a-member {}))
   :throw      (fn [_] (throw (ex-info "decorator blew up" {})))
   :non-result (fn [_] 42)})

(defn fold
  "Trifecta subject: apply the named stub decorators, in order, to :store."
  [{:keys [decs store]}]
  (d/apply-store-decorators
   (mapv (fn [k] [k (stub-decorators k)]) decs)
   {:agent-id "agent-t" :store store}))

(defn- oracle
  "Independent model of the fold."
  [{:keys [decs store]}]
  (reduce (fn [acc k]
            (case k
              :pass acc
              :wrap (r/ok [:wrapped (:ok acc)])
              (reduced (r/err :transcript/decorator-refused
                              {:decorator k :agent-id "agent-t"
                               :cause (case k
                                        :refuse :enclave/not-a-member
                                        :throw :transcript/decorator-threw
                                        :non-result :transcript/decorator-non-result)}))))
          (r/ok store)
          decs))

(def cases
  {:empty            {:decs [] :store "s"}
   :pass-through     {:decs [:pass :pass] :store "s"}
   :wrap             {:decs [:wrap] :store "s"}
   :wrap-in-order    {:decs [:wrap :pass :wrap] :store "s"}
   :refuse           {:decs [:refuse] :store "s"}
   :refuse-after-wrap {:decs [:wrap :refuse :wrap] :store "s"}
   :throw-refuses    {:decs [:pass :throw] :store "s"}
   :non-result       {:decs [:non-result] :store "s"}})

(def gen-input
  (gen/let [decs (gen/vector (gen/elements (keys stub-decorators)) 0 6)]
    {:decs decs :store "s"}))

(defn- ignore-refusal [{:keys [decs] :as in}]
  (fold (assoc in :decs (filterv #{:pass :wrap} decs))))
(defn- reversed [{:keys [decs] :as in}]
  (fold (assoc in :decs (vec (reverse decs)))))
(defn- nil-replaces [{:keys [decs store]}]
  (r/ok (if (some #{:pass} decs) nil store)))

(deftrifecta apply-store-decorators
  hive-agent.loop.transcript.decorators-test/fold
  {:golden-path "test/golden/transcript/store-decorators.edn"
   :cases       cases
   :gen         gen-input
   :pred        (fn [out] (or (r/ok? out)
                              (= :transcript/decorator-refused (:error out))))
   :num-tests   200
   :mutations   [["ignore refusal" ignore-refusal]
                 ["reverse order" reversed]
                 ["nil replaces the store" nil-replaces]]})

(defspec fold-matches-oracle 300
  (prop/for-all [in gen-input]
    (= (oracle in) (fold in))))

(defspec refusal-stops-the-fold 200
  (prop/for-all [pre  (gen/vector (gen/elements [:pass :wrap]) 0 3)
                 post (gen/vector (gen/elements (keys stub-decorators)) 0 3)]
    (let [calls (atom [])
          decs  (mapv (fn [k] [k (fn [ctx] (swap! calls conj k)
                                   ((stub-decorators k) ctx))])
                      (concat pre [:refuse] post))]
      (d/apply-store-decorators decs {:agent-id "a" :store "s"})
      (= (vec (concat pre [:refuse])) @calls))))

;; =============================================================================
;; Registry
;; =============================================================================

(defn- isolate [f]
  (let [saved-decs (d/store-decorators)
        reg*       @(resolve 'hive-agent.loop.transcript.handlers/store-registry)
        saved-reg  @reg*]
    (try
      (doseq [id (d/list-store-decorators)] (d/unregister-store-decorator! id))
      (reset! reg* {})
      (f)
      (finally
        (doseq [id (d/list-store-decorators)] (d/unregister-store-decorator! id))
        (doseq [[id g] saved-decs] (d/register-store-decorator! id g))
        (reset! reg* saved-reg)))))

(use-fixtures :each isolate)

(deftest registry-is-ordered-and-open
  (d/register-store-decorator! :b (stub-decorators :pass))
  (d/register-store-decorator! :a (stub-decorators :wrap))
  (is (= [:b :a] (d/list-store-decorators)) "registration order, not key order")
  (d/register-store-decorator! :b (stub-decorators :wrap))
  (is (= [:b :a] (d/list-store-decorators)) "re-register replaces in place")
  (d/unregister-store-decorator! :b)
  (is (= [:a] (d/list-store-decorators))))

;; =============================================================================
;; Stub store + observer port
;; =============================================================================

(defrecord RecordingStore [label appended closed]
  store/ITranscriptStore
  (append-entry! [_ e] (swap! appended conj e) (r/ok e))
  (transcript-since [_ _] (r/ok []))
  (query-by-agent [_ _] (r/ok []))
  (query-by-time-range [_ _ _] (r/ok []))
  (fork-from-cursor [_ _] (r/err :transcript-store/unsupported {}))
  (close! [_] (reset! closed true) (r/ok {:closed? true})))

(defn- recording-store [label] (->RecordingStore label (atom []) (atom false)))

(defn- capture-events
  "Run f with an event observer installed; return the events emitted."
  [f]
  (let [seen (atom [])
        k    (keyword (str "dm-test-" (System/nanoTime)))]
    (dispatch/observe! k #(swap! seen conj %))
    (try (f) (finally (dispatch/unobserve! k)))
    @seen))

(def ^:private record-exchange! @#'hive-agent.loop.bb-agentic/record-exchange!)

(def ^:private canary "CANARY-dm-transcript-7f3a")

(defn- exchange! [agent-id]
  (record-exchange! (atom {:recorded-count 0}) agent-id "proj" 1
                    {:messages [{:role "user" :content canary}]}
                    {:content (str "reply " canary)}))

(defn- entry-events [events agent-id]
  (filter #(and (= :transcript/entry-recorded (first %))
                (= agent-id (:agent-id (second %))))
          events))

;; =============================================================================
;; Pass-through, wrap, refuse
;; =============================================================================

(deftest pass-through-decorator-keeps-the-store
  (let [agent-id (str "dm-pass-" (System/nanoTime))
        s        (recording-store :plain)]
    (d/register-store-decorator! :stub/pass (stub-decorators :pass))
    (is (identical? s (init/register-transcript-store! agent-id s)))
    (is (identical? s (th/get-store agent-id)))
    (th/handle-transcript-append! {:agent-id agent-id :turn 1 :role :user :content "x"})
    (is (= 1 (count @(:appended s))))))

(deftest wrap-decorator-is-what-records-see
  (let [agent-id (str "dm-wrap-" (System/nanoTime))
        inner    (recording-store :inner)
        outer    (recording-store :outer)]
    (d/register-store-decorator! :stub/wrap
                                 (fn [{:keys [store]}]
                                   (is (identical? inner store))
                                   (r/ok outer)))
    (is (identical? outer (init/register-transcript-store! agent-id inner)))
    (is (identical? outer (th/get-store agent-id)))
    (th/handle-transcript-append! {:agent-id agent-id :turn 1 :role :user :content "x"})
    (is (= 1 (count @(:appended outer))) "the wrapped store receives the entry")
    (is (empty? @(:appended inner)) "the plain store is bypassed")))

(deftest an-already-registered-store-is-what-the-loop-gets
  (let [agent-id (str "dm-prereg-" (System/nanoTime))
        inner    (recording-store :inner)
        outer    (recording-store :outer)
        later    (recording-store :later)]
    (d/register-store-decorator! :stub/wrap (fn [_] (r/ok outer)))
    (is (identical? outer (init/register-transcript-store! agent-id inner)))
    (is (identical? outer (init/register-transcript-store! agent-id later))
        "a second registration must hand back the decorated store, never its plain argument")))

(deftest refuse-registers-nothing-and-persists-nothing
  (let [agent-id (str "dm-refuse-" (System/nanoTime))
        plain    (recording-store :plain)
        jsonl-f  (io/file jsonl/transcript-dir (str agent-id ".jsonl"))]
    (d/register-store-decorator! :stub/refuse (stub-decorators :refuse))
    (try
      (testing "registration path refuses"
        (is (nil? (init/register-transcript-store! agent-id plain)))
        (is (nil? (th/get-store agent-id)))
        (is (d/refused? agent-id))
        (is (true? @(:closed plain)) "the plain store is closed, not leaked"))
      (testing "ensure-store never builds a store for a refused agent"
        (th/handle-transcript-ensure-store! {:agent-id agent-id})
        (is (nil? (th/get-store agent-id))))
      (testing "entry-recorded produces no append and no lazy create"
        (let [fx (th/handle-entry-recorded
                  {} [:transcript/entry-recorded {:agent-id agent-id :turn 1
                                                  :role :user :content canary}])]
          (is (not (contains? fx :transcript-append!)))
          (is (not (contains? fx :transcript-ensure-store!)))
          (is (not (contains? fx :dispatch)))
          (is (not (re-find (re-pattern canary) (pr-str fx))) "log carries no content")))
      (testing "record-exchange! emits nothing for the agent"
        (let [events (capture-events #(exchange! agent-id))]
          (is (empty? (entry-events events agent-id)))
          (is (not (re-find (re-pattern canary) (pr-str events))))))
      (testing "no JSONL file appears"
        (is (not (.exists jsonl-f))))
      (is (empty? @(:appended plain)))
      (finally
        (th/handle-transcript-close! {:agent-id agent-id})
        (.delete jsonl-f)))))

(deftest refusal-from-ensure-store-with-real-construction
  (let [agent-id (str "dm-refuse-real-" (System/nanoTime))
        jsonl-f  (io/file jsonl/transcript-dir (str agent-id ".jsonl"))]
    (d/register-store-decorator! :stub/refuse (stub-decorators :refuse))
    (try
      (th/handle-transcript-ensure-store! {:agent-id agent-id :project-id "dm-test"})
      (is (nil? (th/get-store agent-id)))
      (is (d/refused? agent-id))
      (is (empty? (entry-events (capture-events #(exchange! agent-id)) agent-id)))
      (is (not (.exists jsonl-f)))
      (finally
        (th/handle-transcript-close! {:agent-id agent-id})
        (cleanup-store! agent-id)))))

(deftest control-unrefused-agent-does-emit
  (let [agent-id (str "dm-control-" (System/nanoTime))]
    (is (seq (entry-events (capture-events #(exchange! agent-id)) agent-id))
        "without a refusal the same exchange IS emitted (the refusal test is not vacuous)")
    (th/handle-transcript-close! {:agent-id agent-id})
    (cleanup-store! agent-id)))

;; =============================================================================
;; Property suite against an identity-decorated store
;; =============================================================================

(defn- identity-decorated [make-fn]
  (fn [opts]
    (r/bind (make-fn opts)
            (fn [s]
              (d/apply-store-decorators
               [[:identity (fn [{:keys [store]}] (r/ok store))]]
               {:agent-id (:agent-id opts) :store s})))))

(deftest identity-decorated-stores-satisfy-contract
  (doseq [[impl make-fn] [[:jsonl-decorated jsonl/make-store]
                          [:datalevin-decorated dl/make-store]]]
    (let [res (suite/protocol-suite impl (identity-decorated make-fn))]
      (try
        (if (:skipped? res)
          (is (= :jsonl-decorated :never) (str impl " skipped: " (:reason res)))
          (do (is (:append-ok? res))
              (is (empty? (:violations res)) (str impl ": " (:violations res)))
              (is (contains? #{:forked :refused} (:fork-verdict res)))))
        (finally (cleanup-store! (:agent-id res)))))))
