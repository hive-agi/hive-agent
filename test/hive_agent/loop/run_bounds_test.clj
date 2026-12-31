;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.run-bounds-test
  "A run that continues another one holds the bounds of the first or less.

   The rows live in the host's own registry and every decision is the host's
   own (hive-mcp.agent.grant, the await tool, the :hive-agent-run resumer), so
   what is compared is the effective grant a tool call would be judged by."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.config :as config]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.grant :as grant]
            [hive-agent.loop.headless-adapter :as adapter]
            [hive-agent.loop.rate-limit-park :as rl-park]
            [hive-agent.tools.bridge :as bridge]
            [hive-mcp.agent.grant :as host-grant]
            [hive-mcp.agent.ling.spawn-store :as spawn-store]
            [hive-mcp.await.resumers.hive-agent-run :as resumer]
            [hive-mcp.tools.consolidated.await :as await-tool]
            [hive-spi.addon.headless :as headless]
            [hive-agent.swarm.ling-wave :as wave]
            [hive-agent.swarm.mcp-tool :as wave-tool]
            [hive-agent.tools.caller :as caller]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.budget.ledger :as ledger]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.sixth-sense.arm :as arm]
            [hive-agent.swarm.spawn-gate :as spawn-gate]
            [hive-mcp.multi.param-coerce :as param-coerce]
            [clojure.edn :as edn]))

(def ^:private limited {:tools ["memory:search" "hivemind" "swarm"] :may-spawn? false})

(def ^:private leading
  "As `limited`, for a ling that may start others."
  {:tools ["memory:search" "hivemind" "swarm"] :max-depth 5})

(def ^:private ^:dynamic *rows* nil)

(defn- row!
  "Register ling ID the way a spawn does: its row, then its AUTHORITY attributes."
  [id authority]
  (swap! *rows* conj id)
  (let [store (spawn-store/get-store)]
    (spawn-store/add-slave! store id {:status :working :depth 1 :cwd "/tmp"})
    (when (seq authority) (spawn-store/update-slave! store id authority))
    id))

(defn- drop-row! [id] (spawn-store/remove-slave! (spawn-store/get-store) id))

(def ^:private ^:dynamic *store* nil)

(use-fixtures :each
  (fn [f]
    (binding [*rows* (atom #{}) *store* (cp/memory-store)]
      (with-redefs [config/resolve-chat-point-store (let [s *store*] (fn [] s))]
        (try (f) (finally (run! drop-row! @*rows*)))))))

(defn- effective
  "What the host holds ling ID to: a full grant, or :unreadable."
  [id]
  (let [{:keys [grant unreadable]} (host-grant/authority host-grant/registry-get-slave id)]
    (if unreadable :unreadable (grant/normalize (grant/from-wire grant)))))

(defn- within? [id bounds]
  (let [e (effective id)]
    (and (map? e) (grant/subset? e (grant/from-wire bounds)))))

(defn- backend []
  (adapter/make-agentic-loop-backend
   (bba/make-bb-loop-factory {:provider (bb-provider/->echo [{:content "done"}])})
   :hive-agent #{:cap/multi-turn}))

(defn- run!!
  "Run ling ID to its end through the headless backend; its chat-point run id."
  ([id] (run!! id nil))
  ([id resume]
   (let [run-id (str "run-of-" id)]
     (headless/headless-spawn! (backend)
                               (cond-> {:id id :cwd "/tmp" :chat-run-id run-id}
                                 resume (assoc :resume resume))
                               {:task "work" :first-turn-grace-ms 0})
     (loop [n 100]
       (when (and (pos? n) (nil? (cp/tip-summary *store* run-id)))
         (Thread/sleep 20)
         (recur (dec n))))
     run-id)))

(defn- sent-args
  "The args the host's executor gets when ling ID calls TOOL with ARGS through
   its own tool bridge."
  [id tool args]
  (let [seen (atom nil)
        ctx  (assoc (bridge/make-context {:agent-id id :ling-id id :cwd "/tmp" :parent "coordinator:s1"})
                    :grant-refusal nil
                    :guard-decide (constantly nil)
                    :resolve-executor (fn [] (fn [_ a] (reset! seen a) {:success true :result "ok"})))]
    (bridge/execute-tool-call ctx {:id "c" :function {:name tool :arguments (json/write-str args)}})
    @seen))

(defn- host-owner
  "The owner the host records for the await create ARGS, which `multi` decodes by
   the schema of the await tool first."
  [args]
  (->> (param-coerce/coerce-params (:inputSchema await-tool/tool-def) args)
       :ok await-tool/create-request :ok :owner))

(defn- await-owner
  "The owner the host records for an await create that ling ID makes with ARGS
   through its own tool bridge."
  ([id args] (await-owner id "swarm" "await create" args))
  ([id tool command args]
   (host-owner (sent-args id tool (assoc args :command command)))))

(defn- woken-decision
  "What the host decides for the successor of OWNER: nobody known asks."
  [owner]
  (let [{:keys [parent grant]} (resumer/spawn-params (assoc owner :run-id "r") "aw" "go")]
    (host-grant/spawn-decision host-grant/registry-get-slave host-grant/domain "" parent grant)))

(defn- woken-within? [owner bounds]
  (let [d (woken-decision owner)]
    (and (some? (:grant d)) (grant/subset? (grant/from-wire (:grant d)) (grant/from-wire bounds)))))

;; =============================================================================
;; Park: the owner of an await carries the bounds
;; =============================================================================

(deftest the-owner-of-an-await-carries-the-bounds-of-the-ling-that-parks
  (row! "rb-limited" {:slave/grant limited :slave/spawned-by "coordinator:s1"})
  (doseq [[shape args] {"flat"   {:owner_kind "hive-agent-run"}
                        "object" {:owner {:kind "hive-agent-run"}}
                        "colon"  {:owner {:kind ":hive-agent-run"}}}]
    (testing shape
      (let [owner (await-owner "rb-limited" args)]
        (is (woken-within? owner limited))
        (is (= "coordinator:s1" (:spawned-by owner)))))))

(deftest what-the-ling-writes-on-the-owner-can-only-narrow
  (row! "rb-limited" {:slave/grant limited :slave/spawned-by "coordinator:s1"})
  (testing "a wider grant is cut to its own"
    (doseq [args [{:owner_kind "hive-agent-run" :grant {:tools "all" :may_spawn true}}
                  {:owner {:kind "hive-agent-run" :grant {:tools "all" :may_spawn true} :spawned_by "coordinator:x"}}]]
      (let [owner (await-owner "rb-limited" args)]
        (is (woken-within? owner limited))
        (is (= "coordinator:s1" (:spawned-by owner)) "the spawner is the recorded one"))))
  (testing "a smaller one stays as written"
    (is (woken-within? (await-owner "rb-limited" {:owner_kind "hive-agent-run" :grant {:tools ["memory:search"]}})
                       {:tools ["memory:search"] :may-spawn? false})))
  (testing "an owner that names another ling, or another command word, is bounded as well"
    (is (woken-within? (await-owner "rb-limited" {:owner {:kind "hive-agent-run" :ling_id "someone"}}) limited))
    (is (woken-within? (await-owner "rb-limited" "swarm" "create" {:owner_kind "hive-agent-run"}) limited))))

(deftest an-owner-inside-another-call-is-bounded-as-well
  (row! "rb-limited" {:slave/grant limited :slave/spawned-by "coordinator:s1"})
  (let [owner    {:kind "hive-agent-run" :cwd "/tmp" :ling_id "ops" :model "m"}
        op       {:id "o1" :tool "swarm" :command "await create" :prompt "x" :owner owner}
        multi    (fn [args] (sent-args "rb-limited" "multi" args))
        held?    (fn [args] (let [o (host-owner args)]
                              (and (= "/tmp" (:cwd o)) (woken-within? o limited))))
        first-op (comp first :operations)]
    (testing "an operation of a batch"
      (is (held? (first-op (multi {:operations [op]}))))
      (is (held? (first-op (multi {:operations [(-> op (dissoc :owner) (assoc :owner_kind "hive-agent-run" :cwd "/tmp"))]})))
          "with flat owner params")
      (is (held? (first-op (multi {:operations [(assoc op :owner (json/write-str owner))]})))
          "with its owner as JSON text")
      (is (held? (first-op (first-op (multi {:operations [{:id "m" :tool "multi" :operations [op]}]}))))
          "of a batch inside a batch")
      (is (held? (first-op (multi {:operations (json/write-str [op])})))
          "of a batch given as JSON text"))
    (testing "an owner given as JSON text"
      (let [text (json/write-str (assoc owner ":grant" {:tools "all"} "spawned_by" "coordinator:x"))]
        (is (held? (multi {:tool "swarm" :command "await create" :id "aw-txt" :prompt "x" :owner text})))
        (is (held? (sent-args "rb-limited" "swarm" {:command "await create" :owner text}))))
      (is (held? (multi {:tool "swarm" :command "await create"
                         :owner "{\"kind\": \"journal\", \":kind\": \"hive-agent-run\", \"cwd\": \"/tmp\"}"}))
          "that spells its kind twice")
      (is (held? (dissoc (multi {:tool "swarm" :command "await create" :owner_kind "hive-agent-run" :cwd "/tmp"
                                 :owner {:kind "journal"}})
                         :owner))
          "and flat params beside an owner of another kind"))
    (testing "an owner that only an earlier operation would supply is not handed on"
      (is (nil? (:owner (first-op (multi {:operations [(assoc op :owner "$ref:o0.data.owner")]})))))
      (is (nil? (:operations (first-op (multi {:operations [{:id "m" :tool "multi" :operations "$ref:o0.data"}]})))))
      (is (held? (first-op (multi {:operations [(assoc-in op [:owner :kind] "$ref:o0.data.kind")]})))
          "and one whose kind is supplied so is bounded"))
    (testing "any other operation is handed on as written"
      (let [other {:id "o2" :tool "memory" :command "finding" :owner "someone" :parent "p"}]
        (is (= [other] (:operations (multi {:operations [other]}))))
        (is (= other (second (:operations (multi {:operations [op other]})))))))))

(deftest a-ling-cannot-place-its-successor-nearer-to-the-root
  (let [deepest {:tools "all" :may-spawn? true :max-depth 3}
        placed  (fn [id args]
                  (let [{:keys [depth grant]} (woken-decision (await-owner id args))
                        successor (str id "-wg1")]
                    (row! successor {:slave/grant grant :slave/spawned-by id :slave/depth depth})
                    {:depth  depth
                     :child? (nil? (:refused (host-grant/spawn-decision host-grant/registry-get-slave
                                                                        host-grant/domain successor nil nil)))}))]
    (row! "rb-mid" {:slave/grant deepest :slave/spawned-by "coordinator:s1" :slave/depth 2})
    (row! "rb-deep" {:slave/grant deepest :slave/spawned-by "rb-mid" :slave/depth 3})
    (doseq [[shape args] {"object"      {:owner {:kind "hive-agent-run" :parent "coordinator:s1"}}
                          "flat"        {:owner_kind "hive-agent-run" :parent "coordinator:s1"}
                          "not written" {:owner_kind "hive-agent-run"}}]
      (testing shape
        (is (= {:depth 3 :child? false} (placed "rb-deep" args)))
        (is (= "rb-mid" (:parent (await-owner "rb-deep" args))))))
    (testing "a ling that nobody known asked for keeps the parent its row records"
      (row! "rb-rootless" {:slave/grant deepest :slave/spawned-by "" :slave/parent "rb-mid" :slave/depth 3})
      (is (= {:depth 3 :child? false}
             (placed "rb-rootless" {:owner_kind "hive-agent-run" :parent "coordinator:s1"}))))
    (testing "a rate-limit park as well"
      (let [seen (atom nil)]
        (bba/failed-call-exit
         {:agent-id "rb-deep" :cwd "/tmp" :parent-id "coordinator:s1" :clock (constantly 1000)
          :chat-point {:store *store* :run-id "none"}
          :rate-limit-awaiter-create (fn [req] (reset! seen req) {:id "aw"})}
         {:status 429} {:turns 1})
        (is (= "rb-mid" (get-in @seen [:owner :parent])))))
    (testing "a ling without a limit names the parent it likes"
      (row! "rb-free" {:slave/unrestricted? true :slave/spawned-by "coordinator:s1"})
      (is (= "coordinator:s2" (:parent (await-owner "rb-free" {:owner_kind "hive-agent-run"
                                                               :parent "coordinator:s2"})))))))

(deftest a-ling-whose-spawner-has-ended-keeps-its-bounds-on-the-owner
  (row! "rb-lead" {:slave/grant limited :slave/spawned-by "coordinator:s1"})
  (testing "its own row holds the grant"
    (row! "rb-kid" {:slave/grant limited :slave/spawned-by "rb-lead"})
    (drop-row! "rb-lead")
    (is (woken-within? (await-owner "rb-kid" {:owner_kind "hive-agent-run"}) limited)))
  (testing "nothing says what it holds: the owner holds nothing"
    (row! "rb-lost" {:slave/spawned-by "rb-lead"})
    (is (woken-within? (await-owner "rb-lost" {:owner_kind "hive-agent-run"}) host-grant/no-authority))))

(deftest an-unrestricted-ling-and-a-coordinator-park-as-before
  (row! "rb-free" {:slave/unrestricted? true :slave/spawned-by "coordinator:s1"})
  (doseq [id ["rb-free" "coordinator:s9"]]
    (is (nil? (:grant (await-owner id {:owner_kind "hive-agent-run"}))) id)
    (let [answer (woken-decision (await-owner id {:owner_kind "hive-agent-run"}))]
      (is (= {:grant nil :depth 1} (select-keys answer [:grant :depth])) id)))
  (testing "it may still hand its successor less"
    (is (woken-within? (await-owner "rb-free" {:owner_kind "hive-agent-run" :grant limited}) limited)))
  (testing "another kind of owner carries no bounds"
    (row! "rb-limited" {:slave/grant limited :slave/spawned-by "coordinator:s1"})
    (is (nil? (:grant (await-owner "rb-limited" {:owner_kind "journal"}))))))

(deftest a-rate-limit-park-carries-the-bounds
  (row! "rb-limited" {:slave/grant limited :slave/spawned-by "coordinator:s1"})
  (row! "rb-free" {:slave/unrestricted? true :slave/spawned-by "coordinator:s1"})
  (let [owner-of (fn [id]
                   (let [seen (atom nil)]
                     (bba/failed-call-exit
                      {:agent-id id :cwd "/tmp" :parent-id "coordinator:s1" :clock (constantly 1000)
                       :chat-point {:store *store* :run-id "none"}
                       :rate-limit-awaiter-create (fn [req] (reset! seen req) {:id "aw"})}
                      {:status 429} {:turns 1})
                     (:owner @seen)))]
    (is (woken-within? (owner-of "rb-limited") limited))
    (is (= "coordinator:s1" (:spawned-by (owner-of "rb-limited"))))
    (is (nil? (:grant (owner-of "rb-free")))))
  (is (= {:tools []} (get-in (rl-park/park-request {:decision :park :until 1 :wait-ms 1 :why :exhausted} {}
                                                   {:agent-id "a" :cwd "/tmp" :grant {:tools []}})
                             [:owner :grant]))))

;; =============================================================================
;; Resume: whoever starts it, the successor holds the recorded bounds or less
;; =============================================================================

(deftest a-continued-run-holds-the-bounds-of-the-first
  (row! "rb-limited" {:slave/grant limited :slave/spawned-by "coordinator:s1"})
  (let [run-id (run!! "rb-limited")]
    (testing "a wake nobody is known to ask for, which the host reads as no grant"
      (row! "rb-limited-wg1" {:slave/unrestricted? true :slave/spawned-by ""})
      (run!! "rb-limited-wg1" {:run-id run-id})
      (is (within? "rb-limited-wg1" limited)))
    (testing "the first ling's row is gone, as after a restart"
      (drop-row! "rb-limited")
      (row! "rb-limited-wg2" {:slave/unrestricted? true :slave/spawned-by ""})
      (run!! "rb-limited-wg2" {:run-id run-id})
      (is (within? "rb-limited-wg2" limited)))
    (testing "a coordinator that resumes it by hand"
      (row! "rb-limited-r1" {:slave/unrestricted? true :slave/spawned-by "coordinator:s1"})
      (let [next-run (run!! "rb-limited-r1" {:run-id run-id})]
        (is (within? "rb-limited-r1" limited))
        (testing "and the run after that one"
          (row! "rb-limited-r2" {:slave/unrestricted? true :slave/spawned-by "coordinator:s1"})
          (run!! "rb-limited-r2" {:run-id next-run})
          (is (within? "rb-limited-r2" limited)))))
    (testing "a successor that was given less keeps less"
      (let [less {:tools ["memory:search"] :may-spawn? false}]
        (row! "rb-limited-r3" {:slave/grant less :slave/spawned-by "coordinator:s1"})
        (run!! "rb-limited-r3" {:run-id run-id})
        (is (within? "rb-limited-r3" less))))))

(deftest a-run-that-recorded-no-bounds-is-not-continued-unbounded
  (cp/put-run! *store* {:run/id "old" :run/task "t" :run/meta {:agent-id "rb-old"}})
  (cp/append-messages! *store* "old" (cp/stamp 0 1 [{:role "user" :content "t"} {:role "assistant" :content "a"}]))
  (testing "a wake is refused, and the refusal says what to do"
    (row! "rb-old-wg1" {:slave/unrestricted? true :slave/spawned-by ""})
    (let [e (try (run!! "rb-old-wg1" {:run-id "old"}) nil (catch clojure.lang.ExceptionInfo e e))]
      (is (= :run-bounds/unrecorded (:error (ex-data e))))
      (is (str/includes? (str (some-> e ex-message)) "grant"))
      (is (nil? (cp/get-run *store* "run-of-rb-old-wg1")) "no run was started")))
  (testing "a coordinator session that names the grant itself continues it with that one"
    (row! "rb-old-r1" {:slave/grant limited :slave/spawned-by "coordinator:s1"})
    (run!! "rb-old-r1" {:run-id "old"})
    (is (within? "rb-old-r1" limited)))
  (testing "a ling cannot vouch for it"
    (row! "rb-old-r2" {:slave/grant limited :slave/spawned-by "rb-lead"})
    (is (thrown? clojure.lang.ExceptionInfo (run!! "rb-old-r2" {:run-id "old"})))))

(defn- old-run!
  "A stored run RUN-ID with one answered turn and run META."
  [run-id meta]
  (cp/put-run! *store* {:run/id run-id :run/task "t" :run/meta (merge {:agent-id "rb-old"} meta)})
  (cp/append-messages! *store* run-id
                       (cp/stamp 0 1 [{:role "user" :content "t"} {:role "assistant" :content "a"}]))
  run-id)

(deftest a-refused-wake-takes-no-place-from-its-coordinator
  (old-run! "old" {})
  (let [parent  "coordinator:rbf1"
        rows    (spawn-store/get-store)
        attempt (fn [n]
                  ;; the host writes the row, then asks the backend
                  (let [id (str "rb-parked-wg1" (when (> n 1) (str "a" n)))]
                    (swap! *rows* conj id)
                    (spawn-store/ensure-coordinator-session! rows parent)
                    (spawn-store/add-slave! rows id {:status :working :depth 1 :parent parent :cwd "/tmp"})
                    (spawn-store/update-slave! rows id {:slave/unrestricted? true :slave/spawned-by ""})
                    (is (thrown? clojure.lang.ExceptionInfo (run!! id {:run-id "old"})))
                    (host-grant/registry-get-slave id)))]
    (swap! *rows* conj parent)
    (is (every? nil? (mapv attempt (range 1 11))) "no row is left")
    (binding [spawn-gate/*limits*    (constantly {:max-depth 3 :max-children 6})
              spawn-gate/*queue-on?* (constantly false)]
      (is (nil? (spawn-gate/depth-and-fanout-refusal :spawn {:type "ling" :name "rb-next" :parent parent}))
          "the coordinator's next spawn is permitted"))))

(deftest the-refusal-says-who-can-continue-the-run
  (old-run! "old" {})
  (row! "rb-old-wg1" {:slave/grant limited :slave/spawned-by ""})
  (let [text (try (run!! "rb-old-wg1" {:run-id "old"}) "" (catch clojure.lang.ExceptionInfo e (ex-message e)))]
    (is (str/includes? text "coordinator session"))
    (is (str/includes? text "coordinator:<id>"))))

(deftest damaged-bounds-count-as-unrecorded
  (doseq [[i bounds] (map-indexed vector ["x" {:grant false} {:grant "none"} {:grant {}} {:grant {:toolz ["bash"]}}
                                          {:grant {:tools nil}} {:grant {:tools ["a"] :max-depth "3"}}
                                          {:grant {1 2}} {:spawned-by "coordinator:s1"}])]
    (testing (pr-str bounds)
      (let [run-id (old-run! (str "damaged-" i) {:bounds bounds})
            wake   (row! (str "rb-damaged-" i) {:slave/unrestricted? true :slave/spawned-by ""})
            named  (row! (str "rb-named-" i) {:slave/grant limited :slave/spawned-by "coordinator:s1"})]
        (is (= :run-bounds/unrecorded
               (try (run!! wake {:run-id run-id}) :started
                    (catch Exception e (:error (ex-data e) (class e))))))
        (is (= :started
               (try (run!! named {:run-id run-id}) :started
                    (catch Exception e (:error (ex-data e) (class e)))))
            "a coordinator session that names a grant continues it")
        (is (within? named limited))))))

(deftest the-answer-of-a-resume-names-the-bounds-that-are-held
  (let [parent "coordinator:rbf4"
        answer (fn [] (edn/read-string (arm/spawn-block {:tool-name "agent" :cues #{"spawn"} :caller-id parent})))
        lease! (fn [id]
                 (let [b* (atom (assoc (budget/initial {:max-turns 80})
                                       :time (tb/lease (System/currentTimeMillis) 60000)))]
                   (ledger/register! id {:parent-id parent :budget* b*})
                   #(ledger/deregister! id b*)))]
    (row! "rb-limited" {:slave/grant limited :slave/spawned-by parent})
    (let [run-id (run!! "rb-limited")]
      (row! "rb-limited-r1" {:slave/grant {:tools "all"} :slave/spawned-by parent})
      (run!! "rb-limited-r1" {:run-id run-id})
      (row! "rb-free" {:slave/unrestricted? true :slave/spawned-by parent})
      (let [ends (mapv lease! ["rb-limited-r1" "rb-free"])]
        (try
          (is (= {"rb-limited-r1" {:tools ["hivemind" "memory:search" "swarm"] :may-spawn? false}}
                 (:held-grant (answer)))
              "only what is limited, and only of a ling that is")
          (finally (run! #(%) ends)))))
    (is (not (contains? (answer) :held-grant)))))

(deftest an-unrestricted-run-is-continued-as-before
  (row! "rb-free" {:slave/unrestricted? true :slave/spawned-by "coordinator:s1"})
  (let [run-id (run!! "rb-free")]
    (row! "rb-free-wg1" {:slave/unrestricted? true :slave/spawned-by ""})
    (run!! "rb-free-wg1" {:run-id run-id})
    (is (= grant/unrestricted (effective "rb-free-wg1")))
    (testing "a limited ling that continues it stays limited"
      (row! "rb-limited" {:slave/grant limited :slave/spawned-by "coordinator:s1"})
      (run!! "rb-limited" {:run-id run-id})
      (is (within? "rb-limited" limited)))))

(defn- member-of-a-wave-by
  "Dispatch a wave of one with PARAMS while ling CALLER's tool call runs (nil:
   no ling's); the member's id."
  [caller params]
  (let [idle (reify headless/IHeadlessBackend
               (headless-id [_] :idle)
               (headless-spawn! [_ ctx _] (:id ctx))
               (headless-dispatch! [_ _ _] true)
               (headless-status [_ _ _] nil)
               (headless-kill! [_ ctx] {:killed? true :id (:id ctx)})
               (headless-interrupt! [_ _] nil))
        w    (wave/->ling-wave idle)
        inst @#'wave-tool/wave-instance
        was  @inst]
    (try
      (reset! inst w)
      (binding [caller/*ling-id* caller]
        (wave-tool/handle-dispatch (merge {:task "t" :providers [{:provider "openrouter" :model "m"}]} params)))
      (let [[wave-id {:keys [members]}] (first @(:registry-atom w))
            id (:ling-id (first members))]
        (swap! *rows* conj wave-id id)
        id)
      (finally (reset! inst was) (wave/dispose! w)))))

(deftest the-members-of-a-wave-that-a-ling-starts-hold-its-bounds
  (row! "rb-lead" {:slave/grant leading :slave/spawned-by "coordinator:s1"})
  (row! "rb-limited" {:slave/grant limited :slave/spawned-by "coordinator:s1"})
  (row! "rb-free" {:slave/unrestricted? true :slave/spawned-by "coordinator:s1"})
  (testing "the ling whose call runs is the spawner, whatever the call says"
    (doseq [params [{} {:_caller_id "coordinator:x"}]]
      (is (within? (member-of-a-wave-by "rb-lead" params) leading))))
  (testing "a ling that may not spawn starts no wave, nor one that sits too deep"
    (row! "rb-deep" {:slave/grant {:max-depth 1} :slave/spawned-by "coordinator:s1"})
    (is (nil? (member-of-a-wave-by "rb-limited" {})))
    (is (nil? (member-of-a-wave-by "rb-deep" {}))))
  (testing "a coordinator's wave is as before"
    (is (= grant/unrestricted (effective (member-of-a-wave-by nil {:_caller_id "coordinator:s1"})))))
  (testing "the row says it, so a member outlives the ling that started the wave"
    (let [held (member-of-a-wave-by "rb-lead" {})
          free (member-of-a-wave-by "rb-free" {})]
      (drop-row! "rb-lead")
      (drop-row! "rb-free")
      (is (within? held leading))
      (is (= grant/unrestricted (effective free))))))

(deftest a-wave-without-a-spawner-escalates-with-what-its-member-has
  (let [spent (fn [member]
                (:resume (wave/escalation-continuation
                          {:ling-id member :turn-budget {:initial 2}}
                          {:termination :max-turns
                           :result {:budget {:escalate-to "m2" :hard-cap 9 :used 2 :granted 2}
                                    :chat-point {:run-id (run!! member) :resumable? true}}})))
        start (fn [id resume]
                (try (run!! id resume) :started
                     (catch clojure.lang.ExceptionInfo e (:error (ex-data e)))))]
    (testing "a member whose row names no spawner is continued, and its successor reads as it does"
      (row! "rb-wave-m0" {})
      (let [resume (spent "rb-wave-m0")]
        (is (not (contains? (:run/meta (cp/get-run *store* "run-of-rb-wave-m0")) :bounds)))
        (row! "rb-wave-m0-e1" {})
        (is (= :started (start "rb-wave-m0-e1" resume)))
        (is (= (effective "rb-wave-m0") (effective "rb-wave-m0-e1")))))
    (testing "a member that is limited by now has a limited successor"
      (row! "rb-wave-m1" {})
      (let [resume (spent "rb-wave-m1")]
        (row! "rb-wave-m1" {:slave/grant limited})
        (row! "rb-wave-m1-e1" {})
        (is (= :started (start "rb-wave-m1-e1" resume)))
        (is (within? "rb-wave-m1-e1" limited))))
    (testing "without the row of the member nothing says what it has"
      (row! "rb-wave-m2" {})
      (let [resume (spent "rb-wave-m2")]
        (drop-row! "rb-wave-m2")
        (row! "rb-wave-m2-e1" {})
        (is (= :run-bounds/unrecorded (start "rb-wave-m2-e1" resume)))))
    (testing "the run of another ling is not the member's"
      (row! "rb-wave-m3" {})
      (row! "rb-other" {})
      (let [resume (assoc (spent "rb-wave-m3") :run-id (run!! "rb-other"))]
        (row! "rb-wave-m3-e1" {})
        (is (= :run-bounds/unrecorded (start "rb-wave-m3-e1" resume)))))
    (testing "any other resume of such a run is refused as before"
      (row! "rb-wave-m0-r1" {})
      (is (= :run-bounds/unrecorded (start "rb-wave-m0-r1" {:run-id "run-of-rb-wave-m0"}))))))

(deftest an-escalated-member-is-continued-within-the-bounds-of-the-first
  (row! "rb-lead" {:slave/grant leading :slave/spawned-by "coordinator:s1"})
  (let [escalated (fn [member]
                    (let [next (wave/escalation-continuation
                                {:ling-id member :turn-budget {:initial 2}}
                                {:termination :max-turns
                                 :result {:budget {:escalate-to "m2" :hard-cap 9 :used 2 :granted 2}
                                          :chat-point {:run-id (run!! member) :resumable? true}}})]
                      ;; a row that says nothing of a limit, as a host may write it
                      (row! (:ling-id next) {:slave/unrestricted? true :slave/spawned-by "coordinator:s1"})
                      (run!! (:ling-id next) (:resume next))
                      (:ling-id next)))]
    (is (within? (escalated (member-of-a-wave-by "rb-lead" {})) leading))
    (is (= grant/unrestricted
           (effective (escalated (member-of-a-wave-by nil {:_caller_id "coordinator:s1"})))))))
