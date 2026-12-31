(ns hive-agent.loop.park-lineage-test
  "A resumed ling can park again.

   an earlier bug report: a ling parked once, was woken and
   resumed as <id>-w-<awaiter 8>-<n>, created its next awaiter, and every
   park was then refused with \"belongs to another ling\". The awaiter named
   the ling's ORIGINAL id (a brief's ling_id, or the id the ling remembered),
   or only its run id. The park check compared that owner with the
   successor's current id, exactly.

   Driven end to end through the real loop factory, the real chat-point
   store and the real park tool. The host's await registry is a fake that
   keeps awaiters in an atom, plugged in through the ToolContext's
   :awaiter-lookup seam. No var is redefined."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.park-owner :as po]
            [hive-agent.tools.bridge :as bridge]
            [hive-mcp.agent.ling.spawn-store :as spawn-store]))

;; =============================================================================
;; A fake await registry
;; =============================================================================

(defn- fake-registry [] (atom {}))

(defn- create!
  "A :pending awaiter `id` owned by `owner` (a hive-agent-run owner map)."
  [reg id owner]
  (swap! reg assoc id {:id id :status :pending :owner (assoc owner :kind :hive-agent-run)}))

(defn- wake!
  "The awaiter was armed by the park and fired: it is no longer :pending."
  [reg id]
  (swap! reg assoc-in [id :status] :woken))

(defn- lookup-of [reg] (fn [id] (get @reg id)))

;; =============================================================================
;; One run of a ling: it calls park once and ends
;; =============================================================================

(defn- park-call [awaiter-id]
  {:tool_calls [{:id (str "p-" awaiter-id) :type "function"
                 :function {:name "park"
                            :arguments (json/write-str {:awaiter_id awaiter-id})}}]})

(defn- run-ling!
  "Run ling `ling-id` (a resume of `resume-run` when given) whose model
   parks on `awaiter-id`, then gives up if the park is refused. The ling has a
   registry row while it runs, as a spawned one does. Answers the run's result."
  [store reg ling-id awaiter-id resume-run]
  (let [rows (spawn-store/get-store)
        loop ((bba/make-bb-loop-factory
               {:provider (bb-provider/->echo [(park-call awaiter-id)
                                               {:content "gave up: could not park"}])})
              ling-id
              (cond-> {:task "wait for CI" :chat-point-store store :stall-ms 0 :max-turns 10
                       :tool-preset "default" :awaiter-lookup (lookup-of reg)
                       :shout-fn (fn [_ _ _] nil)}
                resume-run (assoc :resume {:run-id resume-run :prompt "CI moved"})))]
    (spawn-store/add-slave! rows ling-id {:status :working :depth 1})
    (try
      (agentic/start! loop {})
      (agentic/collect-response! loop {:timeout-ms 10000})
      (finally (spawn-store/remove-slave! rows ling-id)))))

(defn- parked? [result] (= :outcome/parked (:outcome-variant result)))

(deftest park-wake-resumed-successor-parks-again-wake
  (let [store (cp/memory-store)
        reg   (fake-registry)]
    (testing "1. the original ling parks on the awaiter it created"
      (create! reg "1111aaaa-0001" {:ling-id "lander" :cwd "/tmp"})
      (let [r1 (run-ling! store reg "lander" "1111aaaa-0001" nil)]
        (is (parked? r1))
        (wake! reg "1111aaaa-0001")
        (testing "2. woken: the successor resumes the run under its new name"
          (let [succ "lander-w-1111aaaa-1"
                run1 (get-in r1 [:chat-point :run-id])]
            (testing "3. it creates its next awaiter, naming the ORIGINAL ling id"
              (create! reg "2222bbbb-0002" {:ling-id "lander" :cwd "/tmp"})
              (let [r2 (run-ling! store reg succ "2222bbbb-0002" run1)]
                (is (parked? r2) "the second park is accepted")
                (wake! reg "2222bbbb-0002")
                (testing "4. a third generation parks on an awaiter naming only a run of its lineage"
                  (create! reg "3333cccc-0003" {:run-id run1 :cwd "/tmp"})
                  (let [r3 (run-ling! store reg (str succ "-w-2222bbbb-1") "3333cccc-0003"
                                      (get-in r2 [:chat-point :run-id]))]
                    (is (parked? r3))
                    (wake! reg "3333cccc-0003")))))))))))

(deftest a-successor-still-cannot-park-on-another-lings-awaiter
  (let [store (cp/memory-store)
        reg   (fake-registry)]
    (create! reg "mine" {:ling-id "lander"})
    (let [r1 (run-ling! store reg "lander" "mine" nil)]
      (wake! reg "mine")
      (create! reg "theirs" {:ling-id "other-lander"})
      (create! reg "prefix" {:ling-id "land"})
      (create! reg "other-run" {:run-id "someone-elses-run"})
      (doseq [aw ["theirs" "prefix" "other-run"]]
        (is (not (parked? (run-ling! store reg "lander-w-mine-1" aw
                                     (get-in r1 [:chat-point :run-id]))))
            (str aw " is refused"))))))

;; =============================================================================
;; The pure owner check
;; =============================================================================

(deftest owns-reads-the-whole-lineage
  (let [who (po/lineage "a-w-1234abcd-1" "run-2" [{:run/id "run-1" :run/meta {:agent-id "a"}}])]
    (is (po/owns? who {:ling-id "a-w-1234abcd-1"}) "its current id")
    (is (po/owns? who {:ling-id "a"}) "the id it was resumed from")
    (is (po/owns? who {:run-id "run-1"}) "an ancestor run")
    (is (po/owns? who {:run-id "run-2"}) "its own run")
    (is (po/owns? "a-r2-w-1234abcd-3" {:ling-id "a"}) "resume names chain, store or not")
    (is (not (po/owns? who {:ling-id "b"})))
    (is (not (po/owns? who {:ling-id "a-w"})) "a prefix that is not a resume suffix")
    (is (not (po/owns? who {:run-id "run-9"})))
    (is (po/owns? who {}) "an unclaimed awaiter (no ling id, no run id) is the parker's")
    (is (not (po/owns? nil {})) "but never a caller with no id at all")
    (is (not (po/owns? "a" {:ling-id "a-w-1234abcd-1"})) "an ancestor never owns its successor's awaiter")))

(deftest an-await-create-is-owned-by-the-ling-as-it-is-now
  (let [who (po/lineage "a-w-1234abcd-1" "run-2" [{:run/id "run-1" :run/meta {:agent-id "a"}}])]
    (is (po/await-create? "swarm" {:command "await create"}))
    (is (po/await-create? "await" {"command" "create"}))
    (is (not (po/await-create? "swarm" {:command "await list"})))
    (is (= "a-w-1234abcd-1" (:ling_id (po/stamp-create-args {:command "await create"} who "/w")))
        "a missing ling_id is the current id")
    (is (= "/w" (:cwd (po/stamp-create-args {:command "await create"} who "/w"))))
    (is (= "a-w-1234abcd-1" (:ling_id (po/stamp-create-args {:ling_id "a"} who nil)))
        "the original id is rewritten to the current one, so the :parked arm matches")
    (is (= "a-w-1234abcd-1" (get-in (po/stamp-create-args {:owner {"kind" "hive-agent-run" "ling_id" "a"}} who nil)
                                    [:owner :ling-id])))
    (is (= "b" (:ling_id (po/stamp-create-args {:ling_id "b"} who nil)))
        "another ling's id is left alone")
    (is (= {:command "await create"} (po/stamp-create-args {:command "await create"} nil "/w"))
        "a caller with no ling id is not a ling")))

(deftest a-successor-keeps-the-parked-lings-model-provider-parent-and-project
  ;; an earlier bug report: the owner of an await create carried
  ;; only ling_id and cwd, so the successor the resumer spawned ran on the
  ;; default model with parent null.
  (let [who      (po/lineage "a" "run-1" nil)
        defaults {:model "claude-sonnet-4-6" :provider :anthropic :parent "coordinator:19da47f7"
                  :project-id "hive-agent"}]
    (testing "an owner object of kind hive-agent-run is filled"
      (let [o (:owner (po/stamp-create-args {:owner {"kind" "hive-agent-run"}} who "/w" defaults))]
        (is (= "claude-sonnet-4-6" (:model o)))
        (is (= "anthropic" (str (name (:provider o)))))
        (is (= "coordinator:19da47f7" (:parent o)))
        (is (= "hive-agent" (:project-id o)))))
    (testing "flat owner_kind params are filled under the MCP names"
      (let [a (po/stamp-create-args {:owner_kind "hive-agent-run"} who "/w" defaults)]
        (is (= "claude-sonnet-4-6" (:model a)))
        (is (= "coordinator:19da47f7" (:parent a)))
        (is (= "hive-agent" (:project_id a)))))
    (testing "what the ling wrote is never replaced"
      (let [o (:owner (po/stamp-create-args {:owner {:kind "hive-agent-run" :model "haiku" "parent" "p"}}
                                            who "/w" defaults))]
        (is (= "haiku" (:model o)))
        (is (= "p" (get o "parent")) "the ling's own spelling stays as written")
        (is (not (contains? o :parent)) "and is not shadowed by the run's parent"))
      (is (= "haiku" (:model (po/stamp-create-args {:owner_kind "hive-agent-run" :model "haiku"}
                                                   who "/w" defaults)))))
    (testing "another owner kind, or a bare create, gets none of them"
      (is (not (contains? (:owner (po/stamp-create-args {:owner {:kind "session"}} who "/w" defaults)) :model)))
      (is (not (contains? (po/stamp-create-args {:command "await create"} who "/w" defaults) :model))))
    (testing "blank or non-name defaults are not stamped; no defaults is the old behaviour"
      (is (not (contains? (:owner (po/stamp-create-args {:owner {:kind "hive-agent-run"}} who nil
                                                        {:model " " :provider {:id 1}}))
                          :model)))
      (is (not (contains? (:owner (po/stamp-create-args {:owner {:kind "hive-agent-run"}} who nil
                                                        {:model " " :provider {:id 1}}))
                          :provider)))
      (is (= (po/stamp-create-args {:owner_kind "hive-agent-run"} who "/w")
             (po/stamp-create-args {:owner_kind "hive-agent-run"} who "/w" nil))))))

(deftest the-tool-bridge-stamps-the-runs-config-on-an-await-create
  (let [seen (atom nil)
        ctx  (assoc (bridge/make-context {:agent-id "a" :ling-id "a" :cwd "/w"
                                          :model "claude-sonnet-4-6" :provider "anthropic"
                                          :parent "coordinator:1" :project-id "hive-agent"})
                    :grant-refusal nil
                    :guard-decide (constantly nil)
                    :resolve-executor (fn [] (fn [_tool args] (reset! seen args) {:success true :result "ok"})))
        _    (bridge/execute-tool-call
              ctx {:id "x" :function {:name "swarm"
                                      :arguments (json/write-str {:command "await create"
                                                                  :owner_kind "hive-agent-run"})}})]
    (is (= "claude-sonnet-4-6" (:model @seen)))
    (is (= "anthropic" (:provider @seen)))
    (is (= "coordinator:1" (:parent @seen)))
    (is (= "hive-agent" (:project_id @seen)))
    (is (= "a" (:ling_id @seen)))))

(deftest a-coordinator-parks-on-the-awaiter-it-created
  ;; Live repro 2026-11-21T23:42Z, bug 1af7fc61: coordinator:a0f8939d (a
  ;; Claude coordinator, not a ling) created an awaiter over MCP and its
  ;; park was refused with "belongs to another ling".
  (let [reg (fake-registry)
        coord "coordinator:a0f8939d"]
    (testing "created without ling_id (an MCP create from a coordinator injects none)"
      (create! reg "c-unclaimed" {:cwd "/home/alice/PP/bookstore"})
      (is (nil? (bridge/awaiter-refusal (lookup-of reg) coord "c-unclaimed"))))
    (testing "created naming the coordinator's own id"
      (create! reg "c-named" {:ling-id coord :cwd "/home/alice/PP/bookstore"})
      (is (nil? (bridge/awaiter-refusal (lookup-of reg) coord "c-named"))))
    (testing "through the park tool, with the coordinator as the ctx agent id (no ling id)"
      (create! reg "c-tool" {})
      (let [park* (atom nil)
            ctx   (bridge/make-context {:agent-id coord :park park*
                                        :awaiter-lookup (lookup-of reg)})
            out   (bridge/execute-tool-call
                   ctx {:id "c" :function {:name "park" :arguments "{\"awaiter_id\": \"c-tool\"}"}})]
        (is (re-find #"Parked on awaiter c-tool" (:content out)))
        (is (= "c-tool" (:awaiter-id @park*)))))
    (testing "another coordinator's named awaiter stays refused"
      (create! reg "c-other" {:ling-id "coordinator:523f4f08"})
      (is (re-find #"another ling" (bridge/awaiter-refusal (lookup-of reg) coord "c-other"))))))

(deftest the-refusal-names-the-current-id
  (let [reg (fake-registry)]
    (create! reg "x" {:ling-id "zed"})
    (is (re-find #"you are \"a\"" (bridge/awaiter-refusal (lookup-of reg) "a" "x")))
    (is (nil? (bridge/awaiter-refusal (lookup-of reg) "zed-r2" "x")))
    (is (re-find #"no await registry" (bridge/awaiter-refusal nil "zed" "x")))))

(deftest children-refusal-names-the-live-children
  ;; an earlier bug report: a sub-coordinator parked while its
  ;; live children ended, and nobody was listening.
  (is (nil? (po/children-refusal nil)))
  (is (nil? (po/children-refusal #{})))
  (is (nil? (po/children-refusal [" " nil])))
  (let [why (po/children-refusal #{"kid-b" "kid-a"})]
    (is (re-find #"2 live children \(kid-a, kid-b\)" why))
    (is (re-find #"collect" why)))
  (is (re-find #"1 live child \(" (po/children-refusal ["only"]))))

(deftest a-park-with-live-children-is-refused-and-the-run-goes-on
  (let [reg   (fake-registry)
        _     (create! reg "w1" {:ling-id "lead"})
        park* (atom nil)
        call  {:id "p" :function {:name "park" :arguments "{\"awaiter_id\": \"w1\"}"}}
        ctx   (fn [kids] (assoc (bridge/make-context {:agent-id "lead" :park park*
                                                      :awaiter-lookup (lookup-of reg)
                                                      :live-children-fn (fn [parent] (get kids parent))})
                                :grant-refusal nil))]
    (testing "a parker with a live child is refused, naming it; nothing is parked"
      (let [out (bridge/execute-tool-call (ctx {"lead" #{"kid-1"}}) call)]
        (is (re-find #"refused, you still have 1 live child \(kid-1\)" (:content out)))
        (is (nil? @park*))))
    (testing "children of someone else do not count"
      (let [out (bridge/execute-tool-call (ctx {"other" #{"kid-9"}}) call)]
        (is (re-find #"Parked on awaiter w1" (:content out)))
        (is (= "w1" (:awaiter-id @park*)))))
    (testing "a lookup that throws fails open"
      (reset! park* nil)
      (let [c   (assoc (ctx {}) :live-children-fn (fn [_] (throw (ex-info "registry down" {}))))
            out (bridge/execute-tool-call c call)]
        (is (re-find #"Parked on awaiter w1" (:content out)))))))

(deftest host-live-children-fails-open
  (is (= #{} (bridge/host-live-children nil)) "no parent id, no children")
  (is (set? (bridge/host-live-children "no-such-ling-anywhere"))
      "with or without a host registry the answer is a set, never a throw"))
