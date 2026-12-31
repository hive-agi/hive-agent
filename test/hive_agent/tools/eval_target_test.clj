(ns hive-agent.tools.eval-target-test
  "clojure_eval routing through the IEvalTarget port: a recording stub target,
   default vs explicit opt-in selection, refusal without a target, and the
   audit report every eval emits. Stubs arrive through the ToolContext; only
   the grant gate is left out by a fixture, because ling-1 is only a name."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-agent.sandbox.policy :as policy]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.eval-target :as et]
            [hive-agent.tools.nrepl-client :as nc]
            [hive-agent.test-support.ungated :as ungated]))

(clojure.test/use-fixtures :once ungated/without-grant-gate)

(defrecord RecordingTarget [kind calls answer]
  et/IEvalTarget
  (target-kind [_] kind)
  (location [_ ctx] (str "stub:" (:cwd ctx)))
  (eval! [_ ctx code]
    (swap! calls conj {:cwd (:cwd ctx) :code code})
    answer))

(defn- recording-target
  ([] (recording-target (r/ok "=> 3")))
  ([answer] (->RecordingTarget :project-nrepl (atom []) answer)))

(defn- call [ctx code]
  (:content (bridge/execute-tool-call ctx {:id "c1" :function {:name "clojure_eval"
                                                               :arguments {:code code}}})))

(defn- reports-into [sink]
  (fn [_ctx report] (swap! sink conj report)))

(deftest every-eval-goes-to-the-context-target-and-is-reported
  (let [target  (recording-target)
        reports (atom [])
        ctx     (bridge/make-context {:cwd "/work/proj" :agent-id "ling-1"
                                      :eval-target target
                                      :eval-report (reports-into reports)})]
    (let [out (call ctx "(+ 1 2)")]
      (is (str/includes? out "=> 3"))
      (is (str/starts-with? out "[clojure_eval target: project-nrepl - stub:/work/proj]")
          "the result names where the eval ran"))
    (is (= [{:cwd "/work/proj" :code "(+ 1 2)"}] @(:calls target)))
    (is (= [{:target :project-nrepl :location "stub:/work/proj" :ok? true :agent-id "ling-1"}]
           @reports))))

(deftest a-failing-target-is-an-error-naming-the-target
  (let [reports (atom [])
        ctx     (bridge/make-context {:cwd "/p"
                                      :eval-target (recording-target
                                                    (r/err :eval-target/eval-failed {:message "boom"}))
                                      :eval-report (reports-into reports)})
        out     (call ctx "(throw (ex-info \"x\" {}))")]
    (is (str/starts-with? out "Error: [clojure_eval target: project-nrepl"))
    (is (str/includes? out "boom"))
    (is (false? (:ok? (first @reports))))))

(deftest default-selection-never-picks-the-coordinator
  (testing "no setting -> the project nREPL"
    (is (= :project-nrepl (et/select-kind nil false)))
    (is (= :project-nrepl (et/target-kind (:eval-target (bridge/make-context {:cwd "/p"}))))))
  (testing "a sandboxed context always evaluates in cljw, even when coordinator is asked for"
    (is (= :cljw (et/select-kind :coordinator true)))
    (is (= :cljw (et/target-kind (:eval-target (bridge/make-context
                                                {:cwd "/tmp"
                                                 :sandbox (policy/resolve-policy true nil "/tmp")
                                                 :sandbox-runner (reify hive-agent.sandbox.port/ISandbox
                                                                   (available? [_] false)
                                                                   (exec! [_ _ _] nil))
                                                 :cljw "/opt/cljw"}))))))
  (testing "unknown settings resolve to no target rather than a fallback"
    (is (nil? (et/select-kind :jvm false)))
    (is (nil? (:eval-target (bridge/make-context {:cwd "/p" :eval-target "jvm"}))))))

(deftest coordinator-eval-is-only-an-explicit-opt-in
  (testing "keyword and string settings both name it"
    (is (= :coordinator (et/select-kind :coordinator false)))
    (is (= :coordinator (et/select-kind "coordinator" false))))
  (let [reports (atom [])
        ctx     (bridge/make-context {:cwd "/p" :eval-target :coordinator
                                      :eval-report (reports-into reports)})
        out     (call ctx "(+ 40 2)")]
    (is (str/starts-with? out "[clojure_eval target: coordinator"))
    (is (str/includes? out "=> 42"))
    (is (= :coordinator (:target (first @reports))))))

(deftest a-context-without-a-target-is-refused
  (let [reports (atom [])
        ctx     (assoc bridge/empty-context :eval-report (reports-into reports))]
    (let [out (call ctx "(System/exit 0)")]
      (is (str/starts-with? out "Error: refused"))
      (is (str/includes? out "never falls back to the coordinator JVM")))
    (is (= [{:target nil :location "none" :ok? false :agent-id nil}] @reports)))
  (testing "an unknown setting reaches the same refusal"
    (let [ctx (bridge/make-context {:cwd "/p" :eval-target :nonsense
                                    :eval-report (constantly nil)})]
      (is (str/starts-with? (call ctx "1") "Error: refused")))))

(defn- port-files
  "A port-file reader over a map of dir -> .nrepl-port text."
  [m]
  (fn [dir] (get m dir)))

(defn- ok-eval [seen]
  (constantly (fn [params] (swap! seen conj params)
                {:content [{:type "text" :text "=> :ok"}] :isError false})))

(deftest the-project-nrepl-adapter-routes-by-working-directory
  (let [seen   (atom [])
        target (et/->ProjectNreplTarget (ok-eval seen) (port-files {"/work/a" "7944\n"}))]
    (is (= (r/ok "[nREPL port 7944 from /work/a/.nrepl-port]\n=> :ok") (et/eval! target {:cwd "/work/a"} ":ok"))
        "the result names the port and where it came from")
    (is (= [{:code ":ok" :directory "/work/a" :port 7944 :port_source "/work/a/.nrepl-port"}] @seen)
        "the worktree's own .nrepl-port names the nREPL, passed with the directory")
    (testing "no working directory -> refusal, nothing sent"
      (is (= :eval-target/no-project-dir (:error (et/eval! target {:cwd nil} "1"))))
      (is (= 1 (count @seen))))
    (testing "an isError response is an err Result naming the port and its source"
      (let [t (et/->ProjectNreplTarget
               (constantly (constantly {:content [{:type "text" :text "Error: nope"}] :isError true}))
               (port-files {"/w" "7950"}))
            e (et/eval! t {:cwd "/w"} "1")]
        (is (= :eval-target/eval-failed (:error e)))
        (is (str/includes? (:message e) "port 7950 (from /w/.nrepl-port)"))))
    (testing "no cider port on the host -> refusal, never the coordinator"
      (let [r (et/eval! (et/->ProjectNreplTarget (constantly nil) (port-files {"/w" "7950"})) {:cwd "/w"} "1")]
        (is (= :eval-target/unavailable (:error r)))
        (is (str/includes? (:message r) "7950"))
        (is (str/includes? (:message r) "never falls back"))))))

(defrecord StubNreplClient [calls answer]
  nc/INreplClient
  (nrepl-eval! [_ port code _opts]
    (swap! calls conj {:port port :code code})
    answer))

(defn- stub-client
  "A direct nREPL client recording every eval into CALLS and answering ANSWER."
  ([calls] (stub-client calls (r/ok "=> :direct")))
  ([calls answer] (->StubNreplClient calls answer)))

(deftest the-port-is-resolved-per-call-argument-first
  (let [seen   (atom [])
        direct (atom [])
        target (assoc (et/->ProjectNreplTarget (ok-eval seen) (port-files {"/wt" "7946"}))
                      :nrepl-client (stub-client direct))]
    (et/eval! target {:cwd "/wt" :eval-port 7999} "1")
    (et/eval! target {:cwd "/wt"} "2")
    (is (= [{:port 7999 :code "1"}] @direct) "an argument wins for its own call only")
    (is (= [[7946 "/wt/.nrepl-port"]] (map (juxt :port :port_source) @seen))
        "the next call reads the worktree again")))

;; an earlier bug report: with Emacs absent, an explicit port still
;; went through the ICiderPort adapter (emacsclient) and failed. A port
;; argument now reaches its nREPL through the direct client; the editor's
;; eval and session listing serve only the calls without one.

(deftest an-explicit-port-goes-direct-never-through-the-editor
  (let [seen   (atom [])
        listed (atom 0)
        direct (atom [])
        t      (assoc (et/->ProjectNreplTarget (ok-eval seen) (port-files {"/wt" "7946"}))
                      :sessions-source (fn [] (fn [] (swap! listed inc) nil))
                      :nrepl-client (stub-client direct (r/ok "=> 3")))]
    (is (= (r/ok "[nREPL port 7941 from the port argument, direct client]\n=> 3")
           (et/eval! t {:cwd "/wt" :eval-port 7941} "(+ 1 2)")))
    (is (= [{:port 7941 :code "(+ 1 2)"}] @direct))
    (is (empty? @seen) "the editor's eval verb is never called")
    (is (zero? @listed) "nor its session listing")
    (testing "without a port argument the editor path is unchanged"
      (is (r/ok? (et/eval! t {:cwd "/wt"} "1")))
      (is (= 7946 (:port (first @seen))))
      (is (= 1 @listed))
      (is (= 1 (count @direct))))))

(deftest an-explicit-port-needs-no-cider-port-on-the-host
  (let [direct (atom [])
        t      (assoc (et/->ProjectNreplTarget (constantly nil) (port-files {}))
                      :nrepl-client (stub-client direct))]
    (is (r/ok? (et/eval! t {:cwd "/wt" :eval-port 7941} "1")))
    (is (= [{:port 7941 :code "1"}] @direct))))

;; The falsifier for an earlier bug report. The incumbent routed an
;; explicit port through the registered ICiderPort, whose adapter shells out to
;; emacsclient: with Emacs absent the eval threw "emacsclient not found" even
;; though the nREPL on that port was healthy. Here the editor verb throws
;; exactly that, and the eval must still return the direct client's value.

;; The falsifier for an earlier bug report. The incumbent routed an
;; explicit port through the registered ICiderPort, whose adapter shells out to
;; emacsclient: with Emacs absent the eval threw "emacsclient not found" even
;; though the nREPL on that port was healthy. Here the editor verb throws
;; exactly that, and the eval must still return the direct client's value.

(deftest an-explicit-port-survives-an-absent-editor
  (let [editor (atom [])
        direct (atom [])
        t      (assoc (et/->ProjectNreplTarget
                       ;; eval-fn-source: (fn [] -> (fn [params] ..)), the
                       ;; registered ICiderPort's verb with Emacs gone.
                       (constantly (fn [params]
                                     (swap! editor conj params)
                                     (throw (ex-info "emacsclient not found" {:params params}))))
                       (port-files {}))
                      :nrepl-client (stub-client direct (r/ok "=> 42")))]
    (let [out (et/eval! t {:cwd "/wt" :eval-port 7941} "(+ 40 2)")]
      (is (r/ok? out) (pr-str out))
      (is (str/includes? (str (:ok out)) "=> 42") "the direct client's value comes back")
      (is (str/includes? (str (:ok out)) "7941") "and the header names the port"))
    (is (= [{:port 7941 :code "(+ 40 2)"}] @direct)
        "the eval went through the NReplClient stub, on the routed port")
    (is (empty? @editor)
        "emacsclient is never called, so its absence cannot fail the eval")))

(deftest a-direct-failure-names-the-port-and-its-source
  (let [refused "connection refused on port 7941 (localhost:7941): no nREPL accepts connections there"
        t       (assoc (et/->ProjectNreplTarget (ok-eval (atom [])) (port-files {}))
                       :nrepl-client (stub-client (atom []) (r/err :eval-target/unreachable {:message refused})))
        e       (et/eval! t {:cwd "/wt" :eval-port 7941} "1")]
    (is (= :eval-target/unreachable (:error e)))
    (is (= (str "nREPL on port 7941 (from the port argument): " refused) (:message e))))
  (testing "a client that throws is an err, never an exception"
    (let [t (assoc (et/->ProjectNreplTarget (ok-eval (atom [])) (port-files {}))
                   :nrepl-client (reify nc/INreplClient
                                   (nrepl-eval! [_ _ _ _] (throw (ex-info "kaboom" {})))))
          e (et/eval! t {:cwd "/wt" :eval-port 7941} "1")]
      (is (= :eval-target/eval-failed (:error e)))
      (is (str/includes? (:message e) "kaboom")))))

(deftest no-port-anywhere-is-refused-and-names-the-order
  (let [seen   (atom [])
        target (et/->ProjectNreplTarget (ok-eval seen) (port-files {}))
        e      (et/eval! target {:cwd "/wt"} "1")]
    (is (= :eval-target/no-port (:error e)))
    (doseq [s ["/wt/.nrepl-port" "does not exist" "pass port" "Resolution order" "port argument"]]
      (is (str/includes? (:message e) s) s))
    (is (empty? @seen) "nothing is sent, so nothing can spawn")))

(deftest a-port-that-is-not-a-port-is-refused
  (let [seen (atom [])]
    (doseq [[files ctx] [[{"/wt" "junk"} {:cwd "/wt"}]
                         [{} {:cwd "/wt" :eval-port 0}]
                         [{} {:cwd "/wt" :eval-port "70000"}]]]
      (let [e (et/eval! (et/->ProjectNreplTarget (ok-eval seen) (port-files files)) ctx "1")]
        (is (= :eval-target/bad-port (:error e)) (pr-str ctx))
        (is (str/includes? (:message e) "Resolution order"))))
    (is (empty? @seen))))

(deftest the-tool-port-argument-reaches-the-target
  (let [seen   (atom :never-called)
        target (reify et/IEvalTarget
                 (target-kind [_] :project-nrepl)
                 (location [_ _] "stub")
                 (eval! [_ ctx _] (reset! seen (:eval-port ctx)) (r/ok "=> 1")))
        ctx    (bridge/make-context {:cwd "/wt" :eval-target target :eval-report (constantly nil)})
        call!  (fn [args] (bridge/execute-tool-call ctx {:id "c1" :function {:name "clojure_eval"
                                                                               :arguments args}}))]
    (call! {:code "1" :port 7946})
    (is (= 7946 @seen))
    (call! {:code "1"})
    (is (nil? @seen) "no argument, no port on the ctx: the target reads the worktree")))

;; -----------------------------------------------------------------------------
;; an earlier bug report: lings in ~/PP/bookstore-wt/<lane> worktrees,
;; each with its own CIDER session, had clojure_eval land in the owner's
;; checkout nREPL (/home/alice/PP/bookstore). Routing now follows the live
;; session whose project-dir contains the agent's worktree.
;; -----------------------------------------------------------------------------

(def ^:private owner "/home/alice/PP/bookstore")
(def ^:private escala "/home/alice/PP/bookstore-wt/rp02-till-escala")
(def ^:private notify "/home/alice/PP/bookstore-wt/rp02-till-notify")

(def ^:private rp02-sessions
  [{:name "project-nrepl" :project-dir owner :port 7910 :status "connected"}
   {:name "rp02-escala" :project-dir escala :port 7922 :status "connected" :agent-id "rp02-spec-clj"}
   {:name "rp02-notify" :project-dir (str notify "/") :port 7921 :status "connected"}
   {:name "dead" :project-dir (str escala "/sub") :port 7999 :status "stale"}])

(defn- routed-target
  "A project-nrepl target over fixed SESSIONS, WORK-TREES (agent -> set) and
   port files, recording every eval it sends into SEEN."
  [seen sessions work-trees files]
  (assoc (et/->ProjectNreplTarget (ok-eval seen) (port-files files))
         :sessions-source (constantly (constantly sessions))
         :work-trees (fn [agent] (get work-trees agent))))

(deftest dir-contains-is-on-path-boundaries
  (is (et/dir-contains? "/a/b" "/a/b"))
  (is (et/dir-contains? "/a/b/" "/a/b/c/d"))
  (is (not (et/dir-contains? "/a/b" "/a/bc")) "a shared string prefix is not containment")
  (is (not (et/dir-contains? "/a/b/c" "/a/b")))
  (is (not (et/dir-contains? nil "/a"))))

(deftest longest-project-dir-wins-and-dead-sessions-never-match
  (let [sessions [{:name "repo" :project-dir "/r" :port 1 :status "connected"}
                  {:name "wt" :project-dir "/r/.wt/x" :port 2 :status "connected"}
                  {:name "deeper-dead" :project-dir "/r/.wt/x/sub" :port 3 :status "stale"}]]
    (is (= "wt" (:name (et/session-for-dir sessions "/r/.wt/x/sub/src"))))
    (is (= "repo" (:name (et/session-for-dir sessions "/r/src"))))
    (testing "a session above the dir's git top-level belongs to another tree"
      (is (nil? (et/session-for-dir sessions "/r/.wt/y/src" "/r/.wt/y"))))))

(deftest a-worktree-ling-evaluates-in-its-worktree-session-not-the-owner-checkout
  (testing "cwd inside a worktree: that worktree's session, even with a repo .nrepl-port above"
    (let [seen (atom [])
          t    (routed-target seen rp02-sessions {} {owner "7910"})
          out  (et/eval! t {:cwd (str escala "/src")} "1")]
      (is (r/ok? out))
      (is (= [{:port 7922 :directory escala :session_name "rp02-escala"}]
             (map #(select-keys % [:port :directory :session_name]) @seen)))))
  (testing "spawned in the owner checkout but writing to a worktree: the worktree wins"
    (let [seen (atom [])
          t    (routed-target seen rp02-sessions {"rp02-contracts" #{notify}} {owner "7910"})]
      (is (r/ok? (et/eval! t {:cwd owner :agent-id "rp02-contracts"} "1")))
      (is (= [7921 notify "rp02-notify"] ((juxt :port :directory :session_name) (first @seen))))
      (is (str/includes? (et/location t {:cwd owner :agent-id "rp02-contracts"}) notify)
          "the result header names the worktree, not the spawn checkout")))
  (testing "a session the agent spawned names its worktree even before any write"
    (let [seen (atom [])
          t    (routed-target seen rp02-sessions {} {owner "7910"})]
      (is (r/ok? (et/eval! t {:cwd owner :agent-id "rp02-spec-clj"} "1")))
      (is (= 7922 (:port (first @seen))))))
  (testing "the source line names the session that was chosen"
    (let [t (routed-target (atom []) rp02-sessions {} {})]
      (is (str/includes? (:ok (et/eval! t {:cwd escala} "1")) "CIDER session rp02-escala")))))

(deftest agents-on-one-worktree-do-not-share-a-session
  (let [sessions (for [[agent port] [["other" 7931] ["ling" 7932]]]
                   {:name (str agent "@wt") :agent-id agent :project-dir "/wt" :port port :status "connected"})
        sent     (fn [agent]
                   (let [seen (atom [])]
                     (et/eval! (routed-target seen sessions {} {}) {:cwd "/wt" :agent-id agent} "1")
                     (first @seen)))]
    (testing "the agent's own session wins over an earlier one of the same directory"
      (is (= ["ling@wt" 7932 "ling"] ((juxt :session_name :port :agent_id) (sent "ling")))))
    (testing "an agent with no session of its own says who it is, so the port can give it one"
      (is (= ["other@wt" "third"] ((juxt :session_name :agent_id) (sent "third")))))
    (testing "no agent, no agent_id"
      (is (not (contains? (sent nil) :agent_id))))))

(deftest no-matching-session-is-refused-and-names-the-sessions
  (let [seen (atom [])
        t    (routed-target seen rp02-sessions {} {})
        e    (et/eval! t {:cwd "/home/alice/PP/other-wt/lane"} "1")]
    (is (= :eval-target/no-port (:error e)))
    (doseq [s ["project-nrepl" "rp02-escala" "rp02-notify" owner "none has a project-dir containing"]]
      (is (str/includes? (:message e) s) s))
    (is (empty? @seen) "nothing was sent to any nREPL")))

(deftest worktrees-on-different-nrepls-are-ambiguous-not-guessed
  (let [seen (atom [])
        t    (routed-target seen rp02-sessions {"ling" #{escala notify}} {})
        e    (et/eval! t {:cwd owner :agent-id "ling"} "1")]
    (is (= :eval-target/ambiguous (:error e)))
    (is (str/includes? (:message e) "rp02-escala"))
    (is (str/includes? (:message e) "rp02-notify"))
    (is (empty? @seen))
    (testing "the port argument settles it, straight to that port"
      (let [direct (atom [])]
        (is (r/ok? (et/eval! (assoc t :nrepl-client (stub-client direct))
                             {:cwd owner :agent-id "ling" :eval-port 7921} "1")))
        (is (= [{:port 7921 :code "1"}] @direct))
        (is (empty? @seen) "never through the editor")))))

(deftest without-a-session-listing-the-worktree-port-file-still-routes
  (let [seen (atom [])
        t    (routed-target seen nil {"ling" #{escala}} {escala "7922" owner "7910"})]
    (is (r/ok? (et/eval! t {:cwd owner :agent-id "ling"} "1")))
    (is (= [7922 escala] ((juxt :port :directory) (first @seen)))
        "the worked tree's .nrepl-port, never the spawn checkout's")))
