(ns hive-agent.tools.sandbox-spawn-inherit-test
  "an earlier bug report: leads spawned from a workspace confined
   to one checkout created worktrees in sibling directories; the runtime had
   no inherited write-root fence. A sandboxed ling's spawn passes its write
   root to every descendant: the child is sandboxed with a cwd inside the
   parent's root, or the spawn is refused."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sandbox.policy :as policy]
            [hive-agent.sandbox.port :as sbx-port]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.sandboxed :as sandboxed]
            [hive-agent.test-support.ungated :as ungated])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(clojure.test/use-fixtures :once ungated/without-grant-gate)

(defn- temp-dir []
  (str (.toRealPath (Files/createTempDirectory "spawn-inherit" (make-array FileAttribute 0))
                    (make-array java.nio.file.LinkOption 0))))

(defn- stub-runner
  "A sandbox runner that reports itself available: a host without bwrap (CI)
   would otherwise refuse every call before the spawn is confined, and these
   tests are about the confinement, not the host's kernel."
  []
  (reify sbx-port/ISandbox
    (available? [_] true)
    (exec! [_ _ _] {:exit 0 :output "" :timed-out? false})))

(defn- ctx-for [root seen]
  (assoc (bridge/make-context
          {:cwd root :agent-id "lead"
           :sandbox-runner (stub-runner)
           :sandbox (policy/resolve-policy {:sandbox/allow-tools ["agent"]} nil root)})
         :resolve-executor (constantly (fn [tool args] (reset! seen [tool args]) {:success true :result "spawned"}))))

(defn- spawn! [ctx args]
  (:content (bridge/execute-tool-call ctx {:id "s" :function {:name "agent" :arguments args}})))

(deftest a-sandboxed-lings-child-inherits-its-write-root
  (let [root (temp-dir) seen (atom nil) ctx (ctx-for root seen)]
    (testing "no cwd: the child runs sandboxed in the parent's root"
      (spawn! ctx {:command "spawn" :type "ling" :task "t"})
      (is (= true (get-in @seen [1 :sandbox])))
      (is (= root (get-in @seen [1 :cwd]))))
    (testing "an explicit unsandboxed request is overridden"
      (spawn! ctx {:command "spawn" :type "ling" :sandbox false :cwd (str root "/sub")})
      (is (= true (get-in @seen [1 :sandbox])))
      (is (= (str root "/sub") (get-in @seen [1 :cwd]))))
    (testing "a cwd outside the root is refused and nothing is spawned"
      (reset! seen nil)
      (let [out (spawn! ctx {:command "spawn" :type "ling" :cwd "/home/someone/elsewhere-wt"})]
        (is (nil? @seen))
        (is (str/includes? out "refused by the sandbox"))
        (is (str/includes? out "inherits its ancestor's write roots"))))
    (testing "batch-spawn confines every operation"
      (spawn! ctx {:command "batch-spawn" :operations [{:type "ling"} {:type "ling" :cwd (str root "/a")}]})
      (is (every? #(= true (:sandbox %)) (get-in @seen [1 :operations])))
      (is (= [root (str root "/a")] (mapv :cwd (get-in @seen [1 :operations])))))))

(deftest a-widened-write-root-lets-a-child-spawn-there-and-inherit-it
  (let [root  (temp-dir)
        other (temp-dir)
        seen  (atom nil)
        ctx   (assoc (bridge/make-context
                      {:cwd root :agent-id "lead"
                       :sandbox-runner (stub-runner)
                       :sandbox (policy/resolve-policy {:sandbox/allow-tools ["agent"]
                                                        :sandbox/write-roots [other]} nil root)})
                     :resolve-executor (constantly (fn [tool args] (reset! seen [tool args])
                                                     {:success true :result "spawned"})))]
    (testing "a child spawned with cwd in a widened root is sandboxed at that cwd"
      (spawn! ctx {:command "spawn" :type "ling" :cwd (str other "/wt")})
      (is (= true (get-in @seen [1 :sandbox])))
      (is (= (str other "/wt") (get-in @seen [1 :cwd]))))
    (testing "the child's own policy roots at its cwd, so it can write there by default"
      (is (= [(str other "/wt")]
             (policy/writable-roots (policy/resolve-policy true nil (str other "/wt"))))))
    (testing "a cwd outside every write root is still refused, naming the roots and how to widen"
      (reset! seen nil)
      (let [out (spawn! ctx {:command "spawn" :type "ling" :cwd "/home/someone/elsewhere-wt"})]
        (is (nil? @seen))
        (is (str/includes? out root))
        (is (str/includes? out other))
        (is (str/includes? out ":sandbox/write-roots"))))))

(deftest other-calls-and-unsandboxed-lings-are-unchanged
  (is (= {:command "status"} (sandboxed/confine-spawn-args {:sandbox/root "/r"} "agent" {:command "status"})))
  (is (= {:command "spawn" :cwd "/x"} (sandboxed/confine-spawn-args nil "agent" {:command "spawn" :cwd "/x"})))
  (is (sandboxed/agent-spawn-call? "swarm" {:command "agent spawn"})))
