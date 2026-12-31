(ns hive-agent.tools.sandboxed-test
  "The sandboxed tool tier against a recording ISandbox stub: what reaches the
   sandbox, and what is refused before anything runs. Confinement is checked
   on real temporary directories, because symlink resolution is the thing
   under test."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sandbox.policy :as policy]
            [hive-agent.sandbox.port :as port]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.sandboxed :as sandboxed])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defrecord RecordingSandbox [calls available result]
  port/ISandbox
  (available? [_] available)
  (exec! [_ policy request]
    (swap! calls conj {:policy policy :request request})
    result))

(defn- recording
  ([] (recording {:exit 0 :output "ok" :timed-out? false}))
  ([result] (->RecordingSandbox (atom []) true result)))

(defn- temp-dir [prefix]
  (str (.toRealPath (Files/createTempDirectory prefix (make-array FileAttribute 0))
                    (make-array java.nio.file.LinkOption 0))))

(defn- ctx-for [root runner & {:as extra}]
  (bridge/make-context (merge {:cwd root
                               :sandbox (policy/resolve-policy true nil root)
                               :sandbox-runner runner
                               :cljw "/opt/cljw"}
                              extra)))

(defn- call [ctx tool args]
  (:content (bridge/execute-tool-call ctx {:id "c1" :function {:name tool :arguments args}})))

(deftest bash-runs-inside-the-sandbox-from-a-confined-directory
  (let [root   (temp-dir "sbx-root")
        runner (recording)
        ctx    (ctx-for root runner)]
    (.mkdirs (io/file root "sub"))
    (is (= "ok" (call ctx "bash" {:command "ls" :working_directory (str root "/sub")})))
    (is (= {:argv ["bash" "-c" "ls"] :cwd (str root "/sub") :timeout-ms 120000}
           (:request (first @(:calls runner)))))
    (testing "a working directory outside the root is refused before anything runs"
      (is (str/includes? (call ctx "bash" {:command "ls" :working_directory "/etc"}) "refused by the sandbox"))
      (is (= 1 (count @(:calls runner)))))
    (testing "the model cannot raise the policy's timeout"
      (call ctx "bash" {:command "sleep 1" :timeout_ms 999999999})
      (is (= 120000 (get-in (last @(:calls runner)) [:request :timeout-ms]))))))

(deftest a-host-that-cannot-sandbox-refuses-rather-than-running-unconfined
  (let [root   (temp-dir "sbx-root")
        runner (->RecordingSandbox (atom []) false nil)]
    (is (str/includes? (call (ctx-for root runner) "bash" {:command "id"}) "never runs unconfined"))
    (is (empty? @(:calls runner)))))

(deftest file-tools-are-confined-through-symlinks
  (let [root    (temp-dir "sbx-root")
        outside (temp-dir "sbx-outside")
        ctx     (ctx-for root (recording))]
    (spit (io/file outside "secret") "s3cret")
    (spit (io/file root "mine.txt") "hello")
    (Files/createSymbolicLink (.toPath (io/file root "link")) (.toPath (io/file outside))
                              (make-array FileAttribute 0))
    (testing "reading below the root works, relative to it"
      (is (= "hello" (call ctx "read_file" {:path "mine.txt"}))))
    (testing "an absolute path outside is refused"
      (is (str/includes? (call ctx "read_file" {:path (str outside "/secret")}) "refused by the sandbox")))
    (testing "a symlink inside the root that points outside is refused"
      (is (str/includes? (call ctx "read_file" {:path "link/secret"}) "refused by the sandbox"))
      (is (str/includes? (call ctx "file_write" {:file_path "link/new" :content "x"}) "refused by the sandbox"))
      (is (not (.exists (io/file outside "new")))))
    (testing "dot-dot does not climb out"
      (is (str/includes? (call ctx "file_write" {:file_path "../escape" :content "x"}) "refused by the sandbox")))
    (testing "writing a new nested file below the root works"
      (call ctx "file_write" {:file_path "a/b/c.txt" :content "deep"})
      (is (= "deep" (slurp (io/file root "a/b/c.txt")))))
    (testing "glob stays below the root"
      (is (str/includes? (call ctx "glob_files" {:pattern "**" :path outside}) "refused by the sandbox"))
      (is (str/includes? (call ctx "glob_files" {:pattern "**/*.txt"}) "c.txt")))))

(deftest clojure-eval-goes-to-cljw-in-the-sandbox-never-the-host-jvm
  (let [root   (temp-dir "sbx-root")
        runner (recording {:exit 0 :output "3\n" :timed-out? false})
        ctx    (ctx-for root runner)]
    (is (= "=> 3" (call ctx "clojure_eval" {:code "(+ 1 2)"})))
    (let [{:keys [argv env binaries]} (:request (first @(:calls runner)))]
      (is (= ["/opt/cljw" "-e" "(do (+ 1 2)\n)"] argv))
      (is (= ["/opt/cljw"] binaries))
      (is (= root (get env "CLJW_FS_ROOT"))))
    (testing "without cljw on the host it is refused"
      (is (str/includes? (call (assoc ctx :cljw nil) "clojure_eval" {:code "(System/exit 0)"})
                         "never evaluates in the coordinator JVM")))
    (testing "a policy can switch eval off"
      (is (str/includes? (call (assoc-in ctx [:sandbox :sandbox/eval] :none) "clojure_eval" {:code "1"})
                         "disabled")))))

(deftest delegated-tools-need-an-allowlist
  (let [root     (temp-dir "sbx-root")
        executed (atom [])
        cache    @#'bridge/resolved-handlers]
    (reset! cache {'hive-mcp.agent.executor/execute-tool
                   (fn [tool args] (swap! executed conj tool) {:success true :result "ran"})})
    (try
      (let [ctx (ctx-for root (recording))]
        (is (str/includes? (call ctx "git" {:command "push"}) "refused by the sandbox"))
        (is (str/includes? (call ctx "memory" {:command "add"}) "runs outside it"))
        (is (= "ran" (call ctx "todo_write" {:todos []})) "the default allowlist")
        (is (= "ran" (call (assoc-in ctx [:sandbox :sandbox/allow-tools] #{"memory"}) "memory" {})))
        (is (= ["todo_write" "memory"] @executed)))
      (finally (reset! cache {})))))

(deftest grep-passes-a-leading-dash-pattern-behind-e
  (let [root   (temp-dir "sbx-root")
        runner (recording)
        ctx    (ctx-for root runner)]
    (call ctx "grep" {:pattern "-render-layout!" :include "*.clj*"})
    (let [{:keys [argv timeout-ms]} (:request (first @(:calls runner)))]
      (is (= ["rg" "--json" "--glob" "*.clj*" "-e" "-render-layout!" "--" root] argv))
      (is (= 120000 timeout-ms) "grep is bounded by the policy timeout"))))

(deftest a-write-root-outside-the-root-is-writable-only-when-named
  (let [root   (temp-dir "sbx-root")
        other  (temp-dir "sbx-wt")
        ctx-of (fn [policy] (ctx-for root (recording) :sandbox policy))]
    (testing "a write root named in the policy is writable"
      (let [ctx (ctx-of (policy/resolve-policy {:sandbox/write-roots [other]} nil root))]
        (call ctx "file_write" {:file_path (str other "/a.txt") :content "x"})
        (is (= "x" (slurp (io/file other "a.txt"))))))
    (testing "without a named write root the refusal names the roots and how to widen them"
      (let [out (call (ctx-of (policy/resolve-policy true nil root)) "file_write"
                      {:file_path (str other "/b.txt") :content "y"})]
        (is (str/includes? out "refused by the sandbox"))
        (is (str/includes? out root))
        (is (str/includes? out ":sandbox/write-roots"))
        (is (not (.exists (io/file other "b.txt"))))))))

(deftest an-unsandboxed-context-keeps-the-native-tier
  (let [ctx (bridge/make-context {:cwd "/tmp"})]
    (is (nil? (:sandbox ctx)))
    (is (nil? (:sandbox-runner ctx)) "no runner is built for a context that will not use one")))
