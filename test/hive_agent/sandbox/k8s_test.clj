(ns hive-agent.sandbox.k8s-test
  "The worker-pod sandbox over a stub cluster. The stub pod runs the argv it is
   given on this machine and reports a failed command the way kubectl exec
   does, so the wrapper that times, merges, caps and passes on exit codes is
   the real one. No kubectl runs."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.sandbox.k8s :as k8s]
            [hive-agent.sandbox.policy :as policy]
            [hive-agent.sandbox.port :as port]
            [hive-agent.sandbox.registry :as registry]
            [hive-agent.tools.bridge :as bridge]
            [hive-dsl.result :as r]
            [hive-system.protocols :as proto]
            [hive-system.remote.ports :as ports]
            [hive-system.shell.core :as shell])
  (:import [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-dir []
  (str (.toRealPath (Files/createTempDirectory "k8s-sbx" (make-array FileAttribute 0))
                    (make-array LinkOption 0))))

(defn- options [path]
  {:namespace "hive-workers" :image "reg/toolchain" :cpu "2" :memory "3Gi"
   :volumes [{:claim "ws" :path path}]})

(defn- policy-of [root & [more]]
  (policy/resolve-policy (merge {:sandbox/backend :k8s :sandbox/backend-opts (options root)} more) nil root))

(defn- local-exec!
  "Run ARGV here and answer as kubectl exec would."
  [argv opts]
  (r/map-ok (proto/shell-exec! (shell/make-shell) argv opts)
            (fn [{:keys [exit] :as v}]
              (cond-> v
                (pos? exit) (assoc :stderr (str "command terminated with exit code " exit))))))

(defn- cluster
  "A stub IHostProvider. :specs and :gone record what it created and deleted.
   Options: :start (fn [spec] Result|nil) answers instead of a pod, :exec
   (fn [argv opts] Result) runs commands, :reachable? the pod's health."
  [& {:keys [start exec reachable?] :or {start (constantly nil) exec local-exec! reachable? true}}]
  (let [specs (atom []) gone (atom [])]
    {:specs specs :gone gone
     :provider
     (reify ports/IHostProvider
       (provision! [_ spec]
         (swap! specs conj spec)
         (or (start spec)
             (r/ok {:id   (:name spec)
                    :host (reify ports/IRemoteHost
                            (remote-exec! [_ argv opts] (exec argv opts))
                            (remote-health [_] (r/ok {:reachable? reachable?})))})))
       (terminate! [_ id] (swap! gone conj id) (r/ok {:id id :terminated? true})))}))

(defn- sandbox-on [{:keys [provider]} policy] (k8s/sandbox policy {:run-id "run-1"} provider))

(defn- sh [sb policy command & [more]]
  (port/exec! sb policy (merge {:argv ["bash" "-c" command] :cwd (:sandbox/root policy)} more)))

(deftest a-command-runs-in-the-worker-as-it-would-under-bwrap
  (let [root (temp-dir) p (policy-of root) c (cluster) sb (sandbox-on c p)]
    (is (empty? @(:specs c)) "no pod before the first call")
    (is (= {:exit 0 :output (str root "\n") :timed-out? false} (sh sb p "pwd")))
    (testing "stderr is merged in order and the exit code is the command's"
      (is (= {:exit 3 :output "a\nb\nc\n" :timed-out? false}
             (sh sb p "echo a; echo b >&2; echo c; exit 3"))))
    (testing "the request's environment and cwd reach it"
      (.mkdirs (io/file root "sub dir"))
      (is (= (str root "/sub dir v w\n")
             (:output (sh sb p "echo \"$PWD $K\"" {:env {"K" "v w"} :cwd (str root "/sub dir")})))))
    (testing "an argv is passed as it is, never through a second shell"
      (is (= "$HOME `id` \"x\"\n"
             (:output (port/exec! sb p {:argv ["echo" "$HOME `id` \"x\""] :cwd root})))))
    (testing "a noisy command ends normally and its output is cut"
      (let [res (sh sb p "head -c 3000000 /dev/zero | tr '\\0' x; exit 4")]
        (is (= 4 (:exit res)))
        (is (< 30000 (count (:output res)) 30100))
        (is (str/ends-with? (:output res) "[truncated]"))))
    (testing "a command past its time is killed in the pod"
      (let [t0  (System/nanoTime)
            res (sh sb p "echo started; sleep 30" {:timeout-ms 1500})]
        (is (= {:exit -1 :output "started\n" :timed-out? true} res))
        (is (< (/ (- (System/nanoTime) t0) 1e6) 10000)))
      (is (= {:exit -1 :output "started\ncleaned\n" :timed-out? true}
             (sh sb p "trap 'echo cleaned; exit 9' TERM; echo started; sleep 30 & wait" {:timeout-ms 1500}))
          "what it prints while it stops is kept too"))
    (testing "a quick exit 124 is an exit code, not a timeout"
      (is (= {:exit 124 :output "" :timed-out? false} (sh sb p "exit 124"))))
    (is (= 1 (count @(:specs c))) "every call used the one pod")
    (port/close! sb)
    (is (= (mapv :name @(:specs c)) @(:gone c)))))

(deftest a-run-keeps-one-pod-under-parallel-calls-and-ends-with-none
  (let [root (temp-dir) p (policy-of root)
        c    (cluster :start (fn [_] (Thread/sleep 50) nil))
        sb   (sandbox-on c p)]
    (is (every? #(= 0 (:exit %)) (mapv deref (doall (repeatedly 6 #(future (sh sb p "true")))))))
    (is (= 1 (count @(:specs c))))
    (port/close! sb)
    (port/close! sb)
    (is (= 1 (count @(:gone c))))
    (testing "a call after the end starts nothing"
      (is (str/includes? (:error (sh sb p "true")) "the run has ended"))
      (is (= 1 (count @(:specs c)))))))

(deftest a-run-that-ends-while-its-pod-starts-still-deletes-it
  (let [root (temp-dir) p (policy-of root)
        begun (promise) go (promise)
        c     (cluster :start (fn [_] (deliver begun true) @go nil))
        sb    (sandbox-on c p)
        call  (future (sh sb p "true"))]
    @begun
    (port/close! sb)
    (is (empty? @(:gone c)))
    (deliver go true)
    @call
    (is (= 1 (loop [n 0] (if (or (seq @(:gone c)) (= n 200)) (count @(:gone c)) (do (Thread/sleep 10) (recur (inc n)))))))))

(deftest a-pod-that-cannot-start-refuses-the-call-and-the-next-call-tries-again
  (let [root    (temp-dir) p (policy-of root)
        answers (atom [(r/err :remote/pod-not-ready {:reason "FailedCreate: exceeded quota"})])
        ran     (atom 0)
        c       (cluster :start (fn [_] (let [[a] @answers] (swap! answers rest) a))
                         :exec (fn [argv opts] (swap! ran inc) (local-exec! argv opts)))
        sb      (sandbox-on c p)
        refused (sh sb p "touch ran")]
    (is (str/includes? (:error refused) "exceeded quota"))
    (is (str/includes? (:error refused) "refused"))
    (is (zero? @ran))
    (is (not (.exists (io/file root "ran"))) "it never ran on this host")
    (is (= 0 (:exit (sh sb p "true"))))))

(deftest a-provider-that-throws-refuses-too
  (let [root (temp-dir) p (policy-of root)
        sb   (sandbox-on (cluster :start (fn [_] (throw (ex-info "boom" {})))) p)]
    (is (str/includes? (:error (sh sb p "true")) "boom"))))

(deftest a-lost-pod-is-replaced-and-the-model-is-told
  (testing "kubectl could not reach the command"
    (let [root (temp-dir) p (policy-of root)
          left (atom [(r/ok {:exit 1 :stdout "" :stderr "error: cannot exec into a container in a completed pod"})
                      (r/err :shell/timeout {})])
          c    (cluster :exec (fn [argv opts] (let [[a] @left] (swap! left rest) (or a (local-exec! argv opts)))))
          sb   (sandbox-on c p)]
      (is (str/includes? (:error (sh sb p "true")) "completed pod"))
      (is (str/includes? (:error (sh sb p "true")) "may or may not have finished"))
      (is (= 0 (:exit (sh sb p "true"))))
      (is (= 3 (count (distinct (map :name @(:specs c))))) "a new name each time")
      (is (= 2 (count @(:gone c))))))
  (testing "a command killed with its pod says so; one killed alone keeps the pod"
    (doseq [[alive? pods note?] [[false 1 true] [true 0 false]]]
      (let [root (temp-dir) p (policy-of root)
            c    (cluster :reachable? alive?)
            res  (sh (sandbox-on c p) p "echo before; kill -9 $$")]
        (is (= [137 note?] [(:exit res) (str/includes? (:output res) "memory limit")]))
        (is (str/starts-with? (:output res) "before\n"))
        (is (= pods (count @(:gone c))))
        (is (= #{:exit :output :timed-out?} (set (keys res))))))))

(deftest the-worker-sees-the-policy-and-nothing-else
  (let [opts (assoc (options "/ws") :mounts [{:claim "m2" :mount-path "/home/hive/.m2" :read-only? true}]
                    :labels {"team" "a"} :ttl-ms 5000)
        p    (policy/resolve-policy {:sandbox/backend :k8s :sandbox/backend-opts opts
                                     :sandbox/write-roots ["/ws/other" "/ws/wt/inner"]
                                     :sandbox/read-only ["/ws"]}
                                    nil "/ws/wt")
        spec (k8s/worker-spec p {:common-dir "/ws/repo/.git" :config? true :hooks? true} "ling:a/b")]
    (is (= [{:claim "ws" :mount-path "/ws" :read-only? true}
            {:claim "ws" :mount-path "/ws/wt" :sub-path "wt"}
            {:claim "ws" :mount-path "/ws/other" :sub-path "other"}
            {:claim "ws" :mount-path "/ws/repo/.git" :sub-path "repo/.git"}
            {:claim "ws" :mount-path "/ws/repo/.git/config" :sub-path "repo/.git/config" :read-only? true}
            {:claim "ws" :mount-path "/ws/repo/.git/hooks" :sub-path "repo/.git/hooks" :read-only? true}
            {:claim "m2" :mount-path "/home/hive/.m2" :read-only? true}]
           (:mounts spec)))
    (is (= {"team" "a" "hive-agent/network" "none" "hive-agent/run" "ling-a-b"} (:labels spec)))
    (is (= [5000 "/ws/wt" nil] ((juxt :ttl-ms :workdir :volumes) spec)))
    (testing "a repository's own .git inside the root is not mounted twice"
      (is (= [["/ws/wt" nil] ["/ws/wt/.git/config" true] ["/ws/wt/.git/hooks" true]]
             (map (juxt :mount-path :read-only?)
                  (k8s/policy-mounts (policy-of "/ws/wt") [{:claim "ws" :path "/ws"}]
                                     {:common-dir "/ws/wt/.git" :config? true :hooks? true})))))))

(deftest a-run-cannot-widen-its-own-worker
  (let [root (temp-dir) p (policy-of root)
        left (atom [(r/err :shell/timeout {})])
        c    (cluster :exec (fn [argv opts] (let [[a] @left] (swap! left rest) (or a (local-exec! argv opts)))))
        sb   (sandbox-on c p)]
    (spit (io/file root ".git") "gitdir: /etc\n")
    (sh sb p "true")
    (sh sb p "true")
    (is (= [[root] [root]] (map #(map :mount-path (:mounts %)) @(:specs c)))
        "the pod started after the write mounts what the first one did")))

(deftest bad-configuration-is-refused-before-any-pod
  (let [c     (cluster)
        build (fn [more] (sandbox-on c (policy/resolve-policy (merge {:sandbox/backend :k8s} more) nil "/ws/a")))
        error (fn [more] (try (build more) nil (catch clojure.lang.ExceptionInfo e (:error (ex-data e)))))]
    (is (= :sandbox/invalid-options (error {})) "no options")
    (is (= :sandbox/invalid-options (error {:sandbox/backend-opts (dissoc (options "/ws") :memory)})))
    (is (= :sandbox/no-volume (error {:sandbox/backend-opts (options "/elsewhere")})))
    (is (nil? (error {:sandbox/backend-opts (options "/ws")})) "and the good one builds")
    (is (empty? @(:specs c))))
  (testing "through the registry a bad configuration is a refusing sandbox, never bwrap"
    (let [p  (policy/resolve-policy {:sandbox/backend :k8s} nil "/ws/a")
          sb (registry/resolve-backend p {})]
      (is (contains? (registry/backends) :k8s))
      (is (not (port/available? sb)))
      (is (= 126 (:exit (port/exec! sb p {:argv ["true"]})))))))

(deftest the-tools-use-it-through-the-bridge
  (let [root (temp-dir) p (policy-of root) c (cluster) sb (sandbox-on c p)
        ctx  (bridge/make-context {:cwd root :sandbox p :sandbox-runner sb})
        call (fn [tool args] (:content (bridge/execute-tool-call ctx {:id "1" :function {:name tool :arguments args}})))]
    (is (str/includes? (call "bash" {:command "echo from-the-worker"}) "from-the-worker"))
    (is (= 1 (count @(:specs c))))))

(def ^:private gen-path
  (gen/fmap #(str "/ws" (str/join (map (partial str "/") %)))
            (gen/vector (gen/elements ["a" "b" "ab" ".git"]) 0 3)))

(defspec every-writable-mount-is-a-write-root-or-the-git-dir 200
  (prop/for-all [root gen-path
                 writes (gen/vector gen-path 0 3)
                 reads  (gen/vector gen-path 0 3)
                 common (gen/one-of [(gen/return nil) (gen/fmap #(str % "/.git") gen-path)])]
    (let [p      (policy/resolve-policy {:sandbox/write-roots writes :sandbox/read-only reads} nil root)
          mounts (k8s/policy-mounts p [{:claim "ws" :path "/ws"}]
                                    (when common {:common-dir common :config? true :hooks? true}))
          paths  (map :mount-path (remove :read-only? mounts))
          roots  (policy/writable-roots p)]
      (and (every? (set (cond-> roots common (conj common))) paths)
           (every? (fn [w] (some #(policy/inside? % w) paths)) roots)
           (or (nil? common)
               (every? #(some #{{:mount-path (str common %) :read-only? true}}
                              (map (fn [m] (select-keys m [:mount-path :read-only?])) mounts))
                       ["/config" "/hooks"]))))))

(defspec a-label-is-always-valid 200
  (prop/for-all [s (gen/one-of [gen/string gen/string-ascii (gen/return nil)])]
    (let [v (k8s/label-value s)]
      (or (nil? v) (boolean (re-matches #"[A-Za-z0-9]([A-Za-z0-9._-]{0,61}[A-Za-z0-9])?" v))))))
