(ns hive-agent.sandbox.k8s
  "ISandbox over a Kubernetes worker pod: the run's shell, grep and eval calls
   spend the cluster's CPU and memory, not the coordinator's.

   One pod per run, created by the first call and deleted when the run ends.
   The pod mounts the same paths the coordinator sees, from persistent volume
   claims both share, and only the ones the policy names: its write roots
   read-write, its read-only paths read-only, and a worktree's git common dir
   with `config` and `hooks` read-only on top (the rule bwrap applies). A path
   no declared volume holds is refused when the backend is built.

   What bwrap enforces with namespaces the cluster enforces here:
     no network    the pod label hive-agent/network, which the namespace's
                   network policies select on
     time          `timeout` inside the pod, so a kill reaches the command and
                   not only the local kubectl; the pod's own deadline ends a
                   worker whose coordinator died
     memory, cpu   the pod's limits; a command over the limit kills its own
                   pod and nothing else

   A pod that cannot start refuses the call. Nothing here ever runs a command
   on the coordinator."
  (:require [clojure.string :as str]
            [hive-agent.sandbox.bwrap :as bwrap]
            [hive-agent.sandbox.policy :as policy]
            [hive-agent.sandbox.port :as port]
            [hive-dsl.result :as r]
            [hive-system.process.core :as process]
            [hive-system.remote.ports :as ports]
            [hive-system.shell.core :as shell]
            [malli.core :as m]
            [malli.error :as me]
            [taoensso.timbre :as log]))

(def ^:private Text [:string {:min 1}])

(def Volume
  "A claim that holds, for the worker and the coordinator alike, the tree at
   :path."
  [:map {:closed true} [:claim Text] [:path policy/AbsPath]])

(def Options
  ":sandbox/backend-opts of the :k8s backend. Everything but :volumes and
   :mounts is the worker spec of `hive-system.remote.k8s-job`, which checks it.
   :mounts are extra mounts the worker needs whatever the policy says, such as
   a read-only dependency cache."
  [:map
   [:namespace Text]
   [:image Text]
   [:cpu Text]
   [:memory Text]
   [:volumes [:sequential {:min 1} Volume]]
   [:mounts {:optional true} [:sequential :map]]
   [:ttl-ms {:optional true} pos-int?]])

(def ^:private default-ttl-ms (* 2 60 60 1000))

;; =============================================================================
;; Pure: policy -> worker spec, request -> argv, kubectl answer -> result
;; =============================================================================

(defn mount-at
  "The mount that puts PATH at PATH in the worker, from the volume holding it.
   Throws when none does: a tree the worker cannot see is a configuration
   mistake, not a call to be answered with an empty directory."
  [volumes path read-only?]
  (if-let [{:keys [claim] base :path} (first (filter #(policy/inside? (:path %) path) volumes))]
    (cond-> {:claim claim :mount-path path}
      (not= base path) (assoc :sub-path (subs path (inc (count base))))
      read-only?       (assoc :read-only? true))
    (throw (ex-info (str "No volume of the :k8s sandbox holds " path)
                    {:error :sandbox/no-volume :path path :volumes (mapv :path volumes)}))))

(defn policy-mounts
  "Every mount POLICY allows, from VOLUMES. GIT is `bwrap/git-facts` of the
   root. A write root inside another one needs no mount of its own."
  [policy volumes {:keys [common-dir config? hooks?]}]
  (let [declared (policy/writable-roots policy)
        covered? (fn [path] (some #(and (not= % path) (policy/inside? % path)) declared))
        writes   (vec (remove covered? declared))
        held?    (fn [path] (some #(policy/inside? % path) writes))
        reads    (remove (set writes) (:sandbox/read-only policy))]
    (-> []
        (into (map #(mount-at volumes % true)) reads)
        (into (map #(mount-at volumes % false)) writes)
        (into (when (and common-dir (not (held? common-dir)))
                [(mount-at volumes common-dir false)]))
        (into (when (and common-dir config?) [(mount-at volumes (str common-dir "/config") true)]))
        (into (when (and common-dir hooks?) [(mount-at volumes (str common-dir "/hooks") true)])))))

(defn label-value
  "S as a Kubernetes label value, or nil when nothing of it is allowed."
  [s]
  (let [clean (str/replace (str s) #"[^A-Za-z0-9._-]" "-")]
    (-> (subs clean 0 (min 63 (count clean)))
        (str/replace #"^[^A-Za-z0-9]+|[^A-Za-z0-9]+$" "")
        not-empty)))

(defn worker-spec
  "The worker spec of a run under POLICY, all but its :name."
  [policy git run-id]
  (let [{:keys [volumes mounts] :as opts} (:sandbox/backend-opts policy)
        run (label-value run-id)]
    (-> (merge {:ttl-ms default-ttl-ms} (dissoc opts :volumes :mounts))
        (assoc :mounts  (into (policy-mounts policy volumes git) mounts)
               :workdir (:sandbox/root policy))
        (update :labels merge
                {"hive-agent/network" (name (:sandbox/network policy))}
                (when run {"hive-agent/run" run})))))

(def ^:private capture
  "Runs its arguments with stderr merged into stdout, passes on at most 120000
   bytes, swallows the rest (so a noisy command is not killed by a closed pipe
   and the coordinator never holds its whole output), exits as the command did.
   GNU head holds what it read until the pipe closes, so the reader ignores the
   TERM of `timeout`, and the shell waits for it: a command that ran out of time
   still answers with what it printed."
  (str "trap : TERM; \"$@\" 2>&1 | { trap '' TERM; head -c 120000; cat >/dev/null; }; "
       "exit \"${PIPESTATUS[0]}\""))

(defn worker-argv
  "The argv that runs a sandbox request inside the pod for at most TIMEOUT-MS."
  [{:keys [argv cwd env]} timeout-ms]
  (-> ["timeout" "-k" "5" (str (/ timeout-ms 1000.0)) "bash" "-c" capture "worker" "env" "-C" cwd]
      (into (map (fn [[k v]] (str k "=" v))) (sort-by key env))
      (into argv)))

(defn- command-exit?
  "True when a non-zero kubectl exit is the command's own. The command's stderr
   is merged into stdout, so this stderr is only ever kubectl's, and kubectl
   says so when it passes on an exit code."
  [{:keys [stderr]}]
  (str/includes? (str stderr) "command terminated with exit code"))

(defn classify
  "What the Result of one kubectl exec means under TIMEOUT-MS:
     {:exit :output :timed-out?}   the command ended (:killed? on a SIGKILL
                                   that was not the timeout, usually memory)
     {:lost reason}                the pod did not answer for the command"
  [res timeout-ms]
  (let [{:keys [exit stdout stderr duration-ms] :as v} (:ok res)
        ended (fn [exit timed-out?] {:exit exit :output (bwrap/cap (str stdout)) :timed-out? timed-out?})]
    (cond
      (r/err? res)                 {:lost (str (:error res))}
      (zero? exit)                 (ended 0 false)
      (not (command-exit? v))      {:lost (str/trim (str stderr))}
      (and (#{124 137} exit)
           (>= (or duration-ms 0) timeout-ms)) (ended -1 true)
      (= 137 exit)                 (assoc (ended 137 false) :killed? true)
      :else                        (ended exit false))))

(defn- start-refusal [{:keys [error reason message]}]
  (str "refused: no worker pod could start (" (name error)
       (when-let [why (or reason message)] (str ": " why))
       "); a sandboxed agent never runs outside its worker"))

(defn- lost-text [reason]
  (str "the worker pod stopped answering (" reason "). The command may or may not have finished; "
       "check its effects before running it again. The next call starts a new worker."))

(def ^:private killed-note
  (str "\n[killed: the command was ended by SIGKILL and took its worker pod with it, most often for "
       "passing the memory limit. Files are kept; the next call starts a new worker.]"))

;; =============================================================================
;; The run's one worker
;; =============================================================================

(defn- start! [provider spec]
  (try (ports/provision! provider spec)
       (catch InterruptedException _
         (.interrupt (Thread/currentThread))
         (r/err :sandbox/interrupted {:message "the run was interrupted"}))
       (catch Exception e
         (r/err :sandbox/start-failed {:message (ex-message e)}))))

(defn- stop!
  "Delete the pod of WORKER, a provision! Result. A failure is logged: the
   pod's own deadline still ends it."
  [provider worker]
  (when (r/ok? worker)
    (let [id  (:id (:ok worker))
          res (try (ports/terminate! provider id)
                   (catch Exception e (r/err :sandbox/stop-failed {:message (ex-message e)})))]
      (when (r/err? res)
        (log/warn "[sandbox k8s] worker not deleted; its deadline will end it" {:id id :result res})))))

(defn- held-worker!
  "[cell worker] of the run, starting the pod when it has none. Parallel calls
   share one start. A failed start is forgotten, so the next call tries again."
  [{:keys [provider new-spec state]}]
  (let [fresh (delay (start! provider (new-spec)))
        cell  (swap! state #(or % fresh))]
    (if (= ::closed cell)
      [cell (r/err :sandbox/closed {:message "the run has ended"})]
      (let [worker @cell]
        (when (r/err? worker) (compare-and-set! state cell nil))
        [cell worker]))))

(defn- drop-worker!
  "Forget CELL and delete its pod, unless another call already did."
  [{:keys [provider state]} cell]
  (when (compare-and-set! state cell nil)
    (stop! provider @cell)))

(def ^:private transport-grace-ms
  "How long past the command's own timeout kubectl may still take to answer."
  15000)

(defn- run-on!
  "Run REQUEST on the live WORKER that CELL holds, dropping it when it is gone."
  [sandbox [cell worker] request timeout-ms]
  (let [host (:host (:ok worker))
        {:keys [lost killed?] :as res}
        (classify (ports/remote-exec! host (worker-argv request timeout-ms)
                                      {:timeout-ms (+ timeout-ms transport-grace-ms)})
                  timeout-ms)]
    (cond
      lost
      (do (drop-worker! sandbox cell)
          {:error (lost-text lost)})

      (and killed? (not (:reachable? (:ok (ports/remote-health host)))))
      (do (drop-worker! sandbox cell)
          (-> res (dissoc :killed?) (update :output str killed-note)))

      :else (dissoc res :killed?))))

(defrecord K8sSandbox [provider new-spec state]
  port/ISandbox
  (available? [_] true)
  (exec! [this policy {:keys [timeout-ms] :as request}]
    (let [[_ worker :as held] (held-worker! this)]
      (if (r/err? worker)
        {:error (start-refusal worker)}
        (run-on! this held request (or timeout-ms (:sandbox/timeout-ms policy))))))

  port/ISandboxLifecycle
  (close! [_]
    (let [[cell _] (reset-vals! state ::closed)]
      (when (delay? cell)
        ;; a pod still starting is deleted once it is up, without holding the
        ;; end of the run for it
        (if (realized? cell)
          (stop! provider @cell)
          (future (stop! provider @cell)))
        nil))))

(defn- fresh-name [] (str "ling-" (subs (str (random-uuid)) 0 13)))

(defn cluster-provider
  "The IHostProvider that creates worker pods with this host's kubectl. Throws
   when the hive-system on the classpath has none, which refuses the backend."
  []
  (try (require 'hive-system.remote.k8s-job)
       (catch java.io.FileNotFoundException _ nil))
  (let [res (ports/host-provider {:kind    :k8s-job
                                  :shell   (shell/make-shell)
                                  :process (process/->ProcessManager {})})]
    (if (r/ok? res)
      (:ok res)
      (throw (ex-info (str "The :k8s sandbox has no pod provider: " (:message res)) res)))))

(defn sandbox
  "The worker-pod sandbox of a run under POLICY, whose :sandbox/backend-opts are
   `Options`. No pod exists until the first call. The mounts are fixed here,
   before the run's first command, so nothing the run writes (a `.git` file
   naming another directory) can widen them later."
  ([policy opts] (sandbox policy opts (cluster-provider)))
  ([policy {:keys [run-id]} provider]
   (let [given (:sandbox/backend-opts policy)]
     (when-not (m/validate Options given)
       (throw (ex-info "The :k8s sandbox needs :sandbox/backend-opts"
                       {:error :sandbox/invalid-options
                        :explain (me/humanize (m/explain Options given))})))
     (let [spec (worker-spec policy (bwrap/git-facts (:sandbox/root policy)) run-id)]
       (->K8sSandbox provider #(assoc spec :name (fresh-name)) (atom nil))))))
