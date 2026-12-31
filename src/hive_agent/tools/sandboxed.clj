(ns hive-agent.tools.sandboxed
  "The native tool tier for a sandboxed ToolContext.

   Same tool names and argument shapes as `hive-agent.tools.bridge`'s native
   handlers, so the model sees one surface. What differs is where each call
   may reach:

     bash, grep     run inside the ISandbox (no network, no host home, clean env)
     clojure_eval   runs cljw inside the ISandbox, jailed to the root with a
                    time and heap budget; never `eval` in the coordinator JVM
     read_file      the JVM reads, after resolving symlinks, only below the
                    root or a policy read-only path
     file_write     the JVM writes only below the root
     glob_files     walks only below the root

   Every refusal is a tool result the model can read, never an exception and
   never a silent fallback to the unconfined handler."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.sandbox.policy :as policy]
            [hive-agent.sandbox.port :as port]
            [hive-agent.tools.grep :as grep])
  (:import [java.nio.file FileSystems Files LinkOption Path Paths]))

(defn- no-follow []
  (make-array LinkOption 0))

(defn real-path
  "PATH (absolute, or relative to BASE) with every existing symlink resolved.
   A path that does not exist yet resolves its nearest existing ancestor and
   keeps the rest, so a write through a symlinked parent is still caught."
  [base path]
  (let [p (.normalize (.toAbsolutePath (.resolve (Paths/get base (make-array String 0))
                                                  ^String path)))]
    (loop [^Path existing p
           tail           '()]
      (cond
        (nil? existing)
        (str p)

        (Files/exists existing (no-follow))
        (str (reduce (fn [^Path acc ^String part] (.resolve acc part))
                     (.toRealPath existing (no-follow))
                     tail))

        :else
        (recur (.getParent existing) (cons (str (.getFileName existing)) tail))))))

(defn confine
  "{:path real} when PATH resolves below one of ROOTS, else {:error msg}.
   A refusal names every root that applies and, when the call is a write,
   how to widen them."
  [{:sandbox/keys [root]} roots path & [hint]]
  (if (str/blank? path)
    {:error "a path is required"}
    (let [real (real-path root path)]
      (if (some #(policy/inside? % real) roots)
        {:path real}
        {:error (str "refused by the sandbox: " path " resolves to " real
                     ", outside " (str/join ", " roots)
                     (when hint (str ". " hint)))}))))

(defn- writable
  "Every tree POLICY may write: the root and its declared write roots."
  [policy]
  (policy/writable-roots policy))

(defn- write-hint
  "How a caller widens POLICY's write roots, quoted in every write refusal."
  [policy]
  (policy/widen-hint policy))

(defn agent-spawn-call?
  "True when TOOL-NAME with ARGS spawns a ling (`agent spawn`, `agent
   batch-spawn`, or `swarm agent spawn`). Pure."
  [tool-name args]
  (let [c     (some-> (or (get args :command) (get args "command")) name str/trim)
        words (when c (str/split c #"\s+"))]
    (boolean
     (or (and (= "agent" (str tool-name)) (#{"spawn" "batch-spawn"} (first words)))
         (and (#{"swarm" "multi"} (str tool-name))
              (= "agent" (first words)) (#{"spawn" "batch-spawn"} (second words)))))))

(defn confine-child
  "One child spawn M of a ling under POLICY, confined to the parent's write
   roots (an earlier bug report: descendants wrote outside the
   write roots their ancestor ran under). The child is sandboxed (the host's
   spawn takes sandbox true/false only, and a sandbox roots at the child's
   cwd, so a child spawned with cwd in a worktree can write there by
   default), and its cwd must lie inside a parent write root: a missing cwd
   becomes the parent's root, a cwd elsewhere answers {:error msg} naming the
   roots and how to widen them. Pure."
  [policy m]
  (let [roots (writable policy)
        proot (:sandbox/root policy)
        cwd   (some-> (or (:cwd m) (get m "cwd")) str str/trim not-empty)]
    (cond
      (nil? cwd)
      (-> m (dissoc "sandbox" "cwd") (assoc :sandbox true :cwd proot))

      (some #(policy/inside? % (real-path proot cwd)) roots)
      (-> m (dissoc "sandbox" "cwd") (assoc :sandbox true :cwd cwd))

      :else
      {:error (str "refused by the sandbox: a ling confined to its write roots"
                   " (" (str/join ", " roots) ")"
                   " may not spawn a child in " cwd "; a descendant inherits its"
                   " ancestor's write roots. " (write-hint policy))})))

(defn confine-spawn-args
  "ARGS of a delegated spawn call made by a ling under POLICY, every spawned
   child confined by `confine-child`; {:error msg} when one may not be. ARGS
   unchanged for any other call or with no POLICY. batch-spawn's operations
   are confined one by one. Pure."
  [policy tool-name args]
  (if-not (and policy (agent-spawn-call? tool-name args))
    args
    (let [ops (or (:operations args) (get args "operations"))]
      (if (sequential? ops)
        (let [confined (mapv #(confine-child policy %) ops)]
          (or (first (filter :error confined))
              (-> args (dissoc "operations") (assoc :operations confined))))
        (confine-child policy args)))))

(defn- readable [policy]
  (into [(:sandbox/root policy)] (:sandbox/read-only policy)))

(defn- unavailable [runner]
  (when-not (port/available? runner)
    {:error "refused: this host cannot sandbox (bwrap unavailable), and a sandboxed agent never runs unconfined"}))

(defn- run [{:keys [sandbox sandbox-runner]} request]
  (or (unavailable sandbox-runner)
      (port/exec! sandbox-runner sandbox request)))

(defn- as-shell-result [{:keys [exit output timed-out? error] :as r}]
  (cond
    error      r
    timed-out? {:stdout output :exit-code -1 :error "Timed out"}
    :else      {:stdout output :exit-code exit}))

(defn sandboxed-bash
  [{policy :sandbox :as ctx} {:keys [command timeout_ms working_directory]}]
  (let [dir (confine policy (writable policy) (or working_directory (:sandbox/root policy))
                     (write-hint policy))]
    (cond
      (str/blank? command) {:error "bash requires a command"}
      (:error dir)         dir
      :else (as-shell-result
             (run ctx {:argv       ["bash" "-c" command]
                       :cwd        (:path dir)
                       :timeout-ms (min (or timeout_ms (:sandbox/timeout-ms policy))
                                        (:sandbox/timeout-ms policy))})))))

(defn sandboxed-grep
  [{policy :sandbox :as ctx} {:keys [path] :as args}]
  (let [dir (confine policy (readable policy) (or path (:sandbox/root policy)))]
    (if (:error dir)
      dir
      (let [{:keys [output error]} (run ctx {:argv       (grep/argv args (:path dir))
                                             :cwd        (:sandbox/root policy)
                                             :timeout-ms (:sandbox/timeout-ms policy)})]
        (if error {:error error} {:output output})))))

(defn sandboxed-clojure-eval
  [{policy :sandbox :as ctx} {:keys [code]}]
  (cond
    (str/blank? code)
    {:error "clojure_eval requires non-empty :code"}

    (not= :cljw (:sandbox/eval policy))
    {:error "refused: clojure_eval is disabled in this sandbox"}

    :else
    (if-let [cljw (:cljw ctx)]
      (let [budget (min 30000 (:sandbox/timeout-ms policy))
            r      (run ctx {:argv       [cljw "-e" (str "(do " code "\n)")]
                             :cwd        (:sandbox/root policy)
                             :binaries   [cljw]
                             :env        {"CLJW_FS_ROOT"          (:sandbox/root policy)
                                          "CLJW_EVAL_DEADLINE_MS" (str budget)
                                          "CLJW_EVAL_MAX_HEAP_MB" "512"}
                             :timeout-ms (+ budget 2000)})]
        (if (:error r)
          r
          (if (zero? (:exit r))
            (str "=> " (str/trim (:output r)))
            {:error (str/trim (:output r)) :exit-code (:exit r)})))
      {:error "refused: clojure_eval needs cljw on this host, and a sandboxed agent never evaluates in the coordinator JVM"})))

(defn sandboxed-read-file
  [{policy :sandbox} {:keys [path offset limit]}]
  (let [{real :path :as r} (confine policy (readable policy) path)]
    (cond
      (:error r) r
      (not (.exists (io/file real))) {:error (str "File not found: " path)}
      (.isDirectory (io/file real)) {:error (str "Path is a directory: " path)}
      :else
      (let [lines    (with-open [rdr (io/reader real)] (vec (line-seq rdr)))
            start    (min (or offset 0) (count lines))
            end      (if limit (min (+ start limit) (count lines)) (count lines))
            selected (subvec lines start end)]
        {:content     (str/join "\n" selected)
         :lines       (count selected)
         :total-lines (count lines)}))))

(defn empty-content-refusal
  "The error a file_write whose CONTENT is missing or empty answers, or nil
   for a real content. A missing content is almost always a reply cut at the
   model's output limit; writing it left 0-byte files reported as written
. Pure."
  [file_path content]
  (when (or (nil? content) (and (string? content) (= "" content)))
    {:error (str "file_write refused: content is " (if (nil? content) "missing" "empty")
                 " for " file_path "; nothing was written. The reply was probably cut "
                 "at the output limit: write the file in parts (create it with the first "
                 "part, then append with edit or a bash heredoc, a few dozen lines per call).")}))

(defn sandboxed-file-write
  [{policy :sandbox} {:keys [file_path content]}]
  (let [{real :path :as r} (or (empty-content-refusal file_path content)
                               (confine policy (writable policy) file_path (write-hint policy)))]
    (if (:error r)
      r
      (let [f (io/file real)]
        (.mkdirs (.getParentFile f))
        (spit f (or content ""))
        {:written true :path real :bytes (count (or content ""))}))))

(defn sandboxed-glob
  [{policy :sandbox} {:keys [pattern path]}]
  (let [{real :path :as r} (confine policy (readable policy) (or path (:sandbox/root policy)))]
    (if (:error r)
      r
      (let [root-path (Paths/get real (make-array String 0))
            matcher   (.getPathMatcher (FileSystems/getDefault) (str "glob:" pattern))
            files     (with-open [s (Files/walk root-path (make-array java.nio.file.FileVisitOption 0))]
                        (->> (iterator-seq (.iterator s))
                             (filter #(Files/isRegularFile % (no-follow)))
                             (filter #(.matches matcher (.relativize root-path %)))
                             (mapv str)))]
        {:files (sort files) :count (count files)}))))

(def handlers
  "Tool name -> (fn [ctx args]) for a sandboxed ToolContext."
  {"read_file"    sandboxed-read-file
   "file_write"   sandboxed-file-write
   "glob_files"   sandboxed-glob
   "grep"         sandboxed-grep
   "bash"         sandboxed-bash
   "clojure_eval" sandboxed-clojure-eval})

(defn delegated-refusal
  "An error result when POLICY does not allow the delegated TOOL-NAME, else nil.
   Delegated tools execute in the coordinator with its full rights, so the
   sandbox cannot confine them; only an explicit allowlist lets one through."
  [policy tool-name]
  (when-not (contains? (:sandbox/allow-tools policy) tool-name)
    (str "Error: refused by the sandbox: '" tool-name "' runs outside it, in the coordinator. "
         "Allowed here: the native tools"
         (when (seq (:sandbox/allow-tools policy))
           (str " and " (str/join ", " (sort (:sandbox/allow-tools policy)))))
         ".")))
