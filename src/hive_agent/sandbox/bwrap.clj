(ns hive-agent.sandbox.bwrap
  "ISandbox over bubblewrap. Gathers the host facts `hive-agent.sandbox.policy`
   needs, runs the argv it builds with an empty process environment, and
   bounds the run by a wall-clock timeout that kills the whole process tree.

   bwrap needs no setuid bit and no unprivileged `unshare` here: on an
   AppArmor host it has its own user-namespace exception, which is why it
   works where `unshare -Ur` does not."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.sandbox.policy :as policy]
            [hive-agent.sandbox.port :as port])
  (:import [java.lang ProcessHandle]
           [java.nio.file Files LinkOption Path]
           [java.util.concurrent TimeUnit]))

(def output-limit
  "Characters of combined output returned to the model."
  30000)

(defn- exists? [p]
  (.exists (io/file p)))

(defn- symlink? [p]
  (Files/isSymbolicLink (.toPath (io/file p))))

(defn git-facts
  "The git common dir of the repository or worktree at ROOT, or nil.
   A worktree's `.git` is a file naming its private gitdir, whose `commondir`
   names the shared one relative to it."
  [root]
  (let [dot-git (io/file root ".git")
        common  (cond
                  (.isDirectory dot-git)
                  (.getCanonicalPath dot-git)

                  (.isFile dot-git)
                  (let [line (str/trim (slurp dot-git))]
                    (when (str/starts-with? line "gitdir:")
                      (let [gitdir (io/file (str/trim (subs line 7)))
                            commondir (io/file gitdir "commondir")]
                        (.getCanonicalPath
                         (if (.isFile commondir)
                           (io/file gitdir (str/trim (slurp commondir)))
                           gitdir))))))]
    (when common
      {:common-dir common
       :config?    (exists? (str common "/config"))
       :hooks?     (exists? (str common "/hooks"))})))

(defn which
  "Absolute, symlink-resolved path of executable NAME on the host PATH."
  [name]
  (some (fn [dir]
          (let [f (io/file dir name)]
            (when (and (.isFile f) (.canExecute f))
              (str (.toRealPath (.toPath f) (make-array LinkOption 0))))))
        (str/split (or (System/getenv "PATH") "") #":")))

(defn host-facts
  "Everything `policy/bwrap-argv` needs to know about this host for POLICY."
  [{:sandbox/keys [root read-only]} binaries]
  (let [home       (System/getProperty "user.home")
        candidates (concat policy/system-read-only
                           (map #(str home "/" %) policy/home-caches)
                           read-only
                           binaries
                           (keys policy/merged-usr-links))]
    {:bwrap       "/usr/bin/bwrap"
     :home        home
     :existing    (into #{} (filter exists?) candidates)
     :merged-usr? (every? symlink? ["/bin" "/lib"])
     :git         (git-facts root)
     :host-path   (System/getenv "PATH")
     :binaries    (vec binaries)}))

(defn- destroy-tree! [^Process proc]
  (doseq [^ProcessHandle d (-> proc .toHandle .descendants .toList)]
    (.destroyForcibly d))
  (.destroyForcibly proc))

(defn cap
  "S cut at `output-limit` with a marker."
  [s]
  (if (> (count s) output-limit)
    (str (subs s 0 output-limit) "\n...[truncated]")
    s))

(defn run-argv
  "Run ARGV with an empty environment, merged stderr, and a wall timeout."
  [argv timeout-ms]
  (let [pb   (doto (ProcessBuilder. ^java.util.List argv)
               (.redirectErrorStream true))
        _    (.clear (.environment pb))
        proc (.start pb)
        out  (future (slurp (.getInputStream proc)))]
    (.close (.getOutputStream proc))
    (if (.waitFor proc timeout-ms TimeUnit/MILLISECONDS)
      {:exit (.exitValue proc) :output (cap (deref out 2000 "")) :timed-out? false}
      (do (destroy-tree! proc)
          {:exit -1 :output (cap (deref out 2000 "")) :timed-out? true}))))

(def ^:private probe
  (delay
    (try
      (and (exists? "/usr/bin/bwrap")
           (zero? (:exit (run-argv ["/usr/bin/bwrap" "--ro-bind" "/" "/" "--unshare-all"
                                    "--die-with-parent" "true"]
                                   5000))))
      (catch Exception _ false))))

(defrecord BwrapSandbox []
  port/ISandbox
  (available? [_] @probe)
  (exec! [_ policy {:keys [argv cwd env timeout-ms binaries]}]
    (let [facts (host-facts policy binaries)
          full  (policy/bwrap-argv policy facts {:argv argv :cwd cwd :env env})]
      (run-argv full (or timeout-ms (:sandbox/timeout-ms policy))))))

(defn sandbox
  "The host's bubblewrap sandbox."
  []
  (->BwrapSandbox))
