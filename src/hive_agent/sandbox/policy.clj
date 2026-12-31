(ns hive-agent.sandbox.policy
  "What a sandboxed tool call may touch, as data, and the bwrap argv that
   enforces it.

   Pure. Facts about the host (which paths exist, the home directory, a
   worktree's git directories, the host PATH) arrive as an argument; the
   adapter in `hive-agent.sandbox.bwrap` gathers them.

   The boundary is built from explicit binds, never `--ro-bind / /`: whatever
   is not bound does not exist inside. So the host home (and with it
   ~/.password-store, ~/.ssh, ~/.m2/settings.xml), /run (docker.sock) and every
   other user's files are absent rather than hidden. `--unshare-all` drops the
   network unless the policy asks for the host's, and `--clearenv` drops every
   variable the coordinator holds, API keys included."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def AbsPath
  [:re #"^/.*"])

(def Network
  [:enum :none :host])

(def Eval
  [:enum :cljw :none])

(def Policy
  "A resolved sandbox. :sandbox/root and :sandbox/write-roots are the only
   writable trees. :sandbox/backend names the registered ISandbox backend
   (absent = :bwrap)."
  [:map
   [:sandbox/root AbsPath]
   [:sandbox/write-roots [:vector AbsPath]]
   [:sandbox/read-only [:vector AbsPath]]
   [:sandbox/network Network]
   [:sandbox/allow-tools [:set :string]]
   [:sandbox/timeout-ms pos-int?]
   [:sandbox/eval Eval]
   [:sandbox/backend {:optional true} :keyword]
   [:sandbox/backend-opts {:optional true} :map]])

(def Request
  "What a spawn or config may say: true for the defaults, false to opt out,
   or a partial policy."
  [:or :boolean
   [:map
    [:sandbox/root {:optional true} AbsPath]
    [:sandbox/write-roots {:optional true} [:sequential AbsPath]]
    [:sandbox/read-only {:optional true} [:sequential AbsPath]]
    [:sandbox/network {:optional true} Network]
    [:sandbox/allow-tools {:optional true} [:sequential :string]]
    [:sandbox/timeout-ms {:optional true} pos-int?]
    [:sandbox/eval {:optional true} Eval]
    [:sandbox/backend {:optional true} :keyword]
    [:sandbox/backend-opts {:optional true} :map]]])

(def defaults
  ;; todo_write only edits the agent's own todo list; every other delegated
  ;; tool reaches the host (files, git, memory, spawning) and must be named.
  {:sandbox/write-roots []
   :sandbox/read-only   []
   :sandbox/network     :none
   :sandbox/allow-tools #{"todo_write"}
   :sandbox/timeout-ms  120000
   :sandbox/eval        :cljw
   :sandbox/backend     :bwrap})

(defn- normalize-root
  "ROOT with a trailing slash dropped, or throws when it is not absolute."
  [root error]
  (when-not (and (string? root) (str/starts-with? root "/"))
    (throw (ex-info "A sandboxed spawn needs an absolute root or cwd."
                    (assoc error :root root))))
  (str/replace root #"/+$" ""))

(defn- given-policy
  "The partial policy a spawn runs under, or nil for unsandboxed. Where the
   sandbox runs is the host's word unless REQUEST names a backend itself: a
   child spawned with plain `true` on a host whose tools run in a cluster gets
   that backend, and nothing else of DEFAULT."
  [request default]
  (let [chosen (if (some? request) request default)
        host   (when (map? default)
                 (select-keys default [:sandbox/backend :sandbox/backend-opts]))]
    (cond
      (not chosen)                nil
      (not (map? chosen))         (or host {})
      (:sandbox/backend chosen)   chosen
      :else                       (merge host chosen))))

(defn resolve-policy
  "The Policy a spawn runs under, or nil when it runs unsandboxed.

   REQUEST (the spawn's own word) wins over DEFAULT (the host config); false in
   either place is an explicit opt-out, and only the spawn's false beats a
   configured default. CWD roots a policy that names no root. A sandbox with
   nowhere to root is refused: running it unsandboxed instead would turn a
   configuration mistake into an escape.

   :sandbox/write-roots is what the run may WRITE: the root by default, plus
   any roots the request names (a caller widens its roots explicitly, never
   implicitly). Each is an absolute path."
  [request default cwd]
  (when-let [given (given-policy request default)]
    (let [root  (normalize-root (or (:sandbox/root given) cwd)
                                {:error :sandbox/no-root :cwd cwd})
          extra (mapv #(normalize-root % {:error :sandbox/bad-write-root})
                      (:sandbox/write-roots given))]
      (-> (merge defaults given)
          (assoc :sandbox/root root
                 :sandbox/write-roots (vec (distinct (into [root] extra))))
          (update :sandbox/read-only vec)
          (update :sandbox/allow-tools set)))))

(defn writable-roots
  "Every tree POLICY may write: the root and its declared write roots, in
   order, without duplicates."
  [{:sandbox/keys [root write-roots]}]
  (vec (distinct (concat (when root [root]) write-roots))))

(defn widen-hint
  "How a caller widens POLICY's write roots, named in every write refusal."
  [policy]
  (str "write roots: " (str/join ", " (writable-roots policy))
       ". To widen them name more roots in a sandbox policy map"
       " (:sandbox/write-roots [\"/abs/path\"]) — config.edn"
       " [:services :agent :sandbox] or a hive-agent spawn's :sandbox; the"
       " hive-mcp spawn `sandbox` param takes true/false only."))

(defn inside?
  "True when absolute PATH is ROOT or below it. Both are expected normalized
   (the adapter resolves symlinks before asking)."
  [root path]
  (boolean
   (and (string? path)
        (or (= root path) (str/starts-with? path (str root "/"))))))

(def system-read-only
  "Host trees a tool may need to execute anything. Bound read-only when they
   exist. /etc is here for certificates and name resolution files; it carries
   no user secret (shadow is unreadable to the user anyway)."
  ["/usr" "/etc" "/opt" "/home/linuxbrew" "/nix"])

(def merged-usr-links
  "On a merged-/usr host these top-level names are symlinks into /usr."
  {"/bin" "usr/bin" "/sbin" "usr/sbin" "/lib" "usr/lib" "/lib64" "usr/lib64"})

(def home-caches
  "Read-only caches below the home directory that build tools need offline.
   ~/.m2/repository and never ~/.m2: settings.xml holds registry credentials."
  [".m2/repository" ".gitlibs" ".deps.clj" ".clojure"])

(defn- visible?
  [binds path]
  (some #(inside? % path) binds))

(defn sandbox-path
  "The host PATH entries that still resolve inside the sandbox."
  [host-path binds]
  (->> (str/split (or host-path "") #":")
       (remove str/blank?)
       (filter #(visible? binds %))
       distinct
       (str/join ":")))

(defn git-binds
  "Bind args that let a worktree commit without letting it plant code the
   host will run: the git common dir read-write, then its config and hooks
   read-only on top (core.hooksPath, core.fsmonitor and hook scripts all run
   on the host the next time it uses that repository)."
  [{:keys [common-dir config? hooks?]} root]
  (when common-dir
    (concat
     (when-not (inside? root common-dir)
       ["--bind" common-dir common-dir])
     (when config? ["--ro-bind" (str common-dir "/config") (str common-dir "/config")])
     (when hooks? ["--ro-bind" (str common-dir "/hooks") (str common-dir "/hooks")]))))

(defn bwrap-argv
  "The full argv that runs ARGV inside POLICY.

   FACTS:
     :bwrap      absolute bwrap binary
     :home       host home directory (replaced by an empty tmpfs)
     :existing   set of absolute paths that exist on the host
     :merged-usr? whether /bin, /lib... are symlinks into /usr
     :git        {:common-dir :config? :hooks?} for the root, or nil
     :host-path  the coordinator's PATH
     :binaries   extra absolute executables to expose read-only (e.g. cljw)

   Bind order is load-bearing: the home tmpfs precedes the caches mounted in
   it, and the git config/hooks read-only binds follow the read-write root.
   Every declared write root outside the root is bound read-write too."
  [{:sandbox/keys [root read-only network] :as policy}
   {:keys [bwrap home existing merged-usr? git host-path binaries]}
   {:keys [argv cwd env]}]
  (let [system  (filterv existing system-read-only)
        caches  (filterv existing (map #(str home "/" %) home-caches))
        extra   (filterv existing read-only)
        bins    (filterv existing binaries)
        writes  (filterv existing (remove #(inside? root %) (writable-roots policy)))
        visible (concat system caches extra bins (writable-roots policy) ["/bin" "/sbin"])
        path    (sandbox-path host-path visible)]
    (vec
     (concat
      [bwrap "--unshare-all"]
      (when (= :host network) ["--share-net"])
      ["--die-with-parent" "--new-session" "--clearenv"]
      (mapcat (fn [p] ["--ro-bind" p p]) system)
      (if merged-usr?
        (mapcat (fn [[link target]] ["--symlink" target link]) merged-usr-links)
        (mapcat (fn [p] ["--ro-bind" p p]) (filter existing (keys merged-usr-links))))
      ["--proc" "/proc" "--dev" "/dev" "--tmpfs" "/tmp" "--dir" "/run"]
      (when home ["--tmpfs" home])
      (mapcat (fn [p] ["--ro-bind" p p]) (concat caches extra bins))
      ["--bind" root root]
      (mapcat (fn [p] ["--bind" p p]) writes)
      (git-binds git root)
      (when home ["--setenv" "HOME" home])
      ["--setenv" "PATH" path "--setenv" "LANG" "C.UTF-8"]
      (mapcat (fn [[k v]] ["--setenv" k v]) (sort-by key env))
      ["--chdir" (or cwd root) "--"]
      argv))))

(m/=> resolve-policy [:=> [:cat [:maybe Request] [:maybe Request] [:maybe :string]] [:maybe Policy]])
(m/=> inside? [:=> [:cat :string [:maybe :string]] :boolean])
(m/=> writable-roots [:=> [:cat Policy] [:vector AbsPath]])
(m/=> widen-hint [:=> [:cat Policy] :string])
