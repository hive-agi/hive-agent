(ns hive-agent.tools.eval-target
  "Where an agent's `clojure_eval` runs: the IEvalTarget port and its adapters.

   Adapters (selected by `resolve-target`):
     :project-nrepl  the project nREPL for the ctx :cwd, reached through the
                     hive-spi ICiderPort registry (soft-resolved). The port is
                     resolved per call (`route`: the tool's port argument,
                     else the live CIDER session whose project-dir contains
                     the agent's worktree, longest wins, else that worktree's
                     .nrepl-port) and passed with the :directory and session,
                     so the eval reaches that nREPL and no other; with none,
                     the call is refused naming the live sessions, and
                     nothing is spawned. A port argument names its nREPL
                     outright: that eval goes through a direct in-JVM nREPL
                     client (hive-agent.tools.nrepl-client), so it needs no
                     editor and no session listing
     :cljw           cljw inside the ISandbox, via hive-agent.tools.sandboxed
     :coordinator    in-process eval in the JVM running the loop

   Selection contract: a sandboxed ctx always gets :cljw; otherwise an explicit
   setting (the spawn's :eval-target, else config) picks the kind, and no
   setting means :project-nrepl. :coordinator is reachable ONLY through an
   explicit setting. An unknown setting resolves to no target, which
   `evaluate` refuses.

   Every adapter answers a hive-dsl Result, (ok text) or
   (err category {:message m}), and never throws."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-agent.sandbox.bwrap :as bwrap]
            [hive-agent.sandbox.policy :as policy]
            [hive-agent.tools.sandboxed :as sandboxed]
            [hive-agent.sandbox.registry :as registry]
            [hive-agent.events.shout-filters :as sf]
            [hive-agent.tools.nrepl-client :as nc]
            [clojure.data.json :as json]
            [hive-agent.loop.worked-trees :as worked]
            [clojure.java.shell :as sh]))

(defprotocol IEvalTarget
  (target-kind [this]
    "Keyword naming this target: :project-nrepl, :cljw or :coordinator.")
  (location [this ctx]
    "String naming where an eval for CTX runs.")
  (eval! [this ctx code]
    "Evaluate CODE (one or more top-level forms) for CTX.
     Result: (ok text) or (err category {:message m}). Never throws."))

(def kinds
  "Every target kind a setting may name."
  #{:project-nrepl :cljw :coordinator})

;; -----------------------------------------------------------------------------
;; :project-nrepl
;; -----------------------------------------------------------------------------

(defn- mcp-text
  "Text of an MCP response: a string, {:text s}, or {:content [{:text s} ..]}."
  [resp]
  (cond
    (string? resp)                resp
    (string? (:text resp))        (:text resp)
    (sequential? (:content resp)) (str/join "\n" (keep :text (:content resp)))
    :else                         (pr-str resp)))

(defn registered-cider-eval
  "The registered ICiderPort's eval verb as (fn [params] -> MCP response), or
   nil when hive-spi or a :default cider port is absent. Never throws."
  []
  (try
    (let [port-set?  (requiring-resolve 'hive-spi.cider.registry/port-set?)
          get-port   (requiring-resolve 'hive-spi.cider.registry/get-port)
          cider-eval (requiring-resolve 'hive-spi.cider.ports/cider-eval)]
      (when (and port-set? get-port cider-eval (port-set?))
        (let [port (get-port)]
          (fn [params] (cider-eval port params)))))
    (catch Throwable _ nil)))

(defn- parse-session-listing
  "The sessions in an MCP session-listing RESPONSE: nil when the response is
   an error, or when its text is not a JSON array. Never throws."
  [resp]
  (r/rescue nil
    (when-not (:isError resp)
      (let [parsed (json/read-str (mcp-text resp) :key-fn keyword)]
        (when (sequential? parsed) (vec parsed))))))

(defn- session-lister
  "A (fn [] -> [session ..] | nil) over LIST-SESSIONS on the already-resolved
   PORT. The caller's `when` has checked the parts; the returned fn never
   throws."
  [list-sessions port]
  (fn [] (parse-session-listing (list-sessions port {}))))

(defn registered-cider-sessions
  "The registered ICiderPort's session listing as (fn [] -> [session ..] | nil),
   each session a map with :name :project-dir :port :status, or nil when
   hive-spi or a :default cider port is absent. The returned fn answers nil
   when the listing fails or is not a JSON array. Never throws."
  []
  (try
    (let [port-set?     (requiring-resolve 'hive-spi.cider.registry/port-set?)
          get-port      (requiring-resolve 'hive-spi.cider.registry/get-port)
          list-sessions (requiring-resolve 'hive-spi.cider.ports/list-sessions)]
      (when (and port-set? get-port list-sessions (port-set?))
        (session-lister list-sessions (get-port))))
    (catch Throwable _ nil)))

(defn port-file-text
  "Default port-file reader: the text of DIR's .nrepl-port, or nil when it has
   none or it cannot be read. Never throws."
  [dir]
  (r/rescue nil
    (let [f (java.io.File. (str dir) ".nrepl-port")]
      (when (.isFile f) (slurp f)))))

(def port-order
  "Where a project-nrepl eval finds its nREPL, in order. Named in every refusal.
   There is no further step: the host's environment, the coordinator's own
   port and any other project's nREPL belong to someone else."
  (str "1. the clojure_eval port argument; "
       "2. for your worktree (the git trees you have written to or spawned a CIDER session in this run, "
       "else your working directory): the live CIDER session whose project-dir is that directory, "
       "else its .nrepl-port, else the live session whose project-dir is its longest containing ancestor"))

(defn- parse-port
  "V as a TCP port number, or nil when it is not one."
  [v]
  (let [n (cond (integer? v) (long v)
                (string? v)  (parse-long (str/trim v))
                :else        nil)]
    (when (and n (< 0 n 65536)) n)))

(defn resolve-port
  "The nREPL a project-nrepl eval for CTX uses, resolved per call:
   (ok {:port n :source s}) from (:eval-port ctx), the tool's port argument,
   else from <:cwd>/.nrepl-port read through READ-PORT-FILE (fn [dir] -> text
   or nil); an err naming what was tried and `port-order` otherwise."
  [ctx read-port-file]
  (let [given (:eval-port ctx)
        dir   (:cwd ctx)
        file  (.getPath (java.io.File. (str dir) ".nrepl-port"))]
    (if (some? given)
      (if-let [n (parse-port given)]
        (r/ok {:port n :source "the port argument"})
        (r/err :eval-target/bad-port
               {:message (str "refused: the port argument " (pr-str given)
                              " is not a TCP port (1-65535). Resolution order: " port-order)}))
      (let [text (read-port-file dir)]
        (cond
          (nil? text)
          (r/err :eval-target/no-port
                 {:message (str "refused: no nREPL is named for " dir ": no port argument, and "
                                file " does not exist. Start this worktree's nREPL (it writes "
                                file "), or pass port. clojure_eval never falls back to another "
                                "project's nREPL or the coordinator JVM. Resolution order: " port-order)})

          (parse-port text)
          (r/ok {:port (parse-port text) :source file})

          :else
          (r/err :eval-target/bad-port
                 {:message (str "refused: " file " holds " (pr-str (str/trim text))
                                ", not a TCP port. Resolution order: " port-order)}))))))

(defn- norm-dir
  "DIR as a path string without trailing slashes, or nil when blank."
  [dir]
  (when-not (str/blank? (str dir))
    (let [s (str/replace (str dir) #"/+$" "")]
      (if (str/blank? s) "/" s))))

(defn dir-contains?
  "True when directory PARENT is DIR or one of its ancestors, on path
   boundaries: /a/b contains /a/b and /a/b/c, never /a/bc. Pure."
  [parent dir]
  (let [p (norm-dir parent) d (norm-dir dir)]
    (boolean (and p d (or (= p d)
                          (= p "/")
                          (str/starts-with? d (str p "/")))))))

(defn- live?
  "True when a session listing entry is connected."
  [s]
  (= "connected" (str (:status s))))

(defn git-tree-root
  "Default tree-root reader: DIR's git top-level, or nil when DIR is not in a
   git tree or git cannot answer. Never throws."
  [dir]
  (r/rescue nil
    (let [{:keys [exit out]} (sh/sh "git" "-C" (str dir) "rev-parse" "--show-toplevel")]
      (when (zero? exit) (not-empty (str/trim out))))))

(defn session-for-dir
  "The live session in SESSIONS whose :project-dir contains DIR; the longest
   such project-dir wins. Nil when none does. Pure.

   ROOT (optional) is DIR's git top-level. A session whose project-dir lies
   ABOVE that root belongs to another tree (a linked worktree under
   <repo>/.wt/ sits inside <repo>), so it never matches."
  ([sessions dir] (session-for-dir sessions dir nil))
  ([sessions dir root]
   (->> sessions
        (filter live?)
        (filter #(dir-contains? (:project-dir %) dir))
        (filter #(or (nil? root) (dir-contains? root (:project-dir %))))
        (sort-by #(- (count (norm-dir (:project-dir %)))))
        first)))

(defn describe-sessions
  "Every session in SESSIONS on one line, for a refusal. Pure."
  [sessions]
  (if (seq sessions)
    (str/join "; " (for [s (sort-by (comp str :name) sessions)]
                     (str (:name s) " (" (or (:project-dir s) "no project-dir")
                          ", port " (or (:port s) "?") ", " (or (:status s) "unknown") ")")))
    "(none)"))

(defn work-dirs
  "The directories an eval for CTX is FOR, sorted: the git trees this agent
   has worked in this run (WORK-TREES, a set or nil) plus the project-dir of
   every live session SESSIONS links to the agent, else the ctx :cwd alone.
   A ling spawned in the owner's checkout that works in a linked worktree is
   thereby routed to that worktree, never to the checkout it was spawned in."
  [ctx work-trees sessions]
  (let [agent (:agent-id ctx)
        owned (when agent
                (keep #(when (and (live? %) (= agent (:agent-id %))) (:project-dir %)) sessions))
        dirs  (into (sorted-set) (keep norm-dir) (concat work-trees owned))]
    (if (seq dirs) (vec dirs) (vec (keep norm-dir [(:cwd ctx)])))))

(defn- ambiguous
  [what dirs choices]
  (r/err :eval-target/ambiguous
         {:message (str "refused: you work in " (str/join ", " dirs) " and " what ": "
                        choices ". Pass port to say which. Resolution order: " port-order)}))

(defn- explicit-route
  "The routed answer for a call that NAMED its port (:eval-port on CTX): the
   live session on that port when one exists, else the working directory."
  [ctx sessions read-port-file]
  (r/let-ok [{:keys [port source]} (resolve-port ctx read-port-file)]
    (let [s (first (filter #(and (live? %) (= port (parse-port (:port %)))) sessions))]
      (r/ok {:port port :source source
             :directory (or (norm-dir (:project-dir s)) (norm-dir (:cwd ctx)))
             :session (:name s)}))))

(defn- session-route
  "The routed answer for the one live session S whose project-dir contains a
   worktree: its port, or an err when that is not a TCP port."
  [s]
  (if-let [port (parse-port (:port s))]
    (r/ok {:port port :directory (norm-dir (:project-dir s)) :session (:name s)
           :source (str "CIDER session " (:name s) " (project-dir " (:project-dir s) ")")})
    (r/err :eval-target/bad-port
           {:message (str "refused: CIDER session " (:name s) " holds port " (pr-str (:port s))
                          ", not a TCP port. Resolution order: " port-order)})))

(defn- port-file-of
  "The .nrepl-port route of directory D (as `resolve-port` answers it, with
   :directory D), or nil when D has none."
  [ctx d read-port-file]
  (let [r (resolve-port (assoc ctx :cwd d) read-port-file)]
    (when (r/ok? r) (assoc (:ok r) :directory d))))

(defn- no-port-err
  "The refusal when neither a live session nor a .nrepl-port names an nREPL
   for DIRS: with one dir, the per-dir `resolve-port` error annotated with the
   sessions that exist (a nil for a dir that has none); with several, one
   refusal naming them all."
  [ctx dirs sessions read-port-file]
  (if (= 1 (count dirs))
    (let [e (resolve-port (assoc ctx :cwd (first dirs)) read-port-file)]
      (update e :message str " Live CIDER sessions: " (describe-sessions sessions)
              "; none has a project-dir containing " (first dirs) "."))
    (r/err :eval-target/no-port
           {:message (str "refused: no nREPL is named for your worktrees " (str/join ", " dirs)
                          ": no port argument, no live CIDER session whose project-dir contains one, "
                          "and no .nrepl-port in any. Start this worktree's nREPL, or pass port. "
                          "clojure_eval never falls back to another project's nREPL or the coordinator JVM. "
                          "Live CIDER sessions: " (describe-sessions sessions)
                          ". Resolution order: " port-order)})))

(defn- port-file-route
  "The routed answer when no live session matched: the worktree's own
   .nrepl-port. Exactly one found port wins; several are refused as ambiguous;
   none is `no-port-err`."
  [ctx dirs sessions read-port-file]
  (let [found (keep #(port-file-of ctx % read-port-file) dirs)]
    (cond
      (= 1 (count found)) (r/ok (first found))

      (< 1 (count found))
      (ambiguous "more than one has a .nrepl-port" dirs
                 (str/join ", " (map #(str (:source %) " -> " (:port %)) found)))

      :else (no-port-err ctx dirs sessions read-port-file))))

(defn route
  "Where a project-nrepl eval for CTX goes, as a Result. Pure given its inputs:
   SESSIONS (the live CIDER listing, or nil when none is available),
   WORK-TREES (the agent's worked git trees, or nil), READ-PORT-FILE
   (fn [dir] -> .nrepl-port text or nil).

   (ok {:port n :source s :directory d :session name-or-nil}), in order:
     1. the port argument (directory and session: the live session on that
        port when one exists, else the working directory)
     2. the live session whose project-dir contains the agent's worktree,
        longest project-dir winning, then the agent's own, never one above
        that worktree's git top-level (TREE-ROOT, fn [dir] -> root or nil)
     3. the worktree's own .nrepl-port
   else an err naming every session that exists. Two worktrees that resolve
   to different nREPLs are refused as ambiguous. Nothing falls back to the
   working directory once the agent is known to work elsewhere."
  [ctx {:keys [sessions work-trees read-port-file tree-root]
        :or {tree-root (constantly nil)}}]
  (if (some? (:eval-port ctx))
    (explicit-route ctx sessions read-port-file)
    (let [own?       #(and (:agent-id ctx) (= (:agent-id ctx) (:agent-id %)))
          own-first  (sort-by (complement own?) sessions)
          dirs       (work-dirs ctx work-trees sessions)
          by-session (distinct (keep #(session-for-dir own-first % (tree-root %)) dirs))]
      (cond
        (= 1 (count by-session)) (session-route (first by-session))

        (< 1 (count by-session))
        (ambiguous "more than one live CIDER session matches" dirs
                   (describe-sessions by-session))

        :else (port-file-route ctx dirs sessions read-port-file)))))

(defn- direct-eval
  "Evaluate CODE on the nREPL ROUTED names (its :port and :source) through
   CLIENT, an nrepl-client/INreplClient: no editor and no session listing are
   involved. Never throws."
  [client {:keys [port source]} code]
  (let [res (try (nc/nrepl-eval! client port code {})
                 (catch Throwable t
                   (r/err :eval-target/eval-failed
                          {:message (str (.getName (class t)) ": " (.getMessage t))})))]
    (if (r/ok? res)
      (r/ok (str "[nREPL port " port " from " source ", direct client]\n" (:ok res)))
      (update res :message #(str "nREPL on port " port " (from " source "): " %)))))

(defn- editor-eval
  "Evaluate CODE through EVAL-FN, the registered ICiderPort's eval verb (nil
   when none is registered), on the nREPL, directory and session ROUTED names,
   as ROUTED's :agent. Never throws."
  [eval-fn {:keys [port source directory session agent]} code]
  (if eval-fn
    (try
      (let [resp (eval-fn (cond-> {:code code :directory directory
                                   :port port :port_source source}
                            session (assoc :session_name session)
                            agent   (assoc :agent_id agent)))
            text (mcp-text resp)]
        (if (:isError resp)
          (r/err :eval-target/eval-failed
                 {:message (str "nREPL on port " port " (from " source "): " text)})
          (r/ok (str "[nREPL port " port " from " source "]\n" text))))
      (catch Throwable t
        (r/err :eval-target/eval-failed
               {:message (str "nREPL on port " port " (from " source "): "
                              (.getName (class t)) ": " (.getMessage t))})))
    (r/err :eval-target/unavailable
           {:message (str "refused: no cider port is registered on this host, so nothing can reach the nREPL on port "
                          port " (from " source ") for " directory
                          "; clojure_eval never falls back to the coordinator JVM")})))

;; eval-fn-source: (fn [] -> (fn [params] -> MCP response) | nil), the editor
;;   (ICiderPort) eval, used when no port argument is given.
;; read-port-file: (fn [dir] -> .nrepl-port text | nil); nil means `port-file-text`.
;; Optional keys, assoc'd onto the record (`kind->target` sets the live ones):
;;   :sessions-source (fn [] -> (fn [] -> [session ..] | nil) | nil), the live CIDER listing
;;   :work-trees      (fn [agent-id] -> #{git-top-level ..} | nil), the agent's worked trees
;;   :tree-root       (fn [dir] -> git top-level | nil)
;;   :nrepl-client    the nrepl-client/INreplClient a port argument's eval goes
;;                    through; absent, nrepl-client/shared
;; Absent, there are no sessions, no worked trees and no tree roots: routing is
;; then the port argument, else <cwd>/.nrepl-port, exactly as before.
(defrecord ProjectNreplTarget [eval-fn-source read-port-file]
  IEvalTarget
  (target-kind [_] :project-nrepl)
  (location [this ctx]
    (let [trees (some-> (:work-trees this) (apply [(:agent-id ctx)]))
          dirs  (work-dirs ctx trees nil)]
      (str "project nREPL for " (if (seq dirs) (str/join ", " dirs) "<no working directory>"))))
  (eval! [this ctx code]
    (let [dir (:cwd ctx)]
      (if (str/blank? dir)
        (r/err :eval-target/no-project-dir
               {:message "refused: the project nREPL target needs this agent's working directory, and the tool context has none"})
        ;; A port argument names its nREPL outright: that eval goes through
        ;; the direct client and never asks for the session listing, so an
        ;; absent editor cannot fail it.
        (let [explicit? (some? (:eval-port ctx))
              sessions  (when-not explicit?
                          (some-> (:sessions-source this) (apply []) (apply [])))
              trees     (some-> (:work-trees this) (apply [(:agent-id ctx)]))]
          (r/let-ok [routed (route ctx {:sessions       sessions
                                        :work-trees     trees
                                        :read-port-file (or read-port-file port-file-text)
                                        :tree-root      (or (:tree-root this) (constantly nil))})]
            (if explicit?
              (direct-eval (or (:nrepl-client this) nc/shared) routed code)
              (editor-eval (eval-fn-source)
                           (-> routed (update :directory #(or % dir)) (assoc :agent (:agent-id ctx)))
                           code))))))))

;; -----------------------------------------------------------------------------
;; :cljw
;; -----------------------------------------------------------------------------

;; runner: an ISandbox, cljw: absolute cljw path; nil means the ctx's, else the host's.
(defrecord CljwTarget [runner cljw]
  IEvalTarget
  (target-kind [_] :cljw)
  (location [_ ctx]
    (str "cljw in the sandbox rooted at "
         (or (get-in ctx [:sandbox :sandbox/root]) (:cwd ctx) "<no working directory>")))
  (eval! [_ ctx code]
    (try
      (let [sandbox (or (:sandbox ctx) (policy/resolve-policy true nil (:cwd ctx)))
            ctx' (assoc ctx
                        :sandbox sandbox
                        :sandbox-runner (or runner (:sandbox-runner ctx)
                                            (registry/resolve-backend sandbox))
                        :cljw (or cljw (:cljw ctx) (bwrap/which "cljw")))
            out (sandboxed/sandboxed-clojure-eval ctx' {:code code})]
        (if (string? out)
          (r/ok out)
          (r/err :eval-target/eval-failed {:message (str (:error out))})))
      (catch Throwable t
        (r/err :eval-target/refused {:message (str "refused: " (.getMessage t))})))))

;; -----------------------------------------------------------------------------
;; :coordinator
;; -----------------------------------------------------------------------------

(defn- coordinator-eval-ns
  "The namespace coordinator evals run in, with clojure.core referred."
  []
  (or (find-ns 'hive-agent.tools.eval-sandbox)
      (let [n (create-ns 'hive-agent.tools.eval-sandbox)]
        (binding [*ns* n] (clojure.core/refer-clojure))
        n)))

(defrecord CoordinatorTarget []
  IEvalTarget
  (target-kind [_] :coordinator)
  (location [_ _] "coordinator JVM (in-process, the shared live runtime)")
  (eval! [_ _ctx code]
    (let [sw (java.io.StringWriter.)]
      (try
        (let [form (read-string (str "(do " code "\n)"))
              v    (binding [*ns* (coordinator-eval-ns) *out* sw] (eval form))
              out  (str sw)]
          (r/ok (str (when (seq out) (str out "\n")) "=> " (pr-str v))))
        (catch Throwable t
          (r/err :eval-target/eval-failed
                 {:message (str (.getName (class t)) ": " (.getMessage t)
                                (let [out (str sw)] (when (seq out) (str "\nstdout: " out))))}))))))

;; -----------------------------------------------------------------------------
;; Selection
;; -----------------------------------------------------------------------------

(defn select-kind
  "The target kind for SETTING (keyword, string or nil) and SANDBOXED?.
   Sandboxed -> :cljw; nil -> :project-nrepl; a known kind -> itself;
   anything else -> nil."
  [setting sandboxed?]
  (let [k (when (some? setting) (keyword (name setting)))]
    (cond
      sandboxed?     :cljw
      (nil? k)       :project-nrepl
      (kinds k)      k
      :else          nil)))

(defn kind->target
  "The adapter for KIND, or nil for an unknown kind. The project nREPL target
   is wired to the live CIDER session listing, the agent's worked git trees
   (hive-agent.loop.worked-trees) and git's top-level lookup, so an eval
   routes to the session of the worktree the agent works in, and to the
   JVM-wide direct nREPL client (nrepl-client/shared) a port argument's eval
   goes through."
  [kind]
  (case kind
    :project-nrepl (assoc (->ProjectNreplTarget registered-cider-eval nil)
                          :sessions-source registered-cider-sessions
                          :work-trees worked/current
                          :tree-root git-tree-root
                          :nrepl-client nc/shared)
    :cljw          (->CljwTarget nil nil)
    :coordinator   (->CoordinatorTarget)
    nil))

(defn resolve-target
  "The IEvalTarget for a tool context. SETTING is an IEvalTarget (used as
   given), a kind keyword/string, or nil; see `select-kind`."
  [setting sandboxed?]
  (if (satisfies? IEvalTarget setting)
    setting
    (kind->target (select-kind setting sandboxed?))))

;; -----------------------------------------------------------------------------
;; Evaluation + audit
;; -----------------------------------------------------------------------------

(defn- shout-report!
  "Default audit sink: a hivemind :progress shout for the ctx's agent,
   routed through hive-agent.events.shout-filters, soft-resolved.
   No agent-id, no host -> no-op. Never throws."
  [{:keys [agent-id]} report]
  (when agent-id
    (try
      (let [message (str "clojure_eval -> " (or (some-> (:target report) name) "refused")
                         " (" (:location report) ")")
            data    {:message message :eval-target report}]
        (sf/shout! {:agent-id agent-id :event-type :progress :message message :data data}
                   (fn [_]
                     (when-let [shout! (requiring-resolve 'hive-mcp.hivemind.core/shout!)]
                       (shout! agent-id :progress data)))))
      (catch Throwable _ nil))))

(defn evaluate
  "Evaluate CODE through CTX's :eval-target and report where it went.
   OPTS :port is the tool's port argument; the project-nrepl target resolves
   it per call (`resolve-port`), so it reaches only this eval.

   Returns the tool result: a string whose first line names the target, or
   {:error msg} (refusal or failure; the message also names the target).
   Calls (:eval-report ctx) — default: a hivemind :progress shout — once per
   call with {:target kind|nil :location s :ok? bool :agent-id id}."
  ([ctx code] (evaluate ctx code nil))
  ([ctx code {:keys [port]}]
   (let [target (:eval-target ctx)
         report (or (:eval-report ctx) shout-report!)
         ctx    (cond-> ctx (some? port) (assoc :eval-port port))]
     (cond
       (str/blank? code)
       {:error "clojure_eval requires non-empty :code"}

       (nil? target)
       (let [msg (str "refused: this tool context has no eval target (known targets: "
                      (str/join ", " (map name (sort kinds)))
                      "); clojure_eval never falls back to the coordinator JVM")]
         (report ctx {:target nil :location "none" :ok? false :agent-id (:agent-id ctx)})
         {:error msg})

       :else
       (let [kind   (target-kind target)
             where  (location target ctx)
             header (str "[clojure_eval target: " (name kind) " - " where "]")
             result (eval! target ctx code)]
         (report ctx {:target kind :location where :ok? (r/ok? result) :agent-id (:agent-id ctx)})
         (if (r/ok? result)
           (str header "\n" (:ok result))
           {:error (str header "\n" (:message result))}))))))
