;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.stall-probe
  "What a stalled run is doing, captured once when its first :blocked shout
   fires (hive-agent.loop.bb-agentic/check-stall!).

   The probe is a port (IStallProbe). The live probe (LiveProbe) answers:
     :stacks  the run thread's stack, then the threads registered as doing
              the run's work (the LLM deadline worker, the tool batch
              workers), each trimmed to max-frames frames.
     :procs   when the phase is :tools: every tool process registered for the
              agent (native bash), its pid tree and each pid's command line
              and open fds, read from /proc with Files/readAllBytes and
              Files/readSymbolicLink (slurp fails with EINVAL on procfs).
   Every list is bounded (max-threads, max-frames, max-procs, max-fds) and
   run-bounded! bounds the time and never throws.

   The registry is keyed by agent id, so concurrent runs (and tests) never
   see one another's threads or processes."
  (:require [clojure.string :as str]
            [taoensso.timbre :as log])
  (:import [java.nio.file Files Paths]))

;; =============================================================================
;; Bounds
;; =============================================================================

(def max-threads "Most stacks one probe captures." 4)
(def max-frames "Most frames kept per stack." 24)
(def max-procs "Most processes one probe reads, over all trees." 8)
(def max-fds "Most open fds listed per process." 16)
(def max-cmdline-chars "Longest command line kept." 200)
(def summary-max-chars "Longest one-line summary." 1000)
(def default-timeout-ms "How long the stall watch waits for a probe." 2000)

(defn- truncate [n s]
  (when (string? s) (if (> (count s) n) (subs s 0 n) s)))

;; =============================================================================
;; Registry: the run's work, by agent id
;; =============================================================================

(defonce ^:private live* (atom {}))

(defn- prune [m agent-id]
  (let [e (get m agent-id)]
    (if (and (empty? (:threads e)) (empty? (:pids e))) (dissoc m agent-id) m)))

(defn registered
  "The threads ({Thread kind}) and tool processes ({pid info}) registered
   for `agent-id`, or nil."
  [agent-id]
  (get @live* agent-id))

(defn call-registered
  "Call `f` with the current thread registered as `kind` work (:llm, :tool)
   of `agent-id` until it returns. A nil agent id just calls `f`."
  [agent-id kind f]
  (if (nil? agent-id)
    (f)
    (let [t (Thread/currentThread)]
      (swap! live* assoc-in [agent-id :threads t] kind)
      (try (f)
           (finally
             (swap! live* #(prune (update-in % [agent-id :threads] dissoc t) agent-id)))))))

(defn register-process!
  "Register tool process `pid` ({:tool :command} info) for `agent-id`."
  [agent-id pid info]
  (when (and agent-id pid)
    (swap! live* assoc-in [agent-id :pids pid] info))
  nil)

(defn unregister-process!
  [agent-id pid]
  (when (and agent-id pid)
    (swap! live* #(prune (update-in % [agent-id :pids] dissoc pid) agent-id)))
  nil)

;; =============================================================================
;; Stacks (pure projections + one read)
;; =============================================================================

(defn frame-str
  [^StackTraceElement f]
  (str (.getClassName f) "." (.getMethodName f)
       (when (pos? (.getLineNumber f)) (str ":" (.getLineNumber f)))))

(defn trim-frames
  "Frame strings without clojure.lang plumbing, at most max-frames. Pure."
  [frames]
  (into [] (comp (remove #(str/starts-with? % "clojure.lang.")) (take max-frames)) frames))

(defn thread-stack
  [^Thread t kind]
  {:thread (.getName t)
   :kind   kind
   :state  (str (.getState t))
   :frames (trim-frames (map frame-str (.getStackTrace t)))})

;; =============================================================================
;; /proc (Files/readAllBytes, never slurp)
;; =============================================================================

(defn- path [^String s] (Paths/get s (make-array String 0)))

(defn- read-bytes ^bytes [^String p]
  (try (Files/readAllBytes (path p))
       (catch Throwable _unreadable nil)))

(defn cmdline-text
  "A /proc/<pid>/cmdline block (NUL separated) as one line. Pure."
  [^bytes bs]
  (when bs
    (truncate max-cmdline-chars (str/trim (str/replace (String. bs "UTF-8") "\u0000" " ")))))

(defn- children [root pid]
  (into []
        (comp (keep #(read-bytes (str % "/children")))
              (mapcat #(str/split (str/trim (String. ^bytes %)) #"\s+"))
              (keep parse-long))
        (.listFiles (java.io.File. (str root "/" pid "/task")))))

(defn- open-fds [root pid]
  (let [dir (str root "/" pid "/fd")]
    (->> (.list (java.io.File. dir))
         (keep parse-long)
         sort
         (take max-fds)
         (mapv (fn [n]
                 {:fd     n
                  :target (try (str (Files/readSymbolicLink (path (str dir "/" n))))
                               (catch Throwable _gone "?"))})))))

(defn process-tree
  "`pid` and its descendants under procfs `root`, breadth first, at most
   `limit`: each {:pid :parent :cmdline :fds}."
  [root pid limit]
  (loop [queue (conj clojure.lang.PersistentQueue/EMPTY [pid nil])
         seen  #{}
         out   []]
    (if (or (empty? queue) (>= (count out) limit))
      out
      (let [[p parent] (peek queue)]
        (if (seen p)
          (recur (pop queue) seen out)
          (recur (into (pop queue) (map #(vector % p)) (children root p))
                 (conj seen p)
                 (conj out (cond-> {:pid     p
                                    :cmdline (cmdline-text (read-bytes (str root "/" p "/cmdline")))
                                    :fds     (open-fds root p)}
                             parent (assoc :parent parent)))))))))

;; =============================================================================
;; Port
;; =============================================================================

(defprotocol IStallProbe
  (capture [this req]
    "What the run is doing. `req` is {:agent-id :thread (the run thread or
     nil) :phase (blocked-phase-data)}. Returns {:stacks [..] :procs [..]}."))

(defrecord LiveProbe [root]
  IStallProbe
  (capture [_ {:keys [agent-id thread phase]}]
    (let [reg     (registered agent-id)
          threads (->> (concat (when (instance? Thread thread) [[thread :run]])
                               (remove #(identical? thread (key %)) (:threads reg)))
                       (take max-threads))
          stacks  (mapv (fn [[t kind]] (thread-stack t kind)) threads)]
      (cond-> {:stacks stacks}
        (= :tools (:phase phase))
        (assoc :procs
               (loop [roots (seq (:pids reg)) budget max-procs out []]
                 (if (or (nil? roots) (<= budget 0))
                   out
                   (let [[pid info] (first roots)
                         tree       (process-tree root pid budget)]
                     (recur (next roots) (- budget (count tree))
                            (conj out (assoc info :pid pid :tree tree)))))))))))

(defn live-probe
  "The probe reading this JVM's threads and procfs under `root` (default /proc)."
  ([] (live-probe "/proc"))
  ([root] (->LiveProbe root)))

;; =============================================================================
;; Bounded run and the shout's words
;; =============================================================================

(defn- jdk-frame? [s]
  (some #(str/starts-with? s %) ["java." "jdk." "sun."]))

(defn summary
  "One line naming the top application frames of each stack and each tool
   process tree. Pure."
  [{:keys [stacks procs]}]
  (truncate summary-max-chars
            (str/join "; "
                      (concat
                       (for [{:keys [thread kind frames]} stacks
                             :let [app (remove jdk-frame? frames)]]
                         (str (some-> kind name) " " thread ": "
                              (str/join " < " (take 3 (if (seq app) app frames)))))
                       (for [{:keys [tool pid tree]} procs]
                         (str (or tool "tool") " pid " pid ": "
                              (str/join ", " (for [{:keys [pid cmdline fds]} tree]
                                               (str pid " `" cmdline "` fds " (count fds))))))))))

(defn run-bounded!
  "Run `probe` on `req` for at most `timeout-ms`: {:probe m} (m carries
   :elapsed-ms) or {:probe-error text}. Never throws."
  [probe req timeout-ms]
  (try
    (let [t0  (System/nanoTime)
          fut (future (capture probe req))
          r   (deref fut (long timeout-ms) ::timeout)]
      (cond
        (= ::timeout r) (do (future-cancel fut)
                            {:probe-error (str "probe timed out after " timeout-ms " ms")})
        (map? r)        {:probe (assoc r :elapsed-ms (quot (- (System/nanoTime) t0) 1000000))}
        :else           {:probe-error "probe answered no map"}))
    (catch Throwable t
      (let [c (or (.getCause t) t)]
        (log/debug c "[stall-probe] probe failed")
        {:probe-error (str (.getName (class c)) ": " (ex-message c))}))))

(defn shout-data
  "The keys a :blocked shout gains from a run-bounded! answer. Pure."
  [{:keys [probe probe-error]}]
  (cond-> {}
    probe       (assoc :probe probe :probe-summary (summary probe))
    probe-error (assoc :probe-error probe-error)))
