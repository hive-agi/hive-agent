(ns hive-agent.tools.grep
  "The ripgrep call behind the `grep` tool, shared by the native tier
   (hive-agent.tools.bridge) and the sandboxed tier (hive-agent.tools.sandboxed).

   Three things keep one grep call from wedging a ling:
     - the pattern rides behind `-e` and the path behind `--`, so a pattern
       that starts with a dash is never parsed as a flag (a bare
       `-render-layout!` once made rg wait on stdin for twenty minutes)
     - stdin comes from /dev/null, so rg can never block reading it
     - the call has a wall timeout, after which the process tree is killed"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m])
  (:import [java.lang ProcessBuilder$Redirect ProcessHandle]
           [java.util.concurrent TimeUnit]))

(def default-timeout-ms
  "Wall budget for one rg call. rg over a repository answers in seconds."
  60000)

(def ^:private output-limit 30000)

(defn argv
  "The rg argv for a grep call over PATH."
  [{:keys [pattern include max_results]} path]
  (-> (cond-> ["rg" "--json"]
        include     (conj "--glob" include)
        max_results (conj "-m" (str max_results)))
      (conj "-e" (str pattern) "--" path)))

(defn- destroy-tree! [^Process proc]
  (doseq [^ProcessHandle d (-> proc .toHandle .descendants .toList)]
    (.destroyForcibly d))
  (.destroyForcibly proc))

(defn- cap [^String s]
  (if (> (count s) output-limit)
    (str (subs s 0 output-limit) "\n...[truncated]")
    s))

(def max-timeout-ms
  "Ceiling on a caller-supplied timeout_ms: no grep call may hold a ling longer."
  300000)

(def ^:private error-limit 4000)

(defn clamp-timeout
  "The wall budget for a call asking for TIMEOUT-MS: the default when absent,
   never negative, never above max-timeout-ms."
  [timeout-ms]
  (-> (long (or timeout-ms default-timeout-ms))
      (max 0)
      (min max-timeout-ms)))

(defn- cap-error [^String s]
  (if (> (count s) error-limit)
    (str (subs s 0 error-limit) "\n...[truncated]")
    s))

(defn run-rg
  "Run rg on the host for ARGS ({:pattern :path :include :max_results
   :timeout_ms}). Returns {:output s}, or {:error s} with the partial :output
   when the call timed out. stdout and stderr are each drained on their own
   thread, so a flood of stderr (thousands of unreadable files) can never fill
   the pipe and stall rg; the caller's timeout is clamped to max-timeout-ms."
  [{:keys [path timeout_ms] :as args}]
  (let [timeout (clamp-timeout timeout_ms)
        proc    (.start (doto (ProcessBuilder. ^java.util.List (argv args (or path ".")))
                          (.redirectInput (ProcessBuilder$Redirect/from (io/file "/dev/null")))))
        out     (future (slurp (.getInputStream proc)))
        err     (future (slurp (.getErrorStream proc)))
        done?   (.waitFor proc timeout TimeUnit/MILLISECONDS)
        _       (when-not done? (destroy-tree! proc))
        output  (cap (deref out 1000 ""))]
    (cond
      (not done?)
      {:output output :error (str "grep timed out after " timeout " ms; rg was killed")}

      (and (= 2 (.exitValue proc)) (str/blank? output))
      {:error (str "rg failed (exit 2): " (cap-error (str/trim (deref err 1000 ""))))}

      :else
      {:output output})))

;; =============================================================================
;; Contracts
;; =============================================================================

(def GrepArgs
  "The grep tool's arguments as the model sends them, open: the bridge
   passes the whole flat argument map."
  [:map
   [:pattern {:optional true} :any]
   [:path {:optional true} [:maybe :string]]
   [:include {:optional true} [:maybe :string]]
   [:max_results {:optional true} [:maybe :int]]
   [:timeout_ms {:optional true} [:maybe :int]]])

(def Argv
  "An rg argv: rg first, the pattern behind -e and the path behind --, so
   neither is ever read as a flag."
  [:and
   [:vector :string]
   [:fn {:error/message "rg --json first"} #(= ["rg" "--json"] (subvec % 0 2))]
   [:fn {:error/message "-e <pattern> -- <path> last"}
    #(let [n (count %)] (and (>= n 6) (= "-e" (nth % (- n 4))) (= "--" (nth % (- n 2)))))]])

(def GrepResult
  "What one rg call answers: its output, or an error (with the partial
   output when the call timed out)."
  [:or
   [:map {:closed true} [:output :string]]
   [:map {:closed true} [:error :string]]
   [:map {:closed true} [:output :string] [:error :string]]])

(m/=> argv [:=> [:cat GrepArgs :string] Argv])
(m/=> clamp-timeout [:=> [:cat [:maybe :int]] [:int {:min 0 :max 300000}]])
(m/=> run-rg [:=> [:cat GrepArgs] GrepResult])
