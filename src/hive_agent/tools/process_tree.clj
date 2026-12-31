(ns hive-agent.tools.process-tree
  "Process-tree walks for tool-spawned shells.

   `descendant-handles` lists the live descendants of a Process. On Linux it
   reads /proc/<pid>/task/*/children from the root down, so a walk costs
   O(descendants). ProcessHandle.descendants scans every process on the host:
   410 ms per call with 736 processes on 2026-10-20, paid by every running
   bash tool call."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.lang ProcessHandle]
           [java.nio.file Files]))

(def ^:private max-walk
  "Upper bound on PIDs visited in one walk, so a fork bomb cannot pin the caller."
  4096)

(def ^:private procfs-children?
  "True when the kernel exposes /proc/<pid>/task/<tid>/children (Linux with
   CONFIG_PROC_CHILDREN)."
  (delay (let [pid (.pid (ProcessHandle/current))]
           (.exists (io/file (str "/proc/" pid "/task/" pid "/children"))))))

(defn- procfs-children
  "Direct child PIDs of `pid`, read from /proc/<pid>/task/*/children (PIDs
   separated by single spaces). Read with Files/readAllBytes: `slurp` calls
   FileInputStream.available, which fails with EINVAL on these files. A task
   or process that exits mid-read contributes nothing: its children were
   reparented and are not ours."
  [pid]
  (into []
        (comp (map #(io/file % "children"))
              (mapcat (fn [^java.io.File f]
                        (try (.split (String. (Files/readAllBytes (.toPath f))) " ")
                             (catch java.io.IOException _task-exited-mid-read nil))))
              (keep #(parse-long (str/trim %))))
        (.listFiles (io/file (str "/proc/" pid "/task")))))

(defn- start-instant [^ProcessHandle h]
  (.orElse (.startInstant (.info h)) nil))

(defn- born-after?
  "True unless both instants are known and `child` started before `parent`.
   Guards a reused PARENT pid: children of the original holder of that pid
   are older than the process that holds it now. A reused CHILD pid is
   younger than its listed parent, so descendant-handles checks parentage
   for that. ProcessHandle.descendants applies the same start-time rule."
  [child parent]
  (or (nil? child) (nil? parent) (not (.isBefore ^java.time.Instant child ^java.time.Instant parent))))

(defn descendant-handles
  "Live ProcessHandles of every descendant of `proc`, breadth first. A PID
   listed in a children file can exit and be reused before ProcessHandle/of
   runs, so a handle is kept only while its parent is still the PID whose
   children file listed it and it was not born before that parent."
  [^Process proc]
  (if @procfs-children?
    (let [root (.toHandle proc)
          enqueue (fn [queue parent-pid parent-start]
                    (into queue (map #(vector % parent-pid parent-start)) (procfs-children parent-pid)))]
      (loop [queue (enqueue [] (.pid proc) (start-instant root))
             i 0 seen #{} out []]
        (if (and (< i (count queue)) (< i max-walk))
          (let [[pid parent-pid parent-start] (nth queue i)
                h (when-not (seen pid) (.orElse (ProcessHandle/of pid) nil))
                start (some-> h start-instant)]
            (if (and h
                     (= parent-pid (some-> (.orElse (.parent h) nil) .pid))
                     (born-after? start parent-start))
              (recur (enqueue queue pid start) (inc i) (conj seen pid) (conj out h))
              (recur queue (inc i) (conj seen pid) out)))
          out)))
    (-> proc .toHandle .descendants .toList)))
