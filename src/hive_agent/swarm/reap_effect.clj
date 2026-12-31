;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.reap-effect
  "Run-scoped process reaping. Process table, signal and grace are injected ports."
  (:require [hive-agent.swarm.reap :as reap]
            [hive-agent.swarm.run-facts :as facts]
            [clojure.string :as str]))

(defn proc-cmdline
  "PID's whole argv (argv[0] first) from <PROC-ROOT>/<pid>/cmdline (default
   /proc), split on NUL, or nil when there is no such file, it is empty (a
   zombie or kernel thread) or it cannot be read. Unlike
   ProcessHandle.Info.arguments(), which the JDK leaves EMPTY once the
   command line passes 4 KB, this reads the whole file."
  ([pid] (proc-cmdline "/proc" pid))
  ([proc-root pid]
   (try
     (let [f (java.io.File. (str proc-root "/" pid "/cmdline"))]
       (when (.exists f)
         (let [bs ^bytes (java.nio.file.Files/readAllBytes (.toPath f))]
           (when (pos? (alength bs))
             (str/split (String. bs java.nio.charset.StandardCharsets/UTF_8) #"\u0000")))))
     (catch Exception _ nil))))

(defn- handle-rows
  "Every process the JVM can describe: {:pid :ppid :exe :args :started-at}.
   :args is Info.arguments(), empty when the JDK truncated the command line."
  []
  (->> (iterator-seq (.iterator (java.lang.ProcessHandle/allProcesses)))
       (keep (fn [^java.lang.ProcessHandle handle]
               (let [info (.info handle)
                     exe (.orElse (.command info) nil)
                     start (.orElse (.startInstant info) nil)]
                 (when (and exe start)
                   {:pid (.pid handle)
                    :ppid (some-> handle .parent (.orElse nil) .pid)
                    :exe exe
                    :args (vec (.orElse (.arguments info) (make-array String 0)))
                    :started-at start}))))
       vec))

(defn table-rows
  "Process rows {:pid :ppid :exe :argv :argv-complete? :cmd :started-at} from
   HANDLES ({:pid :ppid :exe :args :started-at}), each argv read in full
   through READ-CMDLINE (fn [pid]) -> whole argv incl. argv[0], or nil. When
   that cannot read it, the JDK's :args stand in; when those are empty too
   the argv is unknown and :argv-complete? is false, so nobody may conclude
   that a marker is absent from it. Pure given READ-CMDLINE."
  [handles read-cmdline]
  (mapv (fn [{:keys [pid exe args] :as h}]
          (let [full (try (read-cmdline pid) (catch Throwable _ nil))
                argv (if (seq full) (vec (rest full)) (vec args))]
            (-> (dissoc h :args)
                (assoc :argv argv
                       :argv-complete? (boolean (or (seq full) (seq args)))
                       :cmd (str/join " " (cons exe argv))))))
        handles))

(defn process-table
  "The OS process table. Ports: :handles (fn []) and :read-cmdline (fn [pid]);
   default the JVM's ProcessHandle list and the full /proc cmdline."
  ([] (process-table {:handles handle-rows :read-cmdline proc-cmdline}))
  ([{:keys [handles read-cmdline]}]
   (table-rows (handles) read-cmdline)))

(defn signal! [pid started-at signal]
  (when-let [^java.lang.ProcessHandle handle
             (.orElse (java.lang.ProcessHandle/of (long pid)) nil)]
    (when (and (instance? java.time.Instant started-at)
               (= started-at (.orElse (.startInstant (.info handle)) nil))
               (not= pid (.pid (java.lang.ProcessHandle/current))))
      (case signal
        :term (.destroy handle)
        :kill (.destroyForcibly handle)))))

(def default-ports {:process-table process-table
                    :signal! signal!
                    :sleep! #(Thread/sleep (long %))})

(defn reap-run!
  "Consume a run's facts once. Signal only JVMs still bearing the selected
   birth instant immediately before each signal; PID reuse must not redirect
   either SIGTERM or SIGKILL. Ports: process-table, signal!, sleep!."
  ([run-id] (reap-run! run-id default-ports 1000))
  ([run-id ports grace-ms]
   (try
     (when-let [owned (facts/take-facts! run-id)]
       (let [candidates (reap/plan owned ((:process-table ports)))
             same-process? (fn [{:keys [pid started-at]}]
                             (and (some? started-at)
                                  (some #(and (= pid (:pid %))
                                              (= started-at (:started-at %))
                                              (reap/jvm? %))
                                        ((:process-table ports)))))]
         (doseq [{:keys [pid started-at] :as candidate} candidates
                 :when (same-process? candidate)]
           ((:signal! ports) pid started-at :term))
         (when (seq candidates)
           ((:sleep! ports) grace-ms)
           (doseq [{:keys [pid started-at] :as candidate} candidates
                   :when (same-process? candidate)]
             ((:signal! ports) pid started-at :kill)))
         candidates))
     (finally (facts/release-run! run-id)))))
