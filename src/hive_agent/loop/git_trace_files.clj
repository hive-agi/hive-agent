;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.git-trace-files
  "Private trace storage. Only published roots with an acquirable owner lock
   can be swept. Individual shell traces have a separate inherited lock."
  (:require [clojure.java.io :as io]
            [taoensso.timbre :as log])
  (:import [java.nio.channels FileChannel OverlappingFileLockException]
           [java.nio.file CopyOption Files LinkOption OpenOption Path StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(def ^:private prefix "hive-git-trace-owned-")
(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn delete-tree!
  "Remove a private trace directory without following symbolic links."
  [^Path dir]
  (when (Files/exists dir no-follow)
    (with-open [paths (Files/walk dir (make-array java.nio.file.FileVisitOption 0))]
      (run! #(Files/deleteIfExists %) (reverse (iterator-seq (.iterator paths)))))))

(defn- attrs [modes]
  (into-array FileAttribute [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString modes))]))

(defn- private-file! ^Path [^Path path]
  (Files/createFile path (attrs "rw-------")))

(defn- owner-channel ^FileChannel [^Path path]
  (FileChannel/open path (into-array OpenOption [StandardOpenOption/WRITE LinkOption/NOFOLLOW_LINKS])))

(defonce ^:private local-locks (atom {}))

(defn- sweep-one! [^Path root]
  (let [owner (.resolve root "owner")]
    (when (and (Files/isDirectory root no-follow)
               (Files/isRegularFile owner no-follow))
      (try
        (with-open [channel (owner-channel owner)
                    lock (.tryLock channel)]
          (when lock (delete-tree! root)))
        (catch OverlappingFileLockException _active nil)
        (catch Exception e (log/debug e "[git-trace] could not check stale trace ownership"))))))

(defn sweep!
  "Sweep only published roots with an available owner lock. Skip this JVM's
   active roots without opening their owner file: on POSIX closing another fd
   to the same inode can release this process's file locks."
  [^Path tmp]
  (locking local-locks
    (swap! local-locks #(into {} (filter (fn [[_ ^java.nio.channels.FileLock lock]] (.isValid lock))) %))
    (with-open [dirs (Files/newDirectoryStream tmp (str prefix "*"))]
      (run! sweep-one! (remove #(contains? @local-locks %) dirs)))))

(defn- publish-root! [^Path tmp]
  (let [init (Files/createTempDirectory tmp "hive-git-trace-init-" (attrs "rwx------"))
        path (.resolve tmp (str prefix (random-uuid)))]
    (try
      (let [channel (owner-channel (private-file! (.resolve init "owner")))]
        (try
          (let [lock (.lock channel)]
            (locking local-locks
              (Files/move init path (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
              (swap! local-locks assoc path lock))
            ;; The OS releases the retained lock on exit, even SIGKILL.
            {:path path :channel channel :lock lock})
          (catch Exception e (.close channel) (throw e))))
      (finally (delete-tree! init)))))

(defonce ^:private host
  (delay (let [tmp (.toPath (io/file (System/getProperty "java.io.tmpdir")))]
           (sweep! tmp)
           (publish-root! tmp))))

(defn init!
  "Initialize trace storage and sweep at host start. Tracing can be unavailable
   (e.g. no POSIX mode support) without preventing shell execution."
  []
  (try @host
       (catch Exception e (log/debug e "[git-trace] private trace storage unavailable") nil)))

(defn agent-dir! ^Path []
  (when-let [path (:path (init!))]
    (Files/createTempDirectory ^Path path "run-" (attrs "rwx------"))))

(defn new-trace! [^Path dir]
  (.toFile (private-file! (.resolve dir (str (random-uuid))))))

(defonce ^:private flock-path
  (delay (some (fn [path] (when (.canExecute (io/file path)) path)) ["/usr/bin/flock" "/bin/flock"])))

(defn shell-argv
  "Hold the trace file's exclusive flock across bash and descendants that
   inherit its descriptors. Return nil if a wrapper is unavailable."
  [argv file]
  (when (and file @flock-path)
    (let [[outer inner] (split-with #(not= "bash" %) argv)]
      (when (seq inner)
        (into (into (vec outer) [@flock-path "--no-fork" (str file)]) inner)))))

(defn idle?
  "Check whether the shell's inherited lock is gone. False if the platform
   has no flock or the check fails. Never call before the launch has returned."
  [file]
  (when @flock-path
    (try
      (let [pb (ProcessBuilder. ^java.util.List [@flock-path "-n" "0"])]
        (.redirectInput pb (java.lang.ProcessBuilder$Redirect/from file))
        (.redirectOutput pb java.lang.ProcessBuilder$Redirect/DISCARD)
        (.redirectError pb java.lang.ProcessBuilder$Redirect/DISCARD)
        (zero? (.waitFor (.start pb))))
      (catch java.io.IOException _unavailable false))))
