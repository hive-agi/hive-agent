;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.git-trace-files-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.loop.git-trace-files :as trace])
  (:import [java.nio.file Files LinkOption Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(deftest sweep-keeps-a-locked-host-and-legacy-directories
  (let [tmp (Files/createTempDirectory "trace-sweep-test" (make-array FileAttribute 0))
        legacy (.resolve tmp "hive-git-trace-legacy")
        unknown (.resolve tmp "hive-git-trace-owned-unproved")]
    (try
      (Files/createDirectory legacy (make-array FileAttribute 0))
      (Files/createDirectory unknown (make-array FileAttribute 0))
      (let [{:keys [^Path path lock channel]} (#'trace/publish-root! tmp)
            file (trace/new-trace! path)]
        (with-open [_channel channel _lock lock]
          (is (= "rw-------" (PosixFilePermissions/toString
                               (Files/getPosixFilePermissions (.toPath file) (make-array LinkOption 0)))))
          (trace/sweep! tmp)
          (is (.isFile file)))
        (trace/sweep! tmp)
        (is (not (.exists (.toFile path))))
        (is (.isDirectory (.toFile legacy)))
        (is (.isDirectory (.toFile unknown))))
      (finally (trace/delete-tree! tmp)))))

(deftest shell-lock-lives-as-long-as-an-inherited-descriptor
  (let [tmp (Files/createTempDirectory "trace-lock-test" (make-array FileAttribute 0))
        file (trace/new-trace! tmp)]
    (try
      (when-let [argv (trace/shell-argv ["bash" "-c" "echo ready; read -r done"] file)]
        (let [proc (.start (ProcessBuilder. ^java.util.List argv))]
          (try
            (with-open [in (.inputReader proc)]
              (is (= "ready" (.readLine in)))
              (is (not (trace/idle? file))))
            (finally
              (.close (.getOutputStream proc))
              (when-not (.waitFor proc 5 java.util.concurrent.TimeUnit/SECONDS)
                (.destroyForcibly proc))))))
      ;; No flock is a supported fallback; it must never claim safe cleanup.
      (is (= (boolean (trace/shell-argv ["bash" "-c" "true"] file))
             (boolean (trace/idle? file))))
      (finally (trace/delete-tree! tmp)))))
