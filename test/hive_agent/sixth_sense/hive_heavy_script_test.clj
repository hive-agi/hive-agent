(ns hive-agent.sixth-sense.hive-heavy-script-test
  "bin/hive-heavy against a fake systemd-run and a private lock directory.
   an earlier bug report: systemd-run expanded $VARS in the
   command line; it must pass --expand-environment=no.
   an earlier bug report: a queued call printed nothing about who
   held the slots; it prints one line naming the holders while it waits."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def script (str (System/getProperty "user.dir") "/bin/hive-heavy"))

(defn- temp-dir [p]
  (str (Files/createTempDirectory p (make-array FileAttribute 0))))

(defn- fake-systemd-run
  "A `systemd-run` on PATH that knows --expand-environment (its --help says
   so), records its argv to LOG, then runs the command after the systemd
   options."
  [bin log]
  (let [f (io/file bin "systemd-run")]
    (spit f (str "#!/usr/bin/env bash\n"
                 "[ \"${1:-}\" = --help ] && { echo '     --expand-environment=BOOL'; exit 0; }\n"
                 "printf '%s\\n' \"$@\" > " log "\n"
                 "while [ $# -gt 0 ]; do case \"$1\" in --*|-p) [ \"$1\" = -p ] && shift; shift;; *) break;; esac; done\n"
                 "exec \"$@\"\n"))
    (.setExecutable f true)))

(defn- env [bin locks qdir & {:as more}]
  (merge (into {} (System/getenv))
         {"PATH" (str bin ":" (System/getenv "PATH"))
          "HIVE_HEAVY_SLOTS" "1" "HIVE_HEAVY_MIN_AVAIL_GB" "0"
          "HIVE_HEAVY_LOCK_DIR" locks "HIVE_HEAVY_QUEUE_DIR" qdir
          "HIVE_AGENT_ID" "ling-b"}
         more))

(deftest systemd-run-gets-expand-environment-no
  (let [bin (temp-dir "hh-bin") locks (temp-dir "hh-locks") qdir (temp-dir "hh-q")
        log (str bin "/argv")]
    (fake-systemd-run bin log)
    (let [r (sh/sh script "echo" "$HOME" :env (env bin locks qdir))]
      (is (= 0 (:exit r)) (:err r))
      (is (some #{"--expand-environment=no"} (str/split-lines (slurp log))))
      (is (str/includes? (:out r) "$HOME") "the literal $HOME reaches the command"))))

(deftest a-queued-call-names-the-slot-holders-once
  (let [bin (temp-dir "hh-bin") locks (temp-dir "hh-locks") qdir (temp-dir "hh-q")
        log (str bin "/argv")]
    (fake-systemd-run bin log)
    ;; another ling holds slot 0 (flock in a background shell) and is marked running
    (spit (io/file qdir "ling-a.4242") "running")
    (let [holder (.start (ProcessBuilder. ["flock" (str locks "/hive-heavy.0.lock") "sleep" "3"]))
          _      (Thread/sleep 300)
          r      (sh/sh script "true" :env (env bin locks qdir "HIVE_HEAVY_POLL_S" "1"))]
      (.waitFor holder)
      (is (= 0 (:exit r)) (:err r))
      (let [lines (filter #(str/includes? % "queued") (str/split-lines (:err r)))]
        (is (= 1 (count lines)) (:err r))
        (is (str/includes? (first lines) "ling-a") "names the holder")))))
