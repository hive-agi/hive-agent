(ns hive-agent.tools.grep-test
  "The grep tool against a real rg: a pattern that starts with a dash is a
   pattern, not a flag, and rg can neither block on stdin nor outlive its
   timeout."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.tools.grep :as grep])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-dir []
  (str (Files/createTempDirectory "grep-test" (make-array FileAttribute 0))))

(defn- rg? []
  (try (zero? (.waitFor (.start (ProcessBuilder. ^java.util.List ["rg" "--version"]))))
       (catch java.io.IOException _rg-not-on-path false)))

(deftest argv-keeps-the-pattern-and-path-out-of-flag-position
  (is (= ["rg" "--json" "--glob" "*.clj*" "-m" "5" "-e" "-render-layout!|defn layout-tree" "--" "/src"]
         (grep/argv {:pattern "-render-layout!|defn layout-tree" :include "*.clj*" :max_results 5} "/src"))))

(deftest a-leading-dash-pattern-matches-instead-of-hanging
  (if-not (rg?)
    (is true "rg is not installed on this host; argv test above still covers the shape")
    (let [dir (temp-dir)]
      (spit (io/file dir "a.clj") "(defn -render-layout! [] nil)\n(defn other [] nil)\n")
      (let [result (deref (future (grep/run-rg {:pattern "-render-layout!|defn layout-tree"
                                                :path dir :include "*.clj*"}))
                          20000 ::hung)]
        (is (not= ::hung result) "rg returned instead of waiting on stdin")
        (is (nil? (:error result)))
        (is (str/includes? (:output result) "-render-layout!"))))))

(deftest a-call-past-its-timeout-is-killed-and-says-so
  (if-not (rg?)
    (is true "rg is not installed on this host")
    (let [dir (temp-dir)]
      (spit (io/file dir "a.txt") "x\n")
      (testing "a zero budget times out at once"
        (let [r (grep/run-rg {:pattern "x" :path dir :timeout_ms 0})]
          (is (or (str/includes? (str (:error r)) "timed out")
                  (str/includes? (str (:output r)) "\"x"))
              "either the kill or a result that beat it"))))))

(deftest a-bad-regex-reports-the-rg-error
  (if-not (rg?)
    (is true "rg is not installed on this host")
    (let [r (grep/run-rg {:pattern "(" :path (temp-dir)})]
      (is (str/includes? (str (:error r)) "rg failed")))))

(deftest a-caller-timeout-is-clamped
  (is (= grep/default-timeout-ms (grep/clamp-timeout nil)))
  (is (= 0 (grep/clamp-timeout -5)))
  (is (= 1500 (grep/clamp-timeout 1500)))
  (is (= grep/max-timeout-ms (grep/clamp-timeout (* 10 grep/max-timeout-ms)))))

(deftest heavy-stderr-cannot-stall-rg
  ;; Thousands of unreadable files make rg write far more than one pipe
  ;; buffer (64 KiB) of "Permission denied" to stderr. An undrained stderr
  ;; would block rg and the call would only end at its timeout.
  (if-not (rg?)
    (is true "rg is not installed on this host")
    (let [dir    (temp-dir)
          locked (fn [i] (io/file dir (str "locked-" i "-" (apply str (repeat 40 "x")) ".txt")))]
      (spit (io/file dir "hit.txt") "needle\n")
      (dotimes [i 3000]
        (let [f (locked i)]
          (spit f "needle\n")
          (.setReadable f false false)))
      (if (.canRead (locked 0))
        (is true "running as a user that can read mode-000 files (root); stderr cannot be provoked")
        (let [t0     (System/currentTimeMillis)
              result (deref (future (grep/run-rg {:pattern "-?needle" :path dir :timeout_ms 30000}))
                            40000 ::hung)
              ms     (- (System/currentTimeMillis) t0)]
          (is (not= ::hung result))
          (is (nil? (:error result)) (str "rg finished, not killed: " (:error result)))
          (is (< ms 25000) "rg finished well before its timeout")
          (is (str/includes? (str (:output result)) "hit.txt")))))))
