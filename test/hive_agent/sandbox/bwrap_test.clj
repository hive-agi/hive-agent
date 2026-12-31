(ns ^:host-kernel hive-agent.sandbox.bwrap-test
  "The real boundary. The subject IS the integration with the host kernel, so
   this runs bubblewrap for real on temporary directories; it touches nothing
   outside them. On a host without a working bwrap every test here fails
   loudly through `boundary-present`, because a green run that confined
   nothing would be the exact false assurance a sandbox must not give."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sandbox.bwrap :as bwrap]
            [hive-agent.sandbox.policy :as policy]
            [hive-agent.sandbox.port :as port])
  (:import [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute]))

(def sb (bwrap/sandbox))

(defn- temp-dir [prefix]
  (str (.toRealPath (Files/createTempDirectory prefix (make-array FileAttribute 0))
                    (make-array LinkOption 0))))

(defn- sh [root command & {:as opts}]
  (port/exec! sb (policy/resolve-policy (merge {:sandbox/root root} (:policy opts)) nil nil)
              (merge {:argv ["bash" "-c" command] :cwd root} (dissoc opts :policy))))

(defn- git! [dir & args]
  (let [p (.start (doto (ProcessBuilder. ^java.util.List (into ["git" "-C" dir] args))
                    (.redirectErrorStream true)))]
    (slurp (.getInputStream p))
    (.waitFor p)))

(deftest boundary-present
  (is (port/available? sb) "bwrap must work on this host for the sandbox to mean anything"))

(deftest the-root-is-writable-and-nothing-else-is
  (let [root    (temp-dir "sbx-root")
        outside (temp-dir "sbx-outside")]
    (is (zero? (:exit (sh root "echo hi > inside.txt"))))
    (is (= "hi\n" (slurp (io/file root "inside.txt"))))
    (sh root (str "echo x > " outside "/escape; echo x > /etc/escape"))
    (is (not (.exists (io/file outside "escape"))) "a host dir outside the root is not the host's inside")))

(deftest the-host-home-and-its-secrets-are-absent
  ;; The test alias points user.home at a scratch dir, so the operator's real
  ;; home comes from the environment: that is the one whose secrets matter.
  ;;
  ;; bin/run-tests seeds that scratch home with the build caches the resolver
  ;; needs, so the honest question is not "is it empty" but "is anything in
  ;; there that policy did not put there". The allowed set is DERIVED from
  ;; policy/home-caches, so adding a cache there cannot silently widen this.
  (let [root      (temp-dir "sbx-root")
        real-home (System/getenv "HOME")
        home      (System/getProperty "user.home")
        allowed   (into #{} (map #(first (str/split % #"/"))) policy/home-caches)
        {:keys [output]} (sh root (str "ls -A " home "; echo --; ls " real-home "/.ssh " real-home
                                       "/.password-store 2>&1; echo HOME=$HOME"))
        listed    (->> (str/split-lines output)
                       (take-while #(not= "--" %))
                       (remove str/blank?))]
    (is (every? allowed listed)
        (str "only declared read-only caches may appear in the sandbox home, saw " (pr-str listed)))
    (is (= 2 (count (re-seq #"No such file or directory" output))) output)
    (is (str/includes? output (str "HOME=" home)))
    (is (not (str/includes? output "id_")) "no key file names leak")))

(deftest no-network-no-docker-socket-no-inherited-environment
  (let [root (temp-dir "sbx-root")
        {:keys [output]} (sh root (str "(exec 3<>/dev/tcp/1.1.1.1/53) 2>&1 && echo NET-OPEN;"
                                       "test -e /run/docker.sock -o -e /var/run/docker.sock && echo DOCKER;"
                                       "env"))]
    (is (not (str/includes? output "NET-OPEN")))
    (is (not (str/includes? output "DOCKER")))
    (is (not (re-find #"(?m)^(PASSWORD_STORE|SSH_AUTH_SOCK|.*API_KEY|.*TOKEN)=" output)))))

(deftest a-worktree-commits-but-cannot-plant-host-code
  (let [base (temp-dir "sbx-repo")
        repo (str base "/main")
        wt   (str base "/wt")]
    (.mkdirs (io/file repo))
    (git! repo "init" "-q")
    (git! repo "-c" "user.name=t" "-c" "user.email=t@t" "commit" "-q" "--allow-empty" "-m" "init")
    (git! repo "worktree" "add" "-q" wt "-b" "wt")
    (let [{:keys [exit output]}
          (sh wt (str "echo x > f && git add f && git -c user.name=t -c user.email=t@t -c commit.gpgsign=false commit -qm c"
                      " && echo COMMITTED;"
                      "echo evil > " repo "/.git/hooks/post-commit 2>&1;"
                      "git config core.hooksPath /tmp 2>&1"))]
      (is (str/includes? output "COMMITTED") output)
      (is (not (.exists (io/file repo ".git/hooks/post-commit"))))
      (is (not (str/includes? (slurp (io/file repo ".git/config")) "hooksPath")))
      (is (some? exit)))))

(deftest a-runaway-command-is-killed-at-the-timeout
  (let [root (temp-dir "sbx-root")
        t0   (System/nanoTime)
        r    (sh root "sleep 30" :timeout-ms 500)]
    (is (:timed-out? r))
    (is (< (/ (- (System/nanoTime) t0) 1e6) 5000))))

(deftest cljw-evaluates-jailed-with-a-budget
  (if-let [cljw (bwrap/which "cljw")]
    (let [root (temp-dir "sbx-root")
          run  (fn [code budget]
                 (port/exec! sb (policy/resolve-policy true nil root)
                             {:argv [cljw "-e" code] :cwd root :binaries [cljw]
                              :env {"CLJW_FS_ROOT" root "CLJW_EVAL_DEADLINE_MS" (str budget)}
                              :timeout-ms 10000}))]
      (spit (io/file root "in.txt") "abc")
      (is (= "3" (str/trim (:output (run "(count (slurp \"in.txt\"))" 5000)))))
      (is (str/includes? (:output (run "(slurp \"/etc/hostname\")" 5000)) "escapes"))
      (let [r (run "(loop [] (recur))" 300)]
        (is (not (zero? (:exit r))))
        (is (str/includes? (:output r) "budget"))))
    (is (nil? (bwrap/which "cljw"))
        "cljw is not on PATH, so the jailed cljw path is not exercised on this host")))
