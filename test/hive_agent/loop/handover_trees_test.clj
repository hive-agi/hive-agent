;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.loop.handover-trees-test
  "The handover speaks only of work trees somebody looked at: the ones the run's
   own writes name, in whatever words the host answered them."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.handover :as handover]
            [hive-agent.loop.worked-trees :as worked]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.test-support.ungated :as ungated]))

(use-fixtures :once ungated/without-grant-gate)

(def ^:private host-ok
  "How the host answers a tool call that worked."
  {:type "text" :text "{\"command\":\"write-form\",\"ok\":true}"})

(def ^:private pushed {:branch "feat/x" :unpushed [] :dirty []})

(defn- in-repo
  "Call F with a checkout that is pushed and a linked worktree with one commit
   that is not."
  [f]
  (let [base (io/file (System/getProperty "java.io.tmpdir") (str "trees-" (random-uuid)))
        main (str (io/file base "main"))
        wt   (str (io/file base "wt"))
        git  (fn [dir & args]
               (let [{:keys [exit err]} (apply sh/sh "git" "-C" dir "-c" "user.name=t" "-c" "user.email=t@t"
                                               "-c" "commit.gpgsign=false" args)]
                 (assert (zero? exit) err)))
        save (fn [dir file]
               (spit (io/file dir file) "x")
               (git dir "add" file)
               (git dir "commit" "-qm" (str "add " file)))]
    (try
      (.mkdirs (io/file main))
      (sh/sh "git" "init" "-q" "--bare" (str (io/file base "remote")))
      (git main "init" "-q" "-b" "staging")
      (git main "remote" "add" "origin" (str (io/file base "remote")))
      (save main "a.clj")
      (git main "push" "-q" "origin" "staging")
      (git main "worktree" "add" "-q" "-b" "feat/x" wt)
      (save wt "b.clj")
      (f main wt)
      (finally (run! #(io/delete-file % true) (reverse (file-seq base)))))))

(defn- ended
  "The text a run of AGENT, started in CWD, leaves when its lease ends."
  [agent cwd & [extra]]
  (:result (handover/attach {:time-budget? true}
                            (merge {:agent-id agent :cwd cwd :started? true :resumable? true
                                    :scope {:run-id "run-1" :kanban-task-id "card-7"}}
                                   extra))))

(deftest unpushed-work-in-a-worktree-is-never-called-pushed
  (in-repo
   (fn [main wt]
     (doseq [[tool args] {"git"     {:command "commit" :directory wt :message "m"}
                          "code"    {:command "carto write-form" :file (str wt "/b.clj") :qn "b/f"}
                          "carto"   {:command "multi"
                                     :ops [{:command "read-form" :file (str main "/a.clj")}
                                           {:command "insert-form" :file (str wt "/b.clj")}]}
                          "fs"      {:command "write" :file_path (str wt "/b.clj") :content "y"}
                          "edit"    {:file_path (str wt "/b.clj") :old_string "x" :new_string "y"}}]
       (testing tool
         (let [agent (str "tr-" (random-uuid))]
           (worked/observe! agent main tool args host-ok)
           (try
             (let [text (ended agent main)]
               (is (str/includes? text "1 commit not pushed"))
               (is (not (str/includes? text "everything is pushed"))))
             (finally (worked/forget! agent)))))))))

(deftest without-a-recorded-write-the-work-tree-is-unknown
  (in-repo
   (fn [main _]
     (let [text (ended "tr-none" main)]
       (is (not (str/includes? text "everything is pushed")))
       (is (str/includes? text "work tree is unknown"))
       (is (str/includes? text "card-7"))))))

(defn- shell!
  "Run COMMAND through the bash tool of the ling AGENT, started in CWD."
  [agent cwd command]
  (bridge/execute-tool-call (bridge/make-context {:cwd cwd :agent-id agent})
                            {:id "c" :function {:name "bash" :arguments {:command command}}}))

(defn- in-worktrees
  "Call F with a directory BASE that holds the pushed checkout main and its
   linked worktrees wt, other and `sp ace`."
  [f]
  (in-repo
   (fn [main _]
     (let [base (.getParent (io/file main))
           git  (fn [& args] (let [{:keys [exit err]} (apply sh/sh "git" "-C" main args)] (assert (zero? exit) err)))]
       (doseq [[k v] {"user.name" "t" "user.email" "t@t" "commit.gpgsign" "false"}] (git "config" k v))
       (git "worktree" "add" "-q" "-b" "feat/y" (str base "/other"))
       (git "worktree" "add" "-q" "-b" "feat/z" (str base "/sp ace"))
       (f base)))))

(defn- told-and-true
  "Run SCRIPT (BASE filled in, C a commit) as a ling started in main. Answers
   {:moved :named :text}: the trees whose HEAD the script really moved, the ones
   the handover names, and its text."
  [base script]
  (let [agent (str "tr-sh-" (random-uuid))
        trees ["main" "wt" "other" "sp ace"]
        heads (fn [] (mapv #(:out (sh/sh "git" "-C" (str base "/" %) "rev-parse" "HEAD")) trees))
        old   (heads)]
    (try
      (shell! agent (str base "/main")
              (-> script (str/replace "BASE" base) (str/replace "C!" "git commit --allow-empty -qm work")))
      (let [text  (ended agent (str base "/main"))
            moved (set (keep identity (map #(when (not= %2 %3) %1) trees old (heads))))]
        {:moved moved
         :named (set (filter #(str/includes? text (str base "/" % " (")) trees))
         :text  text})
      (finally (worked/forget! agent)))))

(def ^:private scripts
  "Scripts that move a HEAD, each in a way that its words may hide."
  {"where the shell stands"
   ["cd BASE/wt && C!" "cd ../wt; C!; git status -sb" "cd BASE/wt && C! && cd BASE/other && C!" "(cd BASE/wt; C!); C!"
    "pushd BASE/wt >/dev/null; C!; popd >/dev/null; C!" "cd \"BASE/sp ace\" && C!" "cd BASE/nosuch; C!"
    "W=BASE/wt; cd \"$W\" && C!" "for d in wt other; do (cd BASE/$d && C!); done" "cd BASE/wt; cd - >/dev/null; C!"
    "cd BASE/wt && git commit --allow-empty -q -F - <<'EOF'\nwork\nEOF" "echo $(cd BASE/wt && C!)"]
   "the script fails after the commit"
   ["cd BASE/wt && C! && git push -q nowhere HEAD" "cd BASE/wt && C!; false" "cd BASE/wt && C!; exit 3"]
   "another verb commits"
   ["cd BASE/wt && git revert --no-edit $(git log -1 --format=%h -- b.clj)" "cd BASE/other && C! && cd BASE/wt && git merge -q --no-ff -m m feat/y"
    "cd BASE/wt && C! && git cherry-pick --allow-empty HEAD" "cd BASE/wt && git commit --amend --allow-empty -qm again"
    "cd BASE/other && C! && git format-patch -q -1 --always --stdout > BASE/p; cd BASE/wt && git am -q --empty=keep BASE/p"
    "cd BASE/wt && C! && git rebase -q --force-rebase HEAD~1" "cd BASE/other && C! && cd BASE/wt && git pull -q --no-rebase --no-edit BASE/other feat/y"]
   "a move that no reader of the script sees"
   ["builtin cd BASE/wt && C!" "command cd BASE/wt && C!" "time cd BASE/wt; C!" "echo 'cd BASE/wt' > BASE/e; . BASE/e; C!"
    "shopt -s lastpipe; true | cd BASE/wt; C!" "export GIT_DIR=BASE/main/.git/worktrees/wt GIT_WORK_TREE=BASE/wt; C!"
    "GIT_DIR=BASE/main/.git/worktrees/wt C!" "git --git-dir=BASE/main/.git/worktrees/wt commit --allow-empty -qm x"
    "cd() { builtin cd BASE/wt; }; cd BASE/other && C!" "git() { command git -C BASE/wt \"$@\"; }; C!"]
   "a commit in a script that something else runs"
   ["cat <<'EOF' | bash\ncd BASE/wt\nC!\nEOF" "cat > BASE/x.sh <<'EOF'\ncd BASE/wt\nC!\nEOF\nbash BASE/x.sh"
    "trap 'cd BASE/wt; C!' EXIT" "G=git; cd BASE/wt; $G commit --allow-empty -qm x"
    "git -c alias.ci=commit -C BASE/wt ci --allow-empty -qm x" "eval \"cd BASE/wt && C!\"" "env -C BASE/wt C!"]})

(deftest the-handover-names-the-trees-that-got-a-commit-and-no-other
  (in-worktrees
   (fn [base]
     (doseq [[what group] scripts, script group]
       (testing (str what ": " script)
         (let [{:keys [moved named text]} (told-and-true base script)]
           (is (seq moved) "the script commits")
           (is (= moved named) text)))))))

(deftest a-tree-that-only-was-looked-at-is-not-named
  (in-worktrees
   (fn [base]
     (doseq [script ["git -C BASE/wt log -1" "cd BASE/wt && git status" "cd BASE/other && git checkout -q --detach"
                     "git clone -q BASE/remote BASE/clone" "false && C!"]]
       (is (str/includes? (:text (told-and-true base script)) "no write of it was recorded") script)))))

(deftest git-out-of-sight-leaves-a-warning-beside-the-trees-that-are-known
  (in-worktrees
   (fn [base]
     (testing "in a repository the run touched, the tree is named"
       (let [{:keys [moved named text]}
             (told-and-true base "cd BASE/wt && C!; env -i PATH=\"$PATH\" git -C BASE/other commit --allow-empty -qm hidden")]
         (is (= #{"wt" "other"} moved))
         (is (= #{"wt"} named))
         (is (str/includes? text (str "one more work tree may hold new commits, " base "/other")))))
     (testing "a fast-forward to commits that nobody pushed too"
       (is (str/includes? (:text (told-and-true base "cd BASE/main && git merge -q --ff-only feat/x"))
                          (str "one more work tree may hold new commits, " base "/main"))))
     (testing "elsewhere only the doubt is left"
       (sh/sh "git" "clone" "-q" (str base "/remote") (str base "/far"))
       (is (str/includes? (:text (told-and-true base "env -i PATH=\"$PATH\" git -C BASE/far -c commit.gpgsign=false commit --allow-empty -qm x; true"))
                          "spoke of a commit that git did not show"))))))

(deftest a-new-worktree-a-late-commit-and-a-sandboxed-shell-are-recorded
  (in-worktrees
   (fn [base]
     (let [agent (str "tr-new-" (random-uuid))
           wt    (str base "/wt")]
       (try
         (shell! agent (str base "/main") (str "git worktree add -q -b n " base "/new"))
         (is (= #{(str base "/new")} (worked/take! agent)))
         (is (nil? (worked/current agent)) "completion consumes the set")
         (testing "a commit that a command left running makes later"
           (shell! agent (str base "/main")
                   (str "(until [ -e " base "/go ]; do sleep 0.05; done; git -C " wt
                        " commit --allow-empty -qm late; touch " base "/done) >/dev/null 2>&1 &"))
           (is (nil? (worked/current agent)))
           (spit (str base "/go") "")
           (is (loop [n 200] (or (.exists (io/file base "done")) (when (pos? n) (Thread/sleep 50) (recur (dec n))))))
           (is (= #{wt} (worked/take! agent))))
         (testing "a shell without a trace can write only where it began"
           (worked/observe! agent wt "bash" {:command "./commit.sh"} {:exit-code 0})
           (is (= #{wt} (worked/take! agent))))
         (finally (worked/forget! agent)))))))

(deftest reflog-attribution-uses-bytes-and-one-clock-tick
  (in-worktrees
   (fn [base]
     (let [main (str base "/main")
           wt (str base "/wt")
           head-log (io/file main ".git/worktrees/wt/logs/HEAD")
           from 1700000000500
           to (+ from 100)
           row (fn [second message] (str "old new Test <test@example.org> " second " +0000\t" message "\n"))]
       (doseq [[label before after written expected]
               [["a foreign entry already in the file in the same second" 1700000000 (row 1700000000 "checkout: existing") to false]
                ["a write clock one tick behind the process clock" 1699999999 (row 1699999999 "commit: backdated") (- from 20) true]
                ["a foreign write more than one tick after git exited" 1699999999 (row 1700000000 "commit: foreign") (+ to 21) false]]]
         (testing label
           (let [agent (str (random-uuid))]
             (try
               (worked/record! agent main)
               (spit head-log (row before "commit: previous"))
               (worked/watched agent
                 (fn []
                   (let [trace (get (worked/shell-env) "GIT_TRACE2_EVENT")]
                     (spit trace (str "{\"event\":\"def_repo\",\"sid\":\"20231114T221320.500000Z-test\",\"repo\":1,\"worktree\":" (pr-str wt) "}\n"
                                      "{\"event\":\"atexit\",\"sid\":\"20231114T221320.500000Z-test\",\"time\":\"2023-11-14T22:13:20.600Z\"}\n"))
                     (spit head-log after :append true)
                     (is (.setLastModified head-log written))
                     (is (= expected (contains? (worked/current agent) wt))))))
               (finally (worked/forget! agent))))))))))

(deftest a-removed-traced-tree-leaves-an-unknown-beside-known-trees
  (in-worktrees
   (fn [base]
     (let [agent (str (random-uuid))
           main (str base "/main")
           gone (str base "/gone")]
       (try
         (worked/record! agent main)
         (shell! agent main (str "git worktree add -q -b gone " gone
                                 " && git -C " gone " commit --allow-empty -qm work"
                                 " && git worktree remove " gone))
         (is (= "work\n" (:out (sh/sh "git" "-C" main "log" "-1" "--format=%s" "gone"))))
         (is (not (.exists (io/file gone))))
         (let [text (ended agent main)]
           (is (str/includes? text (str main " (")))
           (is (str/includes? text "one more work tree may hold new commits")))
         (finally (worked/forget! agent)))))))

(deftest a-refused-or-reading-call-records-no-tree
  (let [root (System/getProperty "user.dir")
        file (str root "/deps.edn")]
    (doseq [[tool args answer] [["git" {:command "status" :directory root} host-ok]
                                ["code" {:command "carto read-form" :file file} host-ok]
                                ["code" {:command "carto write-form" :file file} {:type "text" :isError true :text "no"}]
                                ["code" {:command "carto write-form" :file file} {:type "text" :text "{\"ok\":false}"}]
                                ["code" {:command "carto write-form" :file "relative.clj"} host-ok]]]
      (worked/observe! "tr-no" root tool args answer)
      (is (nil? (worked/take! "tr-no")) (pr-str args answer)))
    (testing "the params a compact schema carries apart count too"
      (worked/observe! "tr-extra" root "carto" {:command "find-replace" :extra_params {:file file}} host-ok)
      (is (= 1 (count (worked/take! "tr-extra")))))))

(deftest one-slow-tree-does-not-hide-the-others
  (let [gate (promise)]
    (with-redefs [worked/current            (constantly #{"/w/a" "/w/slow" "/w/z"})
                  handover/read-timeout-ms 300]
      (let [text (ended "tr-slow" "/w" {:tree-fn (fn [dir]
                                                   (when (= "/w/slow" dir) (deref gate 5000 nil))
                                                   (assoc pushed :dir dir))})]
        (deliver gate :go)
        (is (str/includes? text "/w/a (feat/x): everything is pushed"))
        (is (str/includes? text "/w/z (feat/x): everything is pushed"))
        (is (str/includes? text "/w/slow: git did not answer"))))))

(deftest a-run-whose-last-call-failed-hands-over-too
  (let [run    {:agent-id "tr-err" :started? true :scope {:run-id "run-1"}}
        failed {:error true :result "boom"}]
    (is (= failed (handover/attach failed (assoc run :budget* (atom (budget/initial {:max-turns 5}))))))
    (is (= "run-1" (get-in (handover/attach failed (assoc run :budget* (atom (budget/end (budget/initial {:max-turns 5}) 0))))
                           [:handover :run-id])))))

(deftest the-resume-call-comes-first-and-starts-the-same-kind-of-ling
  (with-redefs [worked/current (constantly #{"/w/a"})]
    (let [text (ended "tr-1" "/w" {:tree-fn (fn [dir] (assoc pushed :dir dir))
                                   :spawned {:model "gpt-6-sol" :provider :openai :effort :high
                                             :time-budget-ms 7200000 :token-budget 90000
                                             :turn-budget {:initial 80 :hard-cap 200 :wrap-up? true :judge :vitals
                                                           :ask-fn identity}}})]
      (is (< (str/index-of text "to continue it") (str/index-of text "/w/a")))
      (doseq [part ["\"model\":\"gpt-6-sol\"" "\"provider\":\"openai\"" "\"effort\":\"high\""
                    "\"time_budget_ms\":7200000" "\"token_budget\":90000" "\"hard_cap\":200" "\"wrap_up\":true"
                    "\"judge\":\"vitals\""]]
        (is (str/includes? text part) part))
      (is (not (str/includes? text "ask_fn"))))))
