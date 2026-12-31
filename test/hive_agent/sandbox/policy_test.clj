(ns hive-agent.sandbox.policy-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sandbox.policy :as policy]
            [hive-test.mutation :as mut]
            [malli.core :as m]))

(deftest the-spawn-decides-then-the-host-default
  (testing "nothing asked, nothing configured: unsandboxed"
    (is (nil? (policy/resolve-policy nil nil "/w"))))
  (testing "a configured default sandboxes a silent spawn at its cwd"
    (is (= (assoc policy/defaults :sandbox/root "/w" :sandbox/write-roots ["/w"])
           (policy/resolve-policy nil true "/w"))))
  (testing "the spawn's false beats the configured default"
    (is (nil? (policy/resolve-policy false true "/w"))))
  (testing "the spawn's true beats a configured false"
    (is (= "/w" (:sandbox/root (policy/resolve-policy true false "/w")))))
  (testing "a partial policy keeps the defaults it does not name"
    (let [p (policy/resolve-policy {:sandbox/root "/r/" :sandbox/allow-tools ["memory"]} nil "/w")]
      (is (m/validate policy/Policy p))
      (is (= "/r" (:sandbox/root p)) "a trailing slash is dropped so inside? stays exact")
      (is (= #{"memory"} (:sandbox/allow-tools p)))
      (is (= :none (:sandbox/network p)))))
  (testing "a sandbox with no absolute root is refused, not run unconfined"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"absolute root"
                          (policy/resolve-policy true nil nil)))
    (is (thrown? clojure.lang.ExceptionInfo (policy/resolve-policy true nil "relative")))))

(deftest the-host-says-where-a-sandbox-runs
  (let [host {:sandbox/backend :k8s :sandbox/backend-opts {:namespace "workers"}
              :sandbox/write-roots ["/shared"] :sandbox/allow-tools ["memory"]}
        where (juxt :sandbox/backend :sandbox/backend-opts)]
    (testing "a silent spawn gets the whole default"
      (is (= ["/w" "/shared"] (:sandbox/write-roots (policy/resolve-policy nil host "/w")))))
    (testing "plain true gets the host's backend and none of its widening"
      (let [p (policy/resolve-policy true host "/w")]
        (is (= [:k8s {:namespace "workers"}] (where p)))
        (is (= ["/w"] (:sandbox/write-roots p)))
        (is (= (:sandbox/allow-tools policy/defaults) (:sandbox/allow-tools p)))))
    (testing "a partial policy that names no backend gets it too"
      (is (= [:k8s {:namespace "workers"}]
             (where (policy/resolve-policy {:sandbox/network :host} host "/w")))))
    (testing "a named backend never inherits another one's options"
      (is (= [:bwrap nil] (where (policy/resolve-policy {:sandbox/backend :bwrap} host "/w")))))
    (testing "false still opts out"
      (is (nil? (policy/resolve-policy false host "/w"))))))

(deftest write-roots-are-the-root-by-default-and-widen-only-when-named
  (testing "the root is the only write root when the request names none"
    (is (= ["/w"] (policy/writable-roots (policy/resolve-policy true nil "/w")))))
  (testing "a named write root is added to the root, normalized and distinct"
    (let [p (policy/resolve-policy {:sandbox/write-roots ["/other/wt/" "/w" "/other/wt"]} nil "/w")]
      (is (= ["/w" "/other/wt"] (policy/writable-roots p)))
      (is (m/validate policy/Policy p))))
  (testing "a relative or non-string write root is refused, never silently kept"
    (is (thrown? clojure.lang.ExceptionInfo
                 (policy/resolve-policy {:sandbox/write-roots ["relative"]} nil "/w")))
    (is (thrown? clojure.lang.ExceptionInfo
                 (policy/resolve-policy {:sandbox/write-roots [42]} nil "/w"))))
  (testing "the refusal hint names the roots and how to widen them"
    (let [hint (policy/widen-hint (policy/resolve-policy true nil "/w"))]
      (is (str/includes? hint "/w"))
      (is (str/includes? hint ":sandbox/write-roots")))))

(deftest inside-is-path-component-exact
  (is (policy/inside? "/w" "/w"))
  (is (policy/inside? "/w" "/w/a/b"))
  (is (not (policy/inside? "/w" "/wx")) "a sibling sharing a prefix is outside")
  (is (not (policy/inside? "/w" "/")))
  (is (not (policy/inside? "/w" nil))))

(def facts
  {:bwrap       "/usr/bin/bwrap"
   :home        "/home/u"
   :existing    #{"/usr" "/etc" "/home/linuxbrew" "/home/u/.m2/repository" "/home/u/.gitlibs"
                  "/opt/cljw" "/data/ref"}
   :merged-usr? true
   :git         {:common-dir "/repo/.git" :config? true :hooks? true}
   :host-path   "/home/linuxbrew/.linuxbrew/bin:/home/u/.local/bin:/usr/bin:/bin"
   :binaries    ["/opt/cljw"]})

(defn- pairs [argv flag]
  (->> (partition 3 1 argv)
       (filter #(= flag (first %)))
       (map rest)))

(defn- index-of [argv & xs]
  (some (fn [i] (when (= xs (take (count xs) (drop i argv))) i)) (range (count argv))))

(deftest the-argv-binds-only-what-the-policy-exposes
  (let [p    (policy/resolve-policy {:sandbox/read-only ["/data/ref" "/missing"]} nil "/w")
        argv (policy/bwrap-argv p facts {:argv ["bash" "-c" "true"] :cwd "/w/sub" :env {"K" "v"}})]
    (testing "no network, no inherited environment"
      (is (some #{"--unshare-all"} argv))
      (is (not (some #{"--share-net"} argv)))
      (is (some #{"--clearenv"} argv)))
    (testing "the host home is an empty tmpfs, with only the read-only caches mounted in it"
      (is (not-any? #{["/home/u" "/home/u"]} (concat (pairs argv "--ro-bind") (pairs argv "--bind")))
          "never the home itself")
      (is (< (index-of argv "--tmpfs" "/home/u") (index-of argv "--ro-bind" "/home/u/.m2/repository")))
      (is (not-any? #(str/includes? % "settings.xml") argv))
      (is (not-any? #(= "/home/u/.m2" %) argv)))
    (testing "the root is the only read-write tree besides the git common dir"
      (is (= #{["/w" "/w"] ["/repo/.git" "/repo/.git"]} (set (pairs argv "--bind")))))
    (testing "git config and hooks are read-only on top of the writable common dir"
      (is (< (index-of argv "--bind" "/repo/.git")
             (index-of argv "--ro-bind" "/repo/.git/config")
             (index-of argv "--ro-bind" "/repo/.git/hooks"))))
    (testing "declared read-only paths are bound only when they exist"
      (is (some #{["/data/ref" "/data/ref"]} (pairs argv "--ro-bind")))
      (is (not-any? #{"/missing"} argv)))
    (testing "PATH keeps only entries that resolve inside"
      (is (= "/home/linuxbrew/.linuxbrew/bin:/usr/bin:/bin"
             (second (first (filter #(= "PATH" (first %)) (pairs argv "--setenv")))))))
    (testing "the command follows the separator, run from its cwd"
      (is (= ["--chdir" "/w/sub" "--" "bash" "-c" "true"] (take-last 6 argv)))
      (is (some #{["K" "v"]} (pairs argv "--setenv"))))))

(deftest bwrap-binds-every-write-root-and-only-once
  (let [p    (policy/resolve-policy {:sandbox/write-roots ["/other/wt" "/missing/wt"]} nil "/w")
        argv (policy/bwrap-argv p (assoc facts :existing (conj (:existing facts) "/other/wt"))
                                {:argv ["true"] :cwd "/w"})]
    (testing "a declared write root that exists is bound read-write"
      (is (some #{["/other/wt" "/other/wt"]} (pairs argv "--bind")))
      (is (not-any? #{"/missing/wt"} argv) "a write root that does not exist is not bound"))
    (testing "the root's own bind is not repeated for a write root inside it"
      (let [argv (policy/bwrap-argv (policy/resolve-policy {:sandbox/write-roots ["/w/sub"]} nil "/w")
                                    facts {:argv ["true"]})]
        (is (= #{["/w" "/w"] ["/repo/.git" "/repo/.git"]} (set (pairs argv "--bind"))))))))

(deftest host-network-is-an-explicit-choice
  (let [p (policy/resolve-policy {:sandbox/network :host} nil "/w")]
    (is (some #{"--share-net"} (policy/bwrap-argv p facts {:argv ["true"]})))))

(def ^:private original-inside? policy/inside?)
(def ^:private original-git-binds policy/git-binds)
(def ^:private original-bwrap-argv policy/bwrap-argv)

(mut/deftest-mutations inside-mutants
  hive-agent.sandbox.policy/inside?
  [["bare-prefix" (fn [root path] (boolean (and path (str/starts-with? path root))))]
   ["root-excluded" (fn [root path] (boolean (and path (str/starts-with? path (str root "/")))))]]
  (fn []
    (is (not (policy/inside? "/w" "/wx")))
    (is (policy/inside? "/w" "/w"))))

(mut/deftest-mutations git-binds-mutants
  hive-agent.sandbox.policy/git-binds
  [["hooks-writable" (fn [g root] (remove #{"--ro-bind"} (original-git-binds g root)))]
   ["no-read-only-overlay" (fn [g root] (take 2 (original-git-binds (assoc g :config? false :hooks? false) root)))]]
  (fn []
    (let [argv (policy/bwrap-argv (policy/resolve-policy true nil "/w") facts {:argv ["true"]})]
      (is (some #{["/repo/.git/hooks" "/repo/.git/hooks"]} (pairs argv "--ro-bind")))
      (is (some #{["/repo/.git/config" "/repo/.git/config"]} (pairs argv "--ro-bind"))))))

(mut/deftest-mutations bwrap-argv-mutants
  hive-agent.sandbox.policy/bwrap-argv
  [["keeps-env" (fn [p f r] (vec (remove #{"--clearenv"} (original-bwrap-argv p f r))))]
   ["always-network" (fn [p f r] (original-bwrap-argv (assoc p :sandbox/network :host) f r))]
   ["home-bound" (fn [p f r] (into ["--bind" (:home f) (:home f)] (original-bwrap-argv p f r)))]]
  (fn []
    (let [argv (policy/bwrap-argv (policy/resolve-policy true nil "/w") facts {:argv ["true"]})]
      (is (some #{"--clearenv"} argv))
      (is (not (some #{"--share-net"} argv)))
      (is (not-any? #{["/home/u" "/home/u"]} (pairs argv "--bind"))))))

(deftest a-root-holding-its-own-git-dir-still-gets-read-only-hooks
  (let [p    (policy/resolve-policy true nil "/repo")
        argv (policy/bwrap-argv p (assoc facts :git {:common-dir "/repo/.git" :config? true :hooks? true})
                                {:argv ["true"]})]
    (is (= #{["/repo" "/repo"]} (set (pairs argv "--bind"))) "no second bind for a dir already inside")
    (is (some #{["/repo/.git/hooks" "/repo/.git/hooks"]} (pairs argv "--ro-bind")))))
