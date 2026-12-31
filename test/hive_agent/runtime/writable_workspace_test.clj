(ns hive-agent.runtime.writable-workspace-test
  "Operator-granted write access to a subscription run's workspace.

   Every assertion here is over the PURE stratum: the mode value, the launch
   plans it projects into, the session payloads it selects, and the permission
   reply it decides. No process is started and no credential is read."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.runtime.acp :as acp]
            [hive-agent.runtime.codex :as codex]
            [hive-agent.runtime.codex-driver :as codex-driver]
            [hive-agent.runtime.kimi :as kimi]
            [hive-agent.runtime.kimi-driver :as kimi-driver]
            [hive-agent.runtime.rpc-driver :as rpc-driver]
            [hive-agent.runtime.subscriptions :as subscriptions]
            [hive-agent.runtime.workspace :as ws]
            [clojure.java.io :as io]))

(def kimi-paths
  {:binary "/native/kimi" :profile "/private/profile" :workspace "/project"
   :home "/home/operator" :oauth "/native/oauth" :credentials "/native/credentials"})

(def codex-paths
  {:binary "/native/codex" :profile "/private/profile" :workspace "/project"
   :home "/home/operator" :codex-home "/native/codex-home"})

(defn bind-flag-for
  "The flag argv uses immediately before `path`."
  [argv path]
  (->> (map vector argv (rest argv))
       (filter (fn [[_ next]] (= next path)))
       ffirst))

;; ---------------------------------------------------------------- mode value

(deftest absent-mode-is-read-only
  (is (= :read-only (ws/mode {})))
  (is (= :read-only (ws/mode kimi-paths)))
  (is (false? (ws/writable? (ws/mode kimi-paths)))))

(deftest declared-mode-is-honoured
  (is (= :read-write (ws/mode (assoc kimi-paths :workspace-mode :read-write))))
  (is (true? (ws/writable? :read-write))))

(deftest unknown-mode-is-refused-not-downgraded
  (is (thrown? clojure.lang.ExceptionInfo (ws/mode {:workspace-mode :read-write-ish})))
  (is (thrown? clojure.lang.ExceptionInfo (ws/mode {:workspace-mode "read-write"})))
  (is (thrown? clojure.lang.ExceptionInfo (ws/mode {:workspace-mode nil}))))

;; -------------------------------------------------------------- launch plans

(deftest kimi-workspace-bind-follows-the-mode
  (testing "read-only keeps the workspace bound read-only"
    (is (= "--ro-bind" (bind-flag-for (:argv (kimi/launch-plan kimi-paths)) "/project"))))
  (testing "read-write binds it writable"
    (is (= "--bind" (bind-flag-for (:argv (kimi/launch-plan
                                            (assoc kimi-paths :workspace-mode :read-write)))
                                   "/project")))))

(deftest kimi-cache-is-per-run-while-the-profile-stays-shared
  (doseq [mode [:read-only :read-write]]
    (let [argv (:argv (kimi/launch-plan (assoc kimi-paths :workspace-mode mode)))
          index-of (fn [& tokens]
                     (->> (partition (count tokens) 1 argv)
                          (keep-indexed (fn [i window] (when (= window tokens) i)))
                          first))
          profile-at (index-of "--bind" "/private/profile" "/tmp/hive-runtime")
          cache-at (index-of "--tmpfs" "/tmp/hive-runtime/cache")]
      (testing "the profile, with its config, is still bound writable at KIMI_CODE_HOME"
        (is (some? profile-at))
        (is (some? (index-of "--setenv" "KIMI_CODE_HOME" "/tmp/hive-runtime"))))
      (testing "the cache under it is a fresh tmpfs, mounted after the profile bind"
        (is (some? cache-at))
        (is (< profile-at cache-at)))
      (testing "credentials stay bound from the host"
        (is (some? (index-of "--bind" "/native/oauth" "/tmp/hive-runtime/oauth")))
        (is (some? (index-of "--bind" "/native/credentials" "/tmp/hive-runtime/credentials")))))))

(deftest codex-workspace-bind-follows-the-mode
  (is (= "--ro-bind" (bind-flag-for (:argv (codex/launch-plan codex-paths)) "/project")))
  (is (= "--bind" (bind-flag-for (:argv (codex/launch-plan
                                          (assoc codex-paths :workspace-mode :read-write)))
                                 "/project"))))

(deftest a-writable-workspace-does-not-widen-anything-else
  (let [ro (:argv (kimi/launch-plan kimi-paths))
        rw (:argv (kimi/launch-plan (assoc kimi-paths :workspace-mode :read-write)))]
    (is (= (count ro) (count rw)))
    (is (= 1 (count (remove true? (map = ro rw)))))
    (testing "the root filesystem stays read-only under both modes"
      (is (= "--ro-bind" (bind-flag-for rw "/"))))))

(deftest launch-paths-must-still-be-absolute
  (is (thrown? clojure.lang.ExceptionInfo
               (kimi/launch-plan (assoc kimi-paths :workspace "relative/path"
                                        :workspace-mode :read-write)))))

;; ------------------------------------------------------------ codex sandbox

(deftest the-profile-resource-follows-the-mode
  (testing "the tool list inside the profile is the fourth gate on write access"
    (is (= "subscription/kimi-config.toml" (kimi/profile-resource :read-only)))
    (is (= "subscription/kimi-config-write.toml" (kimi/profile-resource :read-write))))
  (testing "both resources ship and are credential free"
    (doseq [mode [:read-only :read-write]]
      (let [body (slurp (io/resource (kimi/profile-resource mode)))]
        (is (re-find #"default_model" body))
        (is (not (re-find #"(?i)api[_-]?key" body)))
        (is (not (re-find #"(?i)token" body))))))
  (testing "only the write profile enables a writer, and neither enables a shell"
    (let [ro (slurp (io/resource (kimi/profile-resource :read-only)))
          rw (slurp (io/resource (kimi/profile-resource :read-write)))]
      (is (re-find #"enabled = \[\"Read\"\]" ro))
      (is (re-find #"\"Write\"" rw))
      (is (not (re-find #"\"Bash\"" rw)))
      (is (not (re-find #"\"Shell\"" rw))))))

(deftest codex-sandbox-follows-the-mode
  (is (= "read-only" (codex/sandbox-name :read-only)))
  (is (= "workspace-write" (codex/sandbox-name :read-write)))
  (is (= {:type "readOnly" :networkAccess false} (codex/sandbox-policy :read-only)))
  (is (= {:type "workspaceWrite" :networkAccess false} (codex/sandbox-policy :read-write)))
  (testing "network stays off even when writes are granted"
    (is (false? (:networkAccess (codex/sandbox-policy :read-write))))))

;; -------------------------------------------------------------- acp decisions

(deftest both-modes-advertise-fs-because-the-client-owns-file-access
  (testing "a run advertising nothing loses its writer entirely (measured)"
    (is (= {:fs {:readTextFile true :writeTextFile true}}
           (acp/client-capabilities :read-only)))
    (is (= {:fs {:readTextFile true :writeTextFile true}}
           (acp/client-capabilities :read-write))))
  (testing "terminal is advertised in neither mode: this client implements none"
    (is (nil? (:terminal (acp/client-capabilities :read-write))))
    (is (nil? (:terminal (acp/client-capabilities :read-only))))))

(def permission-params
  {:options [{:optionId "reject" :kind "reject_once"}
             {:optionId "allow-once" :kind "allow_once"}
             {:optionId "allow-always" :kind "allow_always"}]})

(deftest read-only-refuses-every-permission
  (is (= {:outcome {:outcome "cancelled"}}
         (acp/permission-reply :read-only permission-params))))

(deftest write-granted-selects-the-first-allowing-option
  (is (= {:outcome {:outcome "selected" :optionId "allow-once"}}
         (acp/permission-reply :read-write permission-params))))

(deftest write-granted-still-refuses-when-nothing-allows
  (is (= {:outcome {:outcome "cancelled"}}
         (acp/permission-reply :read-write {:options [{:optionId "no" :kind "reject_once"}]})))
  (is (= {:outcome {:outcome "cancelled"}}
         (acp/permission-reply :read-write {:options []})))
  (is (= {:outcome {:outcome "cancelled"}}
         (acp/permission-reply :read-write {})))
  (testing "a malformed option cannot be selected"
    (is (= {:outcome {:outcome "cancelled"}}
           (acp/permission-reply :read-write {:options [{:kind "allow_once"}]})))))

;; ------------------------------------------------------------------- drivers

(deftest drivers_default_to_read_only_and_refuse_an_unknown_mode
  (let [runtimes (rpc-driver/->NativeRuntime :kimi kimi-paths)]
    (is (= :read-only (:mode (kimi-driver/driver runtimes))))
    (is (= :read-write (:mode (kimi-driver/driver runtimes :read-write "/project"))))
    (is (thrown? clojure.lang.ExceptionInfo (kimi-driver/driver runtimes :yolo)))
    (testing "a write-granted kimi driver needs the host workspace to confine writes to"
      (is (thrown? clojure.lang.ExceptionInfo (kimi-driver/driver runtimes :read-write)))
      (is (thrown? clojure.lang.ExceptionInfo (kimi-driver/driver runtimes :read-write "relative"))))
    (testing "a read-only driver needs none, since it serves no write"
      (is (= :read-only (:mode (kimi-driver/driver runtimes :read-only))))))
  (let [runtimes (rpc-driver/->NativeRuntime :codex codex-paths)]
    (is (= :read-only (:mode (codex-driver/driver runtimes))))
    (is (= :read-write (:mode (codex-driver/driver runtimes :read-write))))
    (is (thrown? clojure.lang.ExceptionInfo (codex-driver/driver runtimes :yolo)))))

;; ------------------------------------------------------- operator settings

(deftest provider_paths_accept_the_mode_and_nothing_else
  (testing "an unknown extra key is still refused"
    (is (thrown? clojure.lang.ExceptionInfo
                 (subscriptions/runtime-ports
                   {:archive-directory "/tmp/unused"
                    :providers {:kimi (assoc kimi-paths :api-key "must-not-be-accepted")}}))))
  (testing "an invalid mode is refused before any launch plan is built"
    (is (thrown? clojure.lang.ExceptionInfo
                 (subscriptions/runtime-ports
                   {:archive-directory "/tmp/unused"
                    :providers {:kimi (assoc kimi-paths :workspace-mode :read-write-ish)}})))))
