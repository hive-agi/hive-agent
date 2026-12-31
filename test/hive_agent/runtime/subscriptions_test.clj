(ns hive-agent.runtime.subscriptions-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.subscriptions :as subscriptions]
            [clojure.string :as str]
            [hive-agent.ports.run-control :as run]))

(deftest explicit-injection-retains-host-owned-lifecycle
  (let [ports {:agent/run-adapters {} :agent/transcript-reader identity}]
    (is (= {:ports ports}
           (subscriptions/configured-runtime
             {:runtime/ports ports :agent/subscriptions {:invalid true}})))))

(deftest disabled-config-has-no-runtime
  (is (nil? (subscriptions/configured-runtime {:agent/subscriptions nil}))))

(deftest reject-credential-values-and-extra-launch-options
  (doseq [settings [{:archive-directory "/tmp/unused" :providers {}}
                    {:archive-directory "/tmp/unused" :providers {:unknown {}}}
                    {:archive-directory "/tmp/unused"
                     :providers {:kimi {:binary "/native/kimi" :profile "/private/profile"
                                        :workspace "/project" :home "/home/operator"
                                        :oauth "/native/oauth" :credentials "/native/credentials"
                                        :api-key "must-not-be-accepted"}}}]]
    (is (thrown? clojure.lang.ExceptionInfo (subscriptions/runtime-ports settings)))))

(def codex-paths
  {:binary "/native/codex" :profile "/private/profile" :workspace "/project"
   :home "/home/operator" :codex-home "/native/codex-home"})

(deftest boot-refuses-a-configured-but-missing-workspace
  (let [exists? (disj (set (vals codex-paths)) "/project")
        e (try (subscriptions/runtime-ports {:archive-directory "/tmp/unused"
                                             :providers {:codex codex-paths}}
                                            exists?)
               nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= :runtime/missing-path (:error (ex-data e))))
    (is (= :codex (:provider (ex-data e))))
    (is (= [{:key :workspace :path "/project"}] (:missing (ex-data e))))
    (is (str/includes? (ex-message e) "/project"))))

(deftest submit-refuses-a-workspace-deleted-after-boot
  (let [present (atom (set (vals codex-paths)))
        archive (str (java.nio.file.Files/createTempDirectory
                       "hive-subs-test" (make-array java.nio.file.attribute.FileAttribute 0))
                     "/archive")
        ports (subscriptions/runtime-ports {:archive-directory archive
                                            :providers {:codex codex-paths}}
                                           #(contains? @present %))
        control (get-in ports [:agent/run-adapters :codex])]
    (swap! present disj "/project")
    (let [reply (run/submit! control {:run/adapter :codex :run/agent-id "owned"
                                      :run/task "hello"})]
      (is (= :runtime/missing-path (:error reply)))
      (is (= [{:key :workspace :path "/project"}] (:missing reply)))
      (is (= {} @(:runs control))))))

(deftest subscriptions-validates-hive-tools-scope
  (let [archive (str (java.nio.file.Files/createTempDirectory
                      "hive-subs-rt" (make-array java.nio.file.attribute.FileAttribute 0))
                     "/archive")
        agy-p   {:binary "/opt/agy" :state "/home/op/.gemini" :workspace "/project"
                 :home "/home/op" :bus "/run/user/1000/bus"}]
    (doseq [extra [{} {:hive-tools :hive-tools/read-only} {:hive-tools :hive-tools/none}]]
      (let [ports (subscriptions/runtime-ports
                   {:archive-directory archive
                    :providers {:agy (merge agy-p extra)}}
                   (constantly true))]
        (is (contains? (:agent/run-adapters ports) :agy))))
    (doseq [bad [:hive-tools/nonexistent nil "read-only"]]
      (let [e (try (subscriptions/runtime-ports
                    {:archive-directory archive
                     :providers {:agy (assoc agy-p :hive-tools bad)}}
                    (constantly true))
                   nil
                   (catch clojure.lang.ExceptionInfo e e))]
        (is (= :run-tools/unknown-scope (:error (ex-data e))))))))
