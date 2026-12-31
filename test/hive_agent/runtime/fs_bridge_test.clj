(ns hive-agent.runtime.fs-bridge-test
  "The client-side filesystem a write-granted subscription run is served.

   Path resolution is pure and is tested without a filesystem. The two
   effectful functions are tested against a temp directory this test creates
   and owns: no live store, no shared path, nothing under the real belt
   workspace."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.runtime.fs-bridge :as fs-bridge]))

(def workspace "/host/belt/wt")

;; ------------------------------------------------------------- pure resolution

(deftest paths_under_the_mount_point_resolve
  (is (= "/host/belt/wt/card/src/core.clj"
         (fs-bridge/resolve-path workspace "/tmp/hive-workspace/card/src/core.clj")))
  (testing "a path relative to the mount point resolves the same way"
    (is (= "/host/belt/wt/card/src/core.clj"
           (fs-bridge/resolve-path workspace "card/src/core.clj"))))
  (testing "interior . and .. that stay inside are fine"
    (is (= "/host/belt/wt/card/core.clj"
           (fs-bridge/resolve-path workspace "card/./sub/../core.clj")))))

(deftest traversal_is_refused
  (is (nil? (fs-bridge/resolve-path workspace "/tmp/hive-workspace/../../etc/passwd")))
  (is (nil? (fs-bridge/resolve-path workspace "../etc/passwd")))
  (is (nil? (fs-bridge/resolve-path workspace "card/../../../etc/passwd")))
  (testing "climbing exactly to the root's parent is still out"
    (is (nil? (fs-bridge/resolve-path workspace "..")))))

(deftest absolute_paths_outside_the_mount_are_refused
  (is (nil? (fs-bridge/resolve-path workspace "/etc/passwd")))
  (is (nil? (fs-bridge/resolve-path workspace "/home/charlie/.ssh/id_ed25519")))
  (testing "a near-miss prefix is not the mount point"
    (is (nil? (fs-bridge/resolve-path workspace "/tmp/hive-workspace-evil/x")))))

(deftest malformed_requests_are_refused
  (is (nil? (fs-bridge/resolve-path workspace "")))
  (is (nil? (fs-bridge/resolve-path workspace nil)))
  (is (nil? (fs-bridge/resolve-path workspace "card/\u0000/core.clj")))
  (is (nil? (fs-bridge/resolve-path nil "card/core.clj"))))

;; ------------------------------------------------------------------ dispatch

(deftest read_only_serves_nothing
  (testing "the read-only posture advertises fs precisely so it can refuse it"
    (is (nil? (fs-bridge/handle :read-only workspace
                                {:method "fs/read_text_file" :params {:path "card/x.clj"}})))
    (is (nil? (fs-bridge/handle :read-only workspace
                                {:method "fs/write_text_file"
                                 :params {:path "card/x.clj" :content "x"}})))))

(deftest unowned_methods_fall_through
  (testing "nil lets the caller keep its denying default"
    (is (nil? (fs-bridge/handle :read-write workspace {:method "terminal/create" :params {}})))
    (is (nil? (fs-bridge/handle :read-write workspace {:method "session/update" :params {}})))))

;; ----------------------------------------------------------------- effectful

(defn- temp-workspace []
  (let [dir (java.nio.file.Files/createTempDirectory
              "fs-bridge-test-"
              (into-array java.nio.file.attribute.FileAttribute []))]
    (str dir)))

(deftest a_granted_run_reads_and_writes_inside_its_workspace
  (let [root (temp-workspace)]
    (try
      (is (= {} (fs-bridge/handle :read-write root
                                  {:method "fs/write_text_file"
                                   :params {:path "/tmp/hive-workspace/card/src/core.clj"
                                            :content "(ns card.core)"}})))
      (is (.isFile (io/file root "card/src/core.clj")))
      (is (= {:content "(ns card.core)"}
             (fs-bridge/handle :read-write root
                               {:method "fs/read_text_file"
                                :params {:path "card/src/core.clj"}})))
      (testing "the camelCase spelling is served too"
        (is (= {:content "(ns card.core)"}
               (fs-bridge/handle :read-write root
                                 {:method "fs/readTextFile"
                                  :params {:path "card/src/core.clj"}}))))
      (finally
        (doseq [f (reverse (file-seq (io/file root)))] (io/delete-file f true))))))

(deftest a_granted_run_cannot_escape_its_workspace
  (let [root (temp-workspace)
        outside (io/file (str root "-sibling-secret"))]
    (try
      (spit outside "secret")
      (testing "reading out is an error reply, not a leak"
        (is (= {:error {:code -32602 :message "Path outside workspace."}}
               (fs-bridge/handle :read-write root
                                 {:method "fs/read_text_file" :params {:path "/etc/passwd"}})))
        (is (= {:error {:code -32602 :message "Path outside workspace."}}
               (fs-bridge/handle :read-write root
                                 {:method "fs/read_text_file"
                                  :params {:path "../../etc/passwd"}}))))
      (testing "writing out is refused AND leaves the outside file untouched"
        (is (= {:error {:code -32602 :message "Path outside workspace."}}
               (fs-bridge/handle :read-write root
                                 {:method "fs/write_text_file"
                                  :params {:path (str "/tmp/hive-workspace/../"
                                                      (.getName outside))
                                           :content "clobbered"}})))
        (is (= "secret" (slurp outside))))
      (finally
        (io/delete-file outside true)
        (doseq [f (reverse (file-seq (io/file root)))] (io/delete-file f true))))))

(deftest a_missing_file_and_a_missing_body_are_errors_not_exceptions
  (let [root (temp-workspace)]
    (try
      (is (= {:error {:code -32603 :message "No such file."}}
             (fs-bridge/handle :read-write root
                               {:method "fs/read_text_file" :params {:path "card/absent.clj"}})))
      (is (= {:error {:code -32602 :message "Missing content."}}
             (fs-bridge/handle :read-write root
                               {:method "fs/write_text_file" :params {:path "card/x.clj"}})))
      (finally
        (doseq [f (reverse (file-seq (io/file root)))] (io/delete-file f true))))))
