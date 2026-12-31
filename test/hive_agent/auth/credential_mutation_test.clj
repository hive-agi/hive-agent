;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-agent.auth.credential-mutation-test
  "Mutation + property tests for hive-agent.auth.credential-store.

   Covers the three invariants from plan step-7:

     (a) A save! call must end with the file having exactly POSIX
         permissions rw------- (owner read+write only) — no world
         readability window. The legacy 4-call setReadable/setWritable
         sequence is replaced by a single POSIX syscall.

     (b) A disk write that throws must surface as an Err Result, not
         disappear into an unsupervised future. We simulate by pointing
         the store at an unwritable path.

     (c) Invalid credentials (spec mismatch) must be rejected before
         they reach disk or the in-memory cache."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [hive-agent.auth.credential-store :as cs]
            [hive-dsl.result :as r])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute PosixFilePermissions]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- temp-path
  "Create a fresh temp file path (without pre-creating the file)."
  ^String []
  (let [dir (System/getProperty "java.io.tmpdir")
        name (str "credstore-test-" (System/nanoTime) ".json")]
    (str dir File/separator name)))

(defn- delete-quietly [^String path]
  (try (.delete (io/file path)) (catch Exception _ nil)))

(def valid-creds
  {:accessToken "ey-test-token"
   :refreshToken "rt-test-refresh"
   :expiresAt (+ (System/currentTimeMillis) 3600000)
   :scopes ["user:inference"]
   :subscriptionType "max"})

;; =============================================================================
;; (a) Permission invariant — atomic POSIX rw-------
;; =============================================================================

(deftest save!-applies-owner-only-posix-perms
  (testing "After save!, the credentials file has exactly rw------- (owner-only)"
    (let [path (temp-path)
          store (cs/file-credential-store {:path path})]
      (try
        (let [res (cs/save! store valid-creds)]
          (is (r/ok? res) "save! returns Ok")
          ;; Drain the IO pool — save! dispatches through a supervised
          ;; pool submit; by the time safe-future-call returns the inner
          ;; submit has been .get'd, so the file is on disk.
          (is (.exists (io/file path)) "file written to disk")
          (is (= "rw-------" (cs/current-perms path))
              "POSIX permissions are owner read+write only"))
        (finally (delete-quietly path))))))

(deftest apply-owner-only-perms!-is-idempotent
  (testing "Repeated apply-owner-only-perms! yields the same permission set"
    (let [path (temp-path)]
      (try
        (spit path "{}")
        (cs/apply-owner-only-perms! path)
        (let [first-perms (cs/current-perms path)]
          (cs/apply-owner-only-perms! path)
          (is (= first-perms (cs/current-perms path)))
          (is (= "rw-------" first-perms)))
        (finally (delete-quietly path))))))

;; =============================================================================
;; (b) Supervised write — disk failures surface as Err
;; =============================================================================

(deftest save!-surfaces-disk-failure-as-err
  (testing "Writing to an unwritable directory returns an Err Result"
    (let [;; A path inside a non-existent, non-creatable directory.
          bogus "/proc/hive-agent-nonexistent/credstore-must-fail.json"
          store (cs/file-credential-store {:path bogus})
          res (cs/save! store valid-creds)]
      (is (r/err? res) "save! returns Err when disk write fails")
      (is (#{:credential-store/write-failed
             :weave/exception
             :weave/timeout}
           (:error res))
          "error category identifies the failure layer"))))

;; =============================================================================
;; (c) Spec validation — malformed creds rejected
;; =============================================================================

(deftest save!-rejects-invalid-credentials
  (testing "Missing :accessToken → Err, cache not mutated"
    (let [path (temp-path)
          store (cs/file-credential-store {:path path})]
      (try
        (let [bad {:refreshToken "rt-only"}
              res (cs/save! store bad)]
          (is (r/err? res))
          (is (= :credential-store/invalid-credentials (:error res)))
          (is (not (.exists (io/file path)))
              "invalid save! must not touch disk")
          (is (nil? (:ok (cs/read store)))
              "invalid save! must not poison the cache"))
        (finally (delete-quietly path))))))

(deftest save!-rejects-nil
  (testing "nil is not a valid saved credential — use clear!"
    (let [store (cs/file-credential-store {:path (temp-path)})
          res (cs/save! store nil)]
      (is (r/err? res))
      (is (= :credential-store/invalid-credentials (:error res))))))

;; =============================================================================
;; Round-trip — save then read returns the same creds
;; =============================================================================

(deftest save-then-read-roundtrips
  (testing "save! then read returns the saved credentials"
    (let [path (temp-path)
          store (cs/file-credential-store {:path path})]
      (try
        (let [save-res (cs/save! store valid-creds)
              _ (is (r/ok? save-res))
              read-res (cs/read store)]
          (is (r/ok? read-res))
          (is (= (:accessToken valid-creds)
                 (:accessToken (:ok read-res)))))
        (finally (delete-quietly path))))))

(deftest clear!-empties-cache
  (testing "clear! drops the in-memory cache without touching disk"
    (let [path (temp-path)
          store (cs/file-credential-store {:path path})]
      (try
        (cs/save! store valid-creds)
        (is (.exists (io/file path)))
        (let [clear-res (cs/clear! store)]
          (is (r/ok? clear-res)))
        ;; Next read re-hydrates from disk → still returns the saved token.
        (let [res (cs/read store)]
          (is (r/ok? res))
          (is (= (:accessToken valid-creds)
                 (:accessToken (:ok res)))))
        (finally (delete-quietly path))))))

;; =============================================================================
;; Raw POSIX sanity — PosixFilePermissions/fromString parity
;; =============================================================================

(deftest posix-perms-parity-with-java
  (testing "cs/current-perms matches java.nio.file direct read"
    (let [path (temp-path)]
      (try
        (spit path "{}")
        (cs/apply-owner-only-perms! path)
        (let [direct (PosixFilePermissions/toString
                      (Files/getPosixFilePermissions
                       (.toPath (File. path))
                       (make-array java.nio.file.LinkOption 0)))]
          (is (= direct (cs/current-perms path)))
          (is (= "rw-------" direct)))
        (finally (delete-quietly path))))))
