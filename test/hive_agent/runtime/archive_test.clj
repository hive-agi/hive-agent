(ns hive-agent.runtime.archive-test
  "archive/read-transcript fails with a TYPED reason, so a finished archive
   that cannot be read says WHY instead of one opaque :archive/read-failed."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.runtime.archive :as archive]
            [hive-agent.loop.transcript.store :as store]))

(deftest read-transcript-types-its-failures
  (let [dir (str "/tmp/archive-test-" (random-uuid))
        root (archive/private-root! dir)
        mk (:store-factory (archive/ports dir))
        s (:ok (mk "run-1"))]
    (try
      (store/append-entry! s {:transcript/agent-id "run-1" :transcript/turn 1
                              :transcript/role :user :transcript/content "hi"
                              :transcript/cost-usd 0.0
                              :transcript/timestamp (System/currentTimeMillis)})
      (store/close! s)
      (testing "a good private partition reads"
        (is (= 1 (count (:ok (archive/read-transcript
                              root {:agent-id "run-1" :cursor {:turn 0} :limit 100}))))))
      (testing "a missing partition is :archive/unavailable with its cause"
        (let [r (archive/read-transcript root {:agent-id "no-such" :cursor {:turn 0} :limit 100})]
          (is (= :archive/unavailable (:error r)))
          (is (string? (:cause r)))))
      (testing "a partition not carrying the private mode is :archive/unavailable"
        (let [path (.resolve root "wide-open")]
          (java.nio.file.Files/createDirectory
           path (into-array java.nio.file.attribute.FileAttribute []))
          (let [r (archive/read-transcript root {:agent-id "wide-open" :cursor {:turn 0} :limit 100})]
            (is (= :archive/unavailable (:error r)))
            (is (re-find #"rwx------" (str (:cause r)))))))
      (testing "a malformed request stays :archive/invalid-request"
        (is (= :archive/invalid-request (:error (archive/read-transcript root {:agent-id "run-1"})))))
      (finally (clojure.java.io/delete-file dir true)))))
