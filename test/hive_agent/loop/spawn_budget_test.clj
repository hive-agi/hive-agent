;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.loop.spawn-budget-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.loop.spawn-budget :as budget]))

(deftest disabled-is-the-default-and-never-reads-host
  (is (nil? (budget/check! {} #(throw (Exception. "measured while disabled")))))
  (is (nil? (budget/decision {} {:free-mb 0 :test-jvms 100}))))

(deftest enabled-gates-memory-and-cap
  (is (= :low-free-memory (:reason (budget/decision
                                    {:enabled? true :min-free-mb 2048}
                                    {:free-mb 1024 :test-jvms 0}))))
  (is (= :test-jvm-cap (:reason (budget/decision
                                 {:enabled? true :max-test-jvms 2}
                                 {:free-mb 9999 :test-jvms 2}))))
  (is (nil? (budget/decision {:enabled? true :min-free-mb 1024 :max-test-jvms 2}
                             {:free-mb 4096 :test-jvms 1})))
  (is (thrown? clojure.lang.ExceptionInfo
               (budget/check! {:enabled? true :min-free-mb 2048}
                              (constantly {:free-mb 100})))))

(deftest test-jvms-require-exact-argv-elements
  (is (budget/test-jvm? {:exe "/usr/bin/java" :argv ["-M:test" "clojure.main"]}))
  (is (budget/test-jvm? {:exe "/usr/bin/java17" :argv ["-m" "kaocha.runner"]}))
  (is (not (budget/test-jvm? {:exe "/usr/bin/java" :argv ["-m" "clojure.main"]})))
  (is (not (budget/test-jvm? {:exe "/usr/bin/java" :argv ["-m" "my.kaocha.runner"]})))
  (is (not (budget/test-jvm? {:exe "/usr/bin/python" :argv ["-M:test" "clojure.main"]})))
  (is (not (budget/test-jvm? {:exe "/usr/bin/java" :cmd "kaocha.runner" :argv []}))))
