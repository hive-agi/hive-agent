(ns hive-agent.kg.datahike-smoke-test
  "Minimal store lifecycle regression on the test classpath: create, schema,
   write, query, release, delete. The engine is reached only through the
   test-support stub (NO-VENDOR-IN-TESTS)."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.test-support.mem-store :as ms]))

(deftest in-memory-lifecycle
  (let [conn (ms/open! (ms/mem-config {:schema-flexibility :write}))]
    (try
      (ms/transact! conn [{:db/ident :smoke/value :db/valueType :db.type/string
                           :db/cardinality :db.cardinality/one}])
      (ms/transact! conn [{:smoke/value "ok"}])
      (is (= #{"ok"} (set (ms/q '[:find [?value ...]
                                  :where [_ :smoke/value ?value]] conn))))
      (finally (ms/destroy! conn)))))
