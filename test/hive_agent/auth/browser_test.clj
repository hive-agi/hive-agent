(ns hive-agent.auth.browser-test
  "Facets for hive-agent.auth.browser. Only the stub opener is driven, so no
   browser is ever launched; default-browser is constructed, never opened."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.auth.browser :as br]
            [hive-test.golden :refer [deftest-golden]]))

(defn- stub-trace
  "What the stub records over two opens, and what each open answers."
  []
  (let [b (br/stub-browser)
        a (br/open! b "https://example.invalid/authorize?state=a")
        c (br/open! b "https://example.invalid/authorize?state=b")]
    {:answers [a c]
     :log     @(:open-log b)}))

(deftest-golden stub-browser-records-every-open
  "test/golden/auth/browser-stub.edn"
  (stub-trace))

(deftest the-production-opener-satisfies-the-port
  (is (satisfies? br/IBrowserOpener (br/default-browser)))
  (is (satisfies? br/IBrowserOpener (br/stub-browser))))
