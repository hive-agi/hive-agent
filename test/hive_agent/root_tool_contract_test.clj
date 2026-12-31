(ns hive-agent.root-tool-contract-test
  (:require [hive-addon.tool-contract.test :refer [deftest-root-tools]]
            [hive-addon.protocol :as proto]
            [hive-agent.init :as a]))

(deftest-root-tools root-tools (proto/tools (a/->hive-agent-addon nil)))
