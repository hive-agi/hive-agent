(ns hive-agent.auth.mcp-tool-facet-test
  "Facets for hive-agent.auth.mcp-tool: handle-auth from its contract over
   commands no handler owns (so no login, refresh or file write is ever
   reached), and a golden over the handlers that answer without touching a
   credential: flows, and the refusals of switch and forget."
  (:require [clojure.edn :as edn]
            [hive-agent.auth.mcp-tool :as mt]
            [hive-agent.auth.schema :as as]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private UnknownCommand
  [:map [:command [:or :nil [:string {:gen/schema [:string {:max 8}] :gen/fmap #(str "nope-" %)}]]]])

(deftrifecta-from-schema handle-auth
  hive-agent.auth.mcp-tool/handle-auth
  {:in  [:cat UnknownCommand]
   :out as/McpContent
   :rel (fn [[{:keys [command]}] out]
          (let [body (edn/read-string (:text out))]
            (and (:isError out)
                 (= :auth/unknown-command (:error body))
                 (= command (get-in body [:details :command])))))})

(deftest-golden handlers-that-touch-no-credential
  "test/golden/auth/mcp-tool-handlers.edn"
  (into (sorted-map)
        {:flows         (edn/read-string (:text (mt/handle-flows {})))
         :switch-blank  (mt/handle-switch {:profile " "})
         :forget-blank  (mt/handle-forget {})
         :forget-default (edn/read-string (:text (mt/handle-forget {:profile "default"})))}))
