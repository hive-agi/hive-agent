(ns hive-agent.catchup.persona-routing-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.catchup.persona-lens :as persona]))

(deftest serialized-persona-is-consumable-by-catchup
  (let [caller (str "persona-test-" (java.util.UUID/randomUUID))]
    (try
      (persona/register-persona-lens! caller {:priority-tags ["security" "auth"]
                                              :atlas-tags ["architecture"]
                                              :source "persona"})
      (is (= {:priority-tags #{"security" "auth"}
              :atlas-tags #{"architecture"} :source :persona}
             (persona/provider caller "project")))
      (finally (persona/unregister-persona-lens! caller)))))
