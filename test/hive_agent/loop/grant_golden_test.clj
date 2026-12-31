(ns hive-agent.loop.grant-golden-test
  "Golden pins for the grant vocabulary: the unrestricted grant, the wire
   form, and the exact denial a widening spawn receives. A change to any of
   these is a change to what children and their parents read."
  (:require [hive-test.golden :refer [deftest-golden]]
            [hive-agent.loop.grant :as g]))

(deftest-golden unrestricted-wire-pin
  "test/golden/loop/grant-unrestricted.edn"
  (g/->wire g/unrestricted))

(deftest-golden widening-denial-pin
  "test/golden/loop/grant-widening-denial.edn"
  (g/attenuate {:tools #{"memory" "kanban:list"} :memory-write #{"hive"}
                :may-spawn? false :budget-usd 2}
               {:tools #{"memory:add" "agent"} :memory-write :all
                :may-spawn? true :budget-usd 5}))

(deftest-golden narrowing-pin
  "test/golden/loop/grant-narrowing.edn"
  (update (g/attenuate {:tools #{"memory" "kanban"} :max-depth 3}
                       {:tools #{"memory:search"} :max-depth 2 :may-spawn? false})
          :ok g/->wire))

(deftest-golden gate-refusal-pin
  "test/golden/loop/grant-gate-refusal.edn"
  [(g/refusal {:tools #{"memory:search"}} {:capability :tool :tool "memory" :command "add"})
   (g/refusal {:may-spawn? false} {:capability :spawn :depth 1})
   (g/refusal {:max-depth 1} {:capability :spawn :depth 2})])
