(ns hive-agent.kg.reconstructor.window-test
  "hive-agent.kg.reconstructor.window/build-sliding-window-messages: a golden
   over the messages rebuilt from a stub ITranscriptStore (the port the window
   reads), across window sizes and the degenerate inputs that answer []."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.kg.reconstructor.window :as window]
            [hive-agent.loop.transcript.store :as tstore]
            [hive-test.golden :refer [deftest-golden]]))

(def ^:private entries
  [{:transcript/turn 1 :transcript/role :user :transcript/content "do it"}
   {:transcript/turn 2 :transcript/role :assistant :transcript/content "reading"
    :transcript/tool-calls [{:tool-call/name "read_file" :tool-call/arguments "{\"path\":\"a\"}"}]}
   {:transcript/turn 2 :transcript/role :tool :transcript/content "file a"}
   {:transcript/turn 3 :transcript/role :system :transcript/content "dropped"}
   {:transcript/turn 3 :transcript/role :tool :transcript/content "orphan"}
   {:transcript/turn 4 :transcript/role :assistant :transcript/content nil}])

(defn- stub-store
  "An ITranscriptStore answering query-by-agent with `answer` (a Result) for
   agent \"a1\", and with an err for anyone else."
  [answer]
  (reify tstore/ITranscriptStore
    (query-by-agent [_ agent-id]
      (if (= "a1" agent-id) answer {:err :no-such-agent}))))

(deftest-golden window-messages
  "test/golden/kg/reconstructor/window.edn"
  (let [s (stub-store {:ok entries})]
    {:last-1      (window/build-sliding-window-messages s "a1" 4 1)
     :last-3      (window/build-sliding-window-messages s "a1" 4 3)
     :everything  (window/build-sliding-window-messages s "a1" 4 10)
     :plain-seq   (window/build-sliding-window-messages (stub-store (take 1 entries)) "a1" 4 10)
     :other-agent (window/build-sliding-window-messages s "a2" 4 10)}))

(deftest degenerate-inputs-answer-empty
  (let [s (stub-store {:ok entries})]
    (is (= [] (window/build-sliding-window-messages nil "a1" 4 3)))
    (is (= [] (window/build-sliding-window-messages s nil 4 3)))
    (is (= [] (window/build-sliding-window-messages s "a1" 4 0)))
    (is (= [] (window/build-sliding-window-messages s "a1" 4 nil)))))
