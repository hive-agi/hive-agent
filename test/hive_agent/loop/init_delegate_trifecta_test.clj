(ns hive-agent.loop.init-delegate-trifecta-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-agent.loop.core :as core]
            [hive-agent.loop.init :as init]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn dispatch-through-core
  "Simulate a reload of init's function root and observe the core facade.
   Restore the root even if the delegated call fails."
  [strategy]
  (let [v        #'init/init-loop-context
        original @v]
    (try
      (alter-var-root v (constantly (fn [opts] {:context-strategy (:context-strategy opts)})))
      (:context-strategy (#'core/init-loop-context {:context-strategy strategy}))
      (finally
        (alter-var-root v (constantly original))))))

(deftrifecta init-delegation-after-reload
  hive-agent.loop.init-delegate-trifecta-test/dispatch-through-core
  {:golden-path "test/golden/loop/init-delegation-after-reload.edn"
   :cases {:epoch :epoch :raw :raw :kg :kg}
   :gen (gen/elements [:epoch :raw :kg :mask])
   :pred #{:epoch :raw :kg :mask}
   :num-tests 30
   :mutations [["captured initializer" (fn [_] :stale)]]})

(def facade-fns
  "core's private facades over loop.io, loop.retry, loop.hooks and
   loop.context-strategy, each paired with the var it delegates to.
   default-llm-retry-opts (data) and init/shim-logged? (an atom) are values
   on purpose and are not listed."
  {'ensure-kg-dir!           #'hive-agent.loop.io/ensure-kg-dir!
   'write-turn-metadata!     #'hive-agent.loop.io/write-turn-metadata!
   'assistant-message        #'hive-agent.loop.io/assistant-message
   'has-tool-calls?          #'hive-agent.loop.io/has-tool-calls?
   'log-turn                 #'hive-agent.loop.io/log-turn
   'log-compression          #'hive-agent.loop.io/log-compression
   'generate-agent-id        #'hive-agent.loop.io/generate-agent-id
   'classify-llm-error       #'hive-agent.loop.retry/classify-llm-error
   'calculate-retry-delay    #'hive-agent.loop.retry/calculate-retry-delay
   'aborted?                 #'hive-agent.loop.hooks/aborted?
   'accumulate-cost!         #'hive-agent.loop.hooks/accumulate-cost!
   'record-transcript!       #'hive-agent.loop.hooks/record-transcript!
   'drain-message-queue      #'hive-agent.loop.hooks/drain-message-queue
   'next-messages-raw        #'hive-agent.loop.context-strategy/next-messages-raw
   'next-messages-compressed #'hive-agent.loop.context-strategy/next-messages-compressed})

(defn call-after-reload
  "Replace TARGET's root as a reload would, call core's facade SYM with ARGS,
   and return what it answered. The root is restored even on failure."
  [sym target args]
  (let [original @target]
    (try
      (alter-var-root target (constantly (fn [& xs] [::reloaded (count xs)])))
      (apply @(ns-resolve 'hive-agent.loop.core sym) args)
      (finally
        (alter-var-root target (constantly original))))))

(deftest core-facades-follow-a-reloaded-target
  (doseq [[sym target] facade-fns]
    (is (= [::reloaded 2] (call-after-reload sym target [:a :b]))
        (str "core/" sym " still runs the function captured at load"))))
