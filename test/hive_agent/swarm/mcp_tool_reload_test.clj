(ns hive-agent.swarm.mcp-tool-reload-test
  "Contributed leaves stay live across an in-place reload of the namespace that
   defines their handlers: the
   `swarm ling-wave` leaves over hive-agent.swarm.mcp-tool and the `agent`
   verbs over hive-agent.swarm.tools.agent.kill.

   Its own namespace, holding no alias of the reloaded ones: the test removes
   and recreates them, and an alias would keep naming the detached Vars."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.mcp-tool]
            [hive-agent.swarm.tools.agent.verbs]))

(defn- with-reloaded
  "Call (f) after removing and recreating NS-SYM as clj-reload does, then put
   the original Namespace object back, so the aliases other test namespaces
   hold stay coherent for the rest of the run."
  [ns-sym f]
  (let [table (doto (.getDeclaredField clojure.lang.Namespace "namespaces")
                (.setAccessible true))
        nss   ^java.util.concurrent.ConcurrentHashMap (.get table nil)
        old   (the-ns ns-sym)]
    (try
      (remove-ns ns-sym)
      (require ns-sym :reload)
      (f)
      (finally (.put nss ns-sym old)))))

(defn- answer [verb] {:type "text" :text (str "reloaded " (name verb))})

(deftest contributed-leaves-survive-a-namespace-reload
  (testing "a leaf registered at mount runs the code of the namespace as it is NOW:
            clj-reload removes and recreates the ns, minting new Vars, and the
            command registry keeps the leaf it was handed at mount"
    (let [ns-sym 'hive-agent.swarm.mcp-tool
          leaves (get-in @(ns-resolve (the-ns ns-sym) 'swarm-contribution)
                         ["ling-wave" :handler])]
      (is (= #{:dispatch :status :collect :kill :provision :watch} (set (keys leaves))))
      (with-reloaded ns-sym
        (fn []
          (doseq [[verb leaf] leaves
                  :let [fresh (ns-resolve (the-ns ns-sym) (symbol (str "handle-" (name verb))))]]
            (with-redefs-fn {fresh (fn [& _] (answer verb))}
              #(is (= (answer verb) (leaf {:command (name verb)}))
                   (str "the mount-time " verb " leaf dispatches through the reloaded handler")))))))))

(deftest contributed-agent-verbs-survive-a-reload-of-their-handler-ns
  (testing "a Var captured at mount is detached by remove-ns: the verb must look
            its handler up when called, not hold the mount-time Var"
    (let [specs @(ns-resolve (the-ns 'hive-agent.swarm.tools.agent.verbs) 'contributions)]
      (doseq [[ns-sym verbs] {'hive-agent.swarm.tools.agent.kill      [:kill :kill-batch]
                              'hive-agent.swarm.tools.agent.broadcast [:broadcast]}]
        (with-reloaded ns-sym
          (fn []
            (doseq [verb verbs
                    :let [handler (get-in specs [verb :handler])
                          fresh   (ns-resolve (the-ns ns-sym) (symbol (str "handle-" (name verb))))]]
              (with-redefs-fn {fresh (fn [& _] (answer verb))}
                #(is (= (answer verb) (handler {}))
                     (str "the mount-time " verb " handler dispatches through the reloaded ns"))))))))))
