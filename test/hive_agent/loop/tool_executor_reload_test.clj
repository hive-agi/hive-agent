;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.loop.tool-executor-reload-test
  "make-tool-executor resolves the bridge per call, and falls back to the
   vars it resolved at spawn when a reload left the bridge unresolvable."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.loop.bb-agentic :as bb-agentic]
            [hive-agent.tools.bridge :as bridge]))

(def ^:private make-tool-executor #'bb-agentic/make-tool-executor)

(defn- bridge-sym? [sym]
  (= "hive-agent.tools.bridge" (namespace sym)))

(deftest follows-a-reinterned-bridge-var
  ;; A reload interns NEW vars; model that by resolving the bridge symbol to a
  ;; different Var object after the executor is built.
  (with-redefs [bridge/execute-tool-calls (fn [_ctx calls] (map (constantly :spawn) calls))]
    (let [exec (make-tool-executor {:cwd "/tmp" :agent-id "t" :eval-target :coordinator} nil)
          reloaded (clojure.lang.Var/create (fn [_ctx calls] (map (constantly :reloaded) calls)))
          real-resolve requiring-resolve]
      (is (= [:spawn] (exec [{:id "a"}])))
      (with-redefs [requiring-resolve (fn [sym]
                                        (if (= sym 'hive-agent.tools.bridge/execute-tool-calls)
                                          reloaded
                                          (real-resolve sym)))]
        (is (= [:reloaded] (exec [{:id "a"}])) "a ling built before the reload runs the reloaded code")))))

(deftest a-failed-reload-falls-back-to-the-spawn-vars
  (with-redefs [bridge/execute-tool-calls (fn [_ctx calls] (map (constantly :spawn) calls))]
    (let [exec (make-tool-executor {:cwd "/tmp" :agent-id "t" :eval-target :coordinator} nil)
          real-resolve requiring-resolve]
      (with-redefs [requiring-resolve (fn [sym]
                                        (if (bridge-sym? sym)
                                          (throw (ex-info "Failed to load namespace" {:sym sym}))
                                          (real-resolve sym)))]
        (is (= [:spawn] (exec [{:id "a"}])) "the ling keeps running on the code it spawned with")))))

(deftest a-half-loaded-bridge-falls-back-to-the-spawn-vars
  ;; A def that fails to compile leaves its var interned but unbound.
  (with-redefs [bridge/execute-tool-calls (fn [_ctx calls] (map (constantly :spawn) calls))]
    (let [exec (make-tool-executor {:cwd "/tmp" :agent-id "t" :eval-target :coordinator} nil)
          unbound (clojure.lang.Var/create)
          real-resolve requiring-resolve]
      (.unbindRoot unbound)
      (with-redefs [requiring-resolve (fn [sym]
                                        (if (= sym 'hive-agent.tools.bridge/execute-tool-calls)
                                          unbound
                                          (real-resolve sym)))]
        (is (= [:spawn] (exec [{:id "a"}])))))))
