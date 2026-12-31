(ns hive-agent.reload-safe-test
  "hive-agent.reload-safe/current!: a golden over its three cases (first use,
   a held value that satisfies the protocol, a stale one), driven by a local
   protocol and plain atoms."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.reload-safe :as reload-safe]
            [hive-test.golden :refer [deftest-golden]]))

(defprotocol Probe
  (probe [this]))

(defrecord Fresh [n]
  Probe
  (probe [_] [:fresh n]))

(defn- build
  "Carries the stale value's :n over, as a real rebuild carries state."
  [old]
  (->Fresh (inc (or (:n old) 0))))

(defn- run-case [initial]
  (let [ref (atom initial)
        v   (reload-safe/current! ref Probe build)]
    {:returned (probe v)
     :held     (probe @ref)
     :same?    (identical? v @ref)}))

(deftest-golden current!-cases
  "test/golden/reload_safe/current.edn"
  {:first-use (run-case nil)
   :current   (run-case (->Fresh 41))
   :stale     (run-case {:n 7})})

(deftest a-current-value-is-not-rebuilt
  (let [v   (->Fresh 1)
        ref (atom v)]
    (is (identical? v (reload-safe/current! ref Probe (fn [_] (throw (ex-info "rebuilt" {}))))))))
