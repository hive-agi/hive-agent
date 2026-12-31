;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.reload-safe
  "Process-wide singletons that survive a live reload of the namespace that
   defines their protocol.

   A reload redefines the protocol (a new interface) while a singleton held in
   a defonce atom stays an instance of the old record class, so every protocol
   call on it throws. `current!` checks the held value against the CURRENT
   protocol on each access and rebuilds it when it no longer satisfies it."
  (:require [malli.core :as m]))

(defn current!
  "The value held in atom `ref` when it satisfies `protocol`; otherwise
   `(build old)` is swapped in and returned, `old` being the stale value (nil
   on first use) so `build` can carry state over. Thread-safe: concurrent
   callers on a stale ref agree on one rebuilt value."
  [ref protocol build]
  (let [v @ref]
    (if (satisfies? protocol v)
      v
      (swap! ref (fn [cur] (if (satisfies? protocol cur) cur (build cur)))))))

(def ^:private Protocol
  "A protocol value as `defprotocol` binds it."
  [:map {:gen/elements [clojure.core.protocols/CollReduce
                        clojure.core.protocols/IKVReduce]}
   [:on :symbol]
   [:on-interface :any]])

(m/=> current!
  ;; The held value is whatever the caller's `build` makes: unconstrained.
  [:=> [:cat
        [:fn {:error/message "an atom" :gen/schema :any :gen/fmap atom}
         #(instance? clojure.lang.IAtom %)]
        Protocol
        [:=> [:cat :any] :any]]
   :any])
