(ns hive-agent.tools.call-args
  "Flattening of a compact tool call's `extra_params` carrier.

   Pure and with no dependency on the scope or the bridge: the run-tools
   endpoint and the ling loop both call `flatten`, so the arguments the scope
   judges and the arguments the bridge runs cannot drift apart (review
   an earlier report)."
  (:require [malli.core :as m]))

(defn flatten
  "ARGS (a map, or nil) with ONE level of `extra_params` merged in, the way
   the host dispatcher flattens a compact call. nil when an `extra_params` is
   LEFT after that one unwrap (nested) or a key is given both at the top
   level and in extra_params with different values (ambiguous): a call the
   scope judged as one command must never run as another, so it is refused."
  [args]
  (let [args  (if (map? args) (update-keys args keyword) {})
        extra (get args :extra_params)
        base  (dissoc args :extra_params)]
    (if (map? extra)
      (let [extra (update-keys extra keyword)
            clash (some (fn [[k v]] (and (contains? base k) (not= v (get base k)))) extra)]
        (when-not clash
          (let [merged (merge base extra)]
            (when-not (contains? merged :extra_params) merged))))
      base)))

(m/=> flatten [:=> [:cat :any] [:maybe :map]])
