(ns hive-agent.loop.turn-input
  "Compatibility facade for `hive-agent.loop.turn.input`."
  (:require [hive-agent.loop.turn.input :as input]))

(defn user-message [& args] (apply input/user-message args))
(defn prepare! [& args] (apply input/prepare! args))
