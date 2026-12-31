(ns hive-agent.loop.session
  "Compatibility facade for `hive-agent.loop.session.lifecycle`."
  (:require [hive-agent.loop.session.lifecycle :as lifecycle]))

(defn start! [& args] (apply lifecycle/start! args))
(defn finish! [& args] (apply lifecycle/finish! args))
