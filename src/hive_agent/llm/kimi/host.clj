;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-agent.llm.kimi.host
  "Host facts the Kimi client identity is built from: a pure shaper over the
   JVM's own device facts. `hive-agent.llm.kimi.identity` turns the facts into
   headers. The only IO is reading the CLI's device_id file and the hostname."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.net InetAddress]))

(defn- read-device-id
  "The id the native CLI keeps in <kimi home>/device_id. Never created here:
   that file is the CLI's."
  [home]
  (when home
    (let [f (io/file home "device_id")]
      (when (.isFile f)
        (let [id (str/trim (slurp f))]
          (when (seq id) id))))))

(def ^:private hostname
  "Resolved once: InetAddress/getLocalHost can block on a misconfigured
   resolver, and the name does not change under a running JVM."
  (delay
    (or (not-empty (System/getenv "HOSTNAME"))
        (try (.getHostName (InetAddress/getLocalHost))
             (catch Exception _ nil)))))

(defn host-facts
  "Facts for LOCATION (the `hive-agent.auth.kimi/location` map):
   {:version :device-id :hostname :os-name :os-version :os-arch}.
   A fact the host cannot answer is nil.

   A plain function, not a protocol method: there is exactly one JVM
   implementation and it is injected by value into the Kimi provider. Keeping
   it a function means a hot-reload of this namespace in a long-lived server
   never strands a cached record instance against a new protocol generation."
  [{:keys [home client-version]}]
  {:version client-version
   :device-id (read-device-id home)
   :hostname @hostname
   :os-name (System/getProperty "os.name")
   :os-version (System/getProperty "os.version")
   :os-arch (System/getProperty "os.arch")})
