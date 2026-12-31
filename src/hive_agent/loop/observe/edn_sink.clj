;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.loop.observe.edn-sink
  "Append-only per-agent EDN observation adapter."
  (:require [hive-agent.loop.observe :as observe]
            [clojure.java.io :as io]))

(defn render-line
  "One EDN line for a kind and record."
  [kind record]
  (str (pr-str (assoc record :kind kind)) "\n"))

(defonce ^:private append-lock (Object.))

(defn- safe-agent-id [id]
  (apply str (map (fn [c]
                    (if (or (Character/isLetterOrDigit ^char c)
                            (= c \-) (= c \_)) c \_))
                  (str id))))

(defn edn-sink
  "An observer writing one file per selected agent. Appends under a shared
   lock so even separately constructed adapters cannot interleave lines."
  [{:keys [dir agent-pred]}]
  (let [emit (fn [kind record]
               (when (agent-pred (:agent-id record))
                 (locking append-lock
                   (let [directory (io/file dir)
                         file (io/file directory (str (safe-agent-id (:agent-id record)) ".edn"))]
                     (.mkdirs directory)
                     (with-open [writer (io/writer file :append true)]
                       (.write writer (render-line kind record)))))))]
    (reify observe/ICallObserver
      (on-llm-call [_ call] (emit :llm-call call))
      (on-tool-result [_ result] (emit :tool-result result)))))
