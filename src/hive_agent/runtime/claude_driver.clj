(ns hive-agent.runtime.claude-driver
  "Claude execution driver for Hive's transcript-owning worker."
  (:require [hive-agent.runtime.claude :as claude]
            [hive-agent.runtime.event-stream :as stream]
            [hive-agent.runtime.lifetime :as lifetime]
            [hive-agent.runtime.worker :as worker]))

(defprotocol IClaudeSessionFactory
  (open-session! [factory session-id callbacks]))

(defprotocol IClaudeSessionResume
  (resume-session! [factory session-id callbacks]
    "Reopen a host-owned native session without creating a replacement."))

(defrecord NativeSessions [paths]
  worker/IModelSelection
  (select-model [this model] (assoc this :paths (assoc paths :model model)))
  IClaudeSessionFactory
  (open-session! [_ session-id callbacks]
    (claude/start! (assoc paths :session-id session-id :resume? false) callbacks))
  IClaudeSessionResume
  (resume-session! [_ session-id callbacks]
    (claude/start! (assoc paths :session-id session-id :resume? true) callbacks)))

(defn stop-and-await! [client]
  (stream/close! client)
  ;; A timeout observes the same child. Never replace or replay it.
  (loop []
    (when-not (lifetime/await-exit! client 1000)
      (recur))))

(defrecord ClaudeExecution [sessions]
  worker/IModelSelection
  (select-model [this model]
    (when-not (claude/supported-model? model)
      (throw (ex-info "Unsupported Claude model." {:error :claude/unsupported-model :model model})))
    (when-not (satisfies? worker/IModelSelection sessions)
      (throw (ex-info "Claude session factory cannot select a model."
                      {:error :claude/model-selection-unavailable})))
    (assoc this :sessions (worker/select-model sessions model)))
  worker/INativeExecution
  (execute! [this run-id task emit! cancelled?]
    (dissoc (worker/execute-session! this run-id task nil emit! cancelled?) :native-session))
  worker/INativeSessionExecution
  (execute-session! [_ run-id task native-session emit! cancelled?]
    (when-not (and (claude/session-id? (or native-session run-id))
                   (or (nil? native-session) (satisfies? IClaudeSessionResume sessions)))
      (throw (ex-info "Native session restoration unavailable." {})))
    (let [session-id (or native-session run-id)
          done (promise)
          client ((if native-session resume-session! open-session!)
                   sessions session-id
                   {:on-event
                    (fn [event]
                      (when-let [update (claude/public-update session-id event)]
                        (if (:terminal update)
                          (deliver done {:state (if (= "completed" (:status update))
                                                  :succeeded :failed)})
                          (emit! update))))
                    :on-disconnect (fn [_] (deliver done {:state :failed :error :claude/disconnected}))})]
      (try
        (when-not (and (satisfies? stream/IEventStream client)
                       (satisfies? lifetime/IProcessExit client))
          (throw (ex-info "Invalid native session ports." {})))
        (let [sent (claude/prompt! client session-id task)]
          (if (:error sent)
            {:state :failed :error :claude/send-failed}
            (loop []
              (let [out (deref done 100 ::pending)]
                (cond
                  (not= ::pending out) (cond-> out
                                        (= :succeeded (:state out))
                                        (assoc :native-session session-id))
                  (cancelled?) {:state :cancelled}
                  :else (recur))))))
        (finally (stop-and-await! client))))))

(defn driver [sessions]
  (when-not (satisfies? IClaudeSessionFactory sessions)
    (throw (ex-info "Invalid Claude session factory." {})))
  (->ClaudeExecution sessions))
