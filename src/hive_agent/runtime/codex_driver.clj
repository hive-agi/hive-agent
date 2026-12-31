(ns hive-agent.runtime.codex-driver
  "Codex app-server execution with owned turn completion and bounded early events."
  (:require [hive-agent.runtime.codex :as codex]
            [hive-agent.runtime.rpc-driver :as driver]
            [hive-agent.runtime.worker :as worker]
            [hive-agent.runtime.workspace :as ws]
            [clojure.data.json :as json]))

(defrecord CodexExecution [runtimes mode]
  worker/IModelSelection
  (select-model [this model] (assoc this :model model))
  worker/ITurnLimit
  (limit-turns [this max-turns] (assoc this :max-turns max-turns))
  worker/INativeExecution
  (execute! [this run-id task emit! cancelled?]
    (dissoc (worker/execute-session! this run-id task nil emit! cancelled?) :native-session))
  worker/INativeSessionExecution
  (execute-session! [this _run-id task native-session emit! cancelled?]
    (when-not (or (nil? native-session) (codex/identifier? native-session))
      (throw (ex-info "Invalid native thread." {})))
    (let [model (:model this)
          gate (worker/turn-gate (:max-turns this) cancelled?)
          stop? (:stop? gate)
          coordinates (atom nil)
          buffered (atom [])
          buffered-chars (atom 0)
          disconnected (atom false)
          gate-lock (Object.)
          done (promise)
          consume! (fn [event]
                     (if (apply codex/tool-step? (conj @coordinates event))
                       ((:step! gate))
                       (when-let [update (apply codex/public-update (conj @coordinates event))]
                         (if (:terminal update)
                           (deliver done {:state (case (:status update)
                                                   "completed" :succeeded
                                                   "interrupted" :cancelled
                                                   :failed)})
                           (emit! update)))))
          client (driver/open-runtime!
                   runtimes
                   {:on-notification
                    (fn [event]
                      (when (#{"item/agentMessage/delta" "item/started" "turn/completed"} (:method event))
                        (locking gate-lock
                          (if @coordinates
                            (consume! event)
                            (if (and (< (count @buffered) 256)
                                     (<= (+ @buffered-chars (count (json/write-str event))) 1048576))
                              (do (swap! buffered-chars + (count (json/write-str event)))
                                  (swap! buffered conj event))
                              (throw (ex-info "Early event buffer full." {})))))))
                    :on-disconnect (fn [_]
                                     (locking gate-lock
                                       (reset! disconnected true)
                                       (when @coordinates
                                         (deliver done {:state :failed :error :codex/disconnected}))))})]
      (try
        (driver/wait-request! client (codex/initialize! client) stop?)
        (when (:error (codex/initialized! client))
          (throw (ex-info "Initialization incomplete." {})))
        (let [account (driver/wait-request! client (codex/account! client) stop?)]
          (when-not (codex/subscription-account? {:ok account})
            (throw (ex-info "Subscription authentication required." {}))))
        (let [thread (driver/wait-request!
                       client (if native-session
                                (codex/resume-thread! client native-session "/tmp/hive-workspace" mode model)
                                (codex/new-thread! client "/tmp/hive-workspace" mode model)) stop?)
              thread-id (get-in thread [:thread :id])
              _ (when-not (and (codex/identifier? thread-id)
                               (or (nil? native-session) (= native-session thread-id)))
                  (throw (ex-info "Invalid native thread." {})))
              turn (driver/wait-request! client (codex/prompt! client thread-id task mode) stop?)
              turn-id (get-in turn [:turn :id])]
          (when-not (codex/identifier? turn-id)
            (throw (ex-info "Invalid native turn." {})))
          (locking gate-lock
            (reset! coordinates [thread-id turn-id])
            (doseq [event @buffered] (consume! event))
            (reset! buffered [])
            (when @disconnected
              (deliver done {:state :failed :error :codex/disconnected})))
          (loop []
            (let [out (deref done 100 ::pending)]
              (cond
                (not= ::pending out) (worker/capped gate
                                       (cond-> out
                                         (= :succeeded (:state out))
                                         (assoc :native-session thread-id)))
                (stop?) (worker/capped gate {:state :cancelled})
                :else (recur)))))
        (catch Exception e (worker/capped gate (driver/failure e)))
        (finally (driver/stop-and-await! client))))))

(defn driver
  ([runtimes] (driver runtimes ws/default-mode))
  ([runtimes mode]
   (when-not (satisfies? driver/IRpcRuntimeFactory runtimes)
     (throw (ex-info "Invalid Codex runtime factory." {})))
   (when-not (contains? ws/modes mode)
     (throw (ex-info "Invalid workspace mode." {:error :runtime/invalid-workspace-mode})))
   (->CodexExecution runtimes mode)))
