(ns hive-agent.events.fx
  "Side-effect handlers (re-frame `reg-fx`) for hive-agent domain events.

   Domain handlers in `hive-agent.events.handlers` return `{:fx-id payload}`
   maps; `hive.events.fx/do-fx` then dispatches each entry to a handler
   registered here. Each fx handler is a thin requiring-resolve bridge to
   legacy hive-mcp infrastructure, wrapped in `r/rescue` so missing
   classpath or downstream errors degrade silently.

   Registered fx ids:
   - :legacy-dispatch         : re-entrant synchronous dispatch
   - :hivemind/shout          — direct hivemind shout (always-visible)
   - :datascript/update-slave — DataScript ling status write
   - :nats/publish-agent-event — NATS backbone agent event
   - :journal/record-task-result — JVM event journal write

   Loading this ns auto-registers all fx handlers via top-level reg-fx calls."
  (:require [hive.events :as ev]
            [hive-dsl.result :as r]
            [hive-agent.events.shout-filters :as sf]))

(ev/reg-fx
 :legacy-dispatch
 (fn [legacy-event]
   (r/rescue nil
     (ev/dispatch-sync legacy-event))))

(ev/reg-fx
 :hivemind/shout
 (fn [{:keys [agent-id event-type message data]}]
   (r/rescue nil
     (sf/shout! {:agent-id agent-id :event-type event-type :message message :data data}
                (fn [_]
                  (when-let [f (requiring-resolve 'hive-mcp.hivemind.messaging/shout!)]
                    (f agent-id event-type (assoc (or data {}) :message message))))))))

(def ^:private slave-update-keys
  "Status payload key -> slave attribute. The failure's message lands both
   as :ling/error-message and as :slave/error-message, which the never-started
   sense (hive-agent.sixth-sense.liveness/slave->spawn) reads; a backend that
   keeps a wire log reports its last line as :wire-tail."
  [[:error/type :ling/error-type]
   [:recovery/rail :ling/recovery-rail]
   [:provider :ling/error-provider]
   [:message :ling/error-message]
   [:message :slave/error-message]
   [:http-status :ling/error-status]
   [:wire-tail :slave/wire-tail]])

(defn slave-updates
  "The slave attributes a :datascript/update-slave PAYLOAD writes. Pure."
  [payload]
  (into {:slave/status (:status payload)}
        (keep (fn [[source target]]
                (when-some [v (get payload source)] [target v])))
        slave-update-keys))

(ev/reg-fx
 :datascript/update-slave
 (fn [{:keys [agent-id] :as payload}]
   (r/rescue nil
     (when-let [f (requiring-resolve 'hive-mcp.swarm.datascript.lings/update-slave!)]
       (f agent-id (slave-updates payload))))))

(ev/reg-fx
 :nats/publish-agent-event
 (fn [{:keys [event-type ling-id result run-id task-id]}]
   (r/rescue nil
     (sf/shout!
      {:agent-id ling-id :event-type event-type
       :data {:channel :nats :result result :run-id run-id :task-id task-id}}
      (fn [_]
        (when-let [f (requiring-resolve 'hive-mcp.nats.bridge/publish-agent-event!)]
          (f {:event-type event-type
              :ling-id    ling-id
              :result     result
              :timestamp  (System/currentTimeMillis)}))
        (when (and run-id (not= :parked event-type))
          (when-let [wf (requiring-resolve 'hive-mcp.nats.bridge/publish-wave-event!)]
            (wf {:run-id     run-id
                 :task-id    task-id
                 :event-type :completed
                 :ling-id    ling-id}))))))))

(ev/reg-fx
 :journal/record-task-result
 (fn [{:keys [task-id ling-id event]}]
   (r/rescue nil
     (when (and task-id ling-id)
       (sf/shout!
        {:agent-id ling-id :event-type :journal/task-result
         :data {:channel :journal :task-id task-id :event event}}
        (fn [_]
          (when-let [f (requiring-resolve 'hive-mcp.tools.swarm.channel/record-task-result!)]
            (f task-id (assoc event :slave-id ling-id)))))))))

;; -----------------------------------------------------------------------------
;; SplitTranscriptStore — embed + upsert / status flip
;; -----------------------------------------------------------------------------

(ev/reg-fx
 :transcript/embed-and-upsert
 (fn [{:keys [agent-id vec-storage-id role project-id turn content]}]
   ;; Boundary: compute embedding (hive-mcp embedding service), then upsert
   ;; into the vector-index half (qdrant today, any backend tomorrow) of
   ;; the SplitTranscriptStore. On success dispatch :transcript/embed-ready;
   ;; on failure :transcript/embed-failed. Lazy resolves throughout.
   (r/rescue nil
     (let [get-store     (requiring-resolve 'hive-agent.loop.transcript.handlers/get-store)
           split-index   (requiring-resolve 'hive-agent.loop.transcript.split-store/index-store)
           tstore-append (requiring-resolve 'hive-agent.loop.transcript.store/append-entry!)
           embed-coll-fn (requiring-resolve 'hive-agent.config/resolve-transcript-embedding-collection)
           embed-fn      (requiring-resolve 'hive-mcp.embeddings.service/embed-for-collection)
           dispatch      (requiring-resolve 'hive.events/dispatch)
           build-ready   (requiring-resolve 'hive-agent.events.builders/transcript-embed-ready)
           build-failed  (requiring-resolve 'hive-agent.events.builders/transcript-embed-failed)
           emit-failed!  (fn [msg]
                           (when (and dispatch build-failed)
                             (dispatch (build-failed {:agent-id       agent-id
                                                      :vec-storage-id vec-storage-id
                                                      :turn           turn
                                                      :error-message  msg}))))]
       (try
         (let [store     (when get-store (get-store agent-id))
               index     (when (and store split-index) (split-index store))
               coll      (when embed-coll-fn (embed-coll-fn))
               embedding (when (and embed-fn coll) (embed-fn coll content))
               entry     {:transcript/agent-id        agent-id
                          :transcript/project-id      (or project-id "global")
                          :transcript/turn            turn
                          :transcript/role            (some-> role keyword)
                          :transcript/content         content
                          :transcript/timestamp       (System/currentTimeMillis)
                          :transcript/vec-storage-id  vec-storage-id
                          :embedding                  embedding}]
           (cond
             (not index)     (emit-failed! "split-index-store not available")
             (not embedding) (emit-failed! "embedding service returned no vector")
             :else
             (let [up-r (tstore-append index entry)]
               (if (and (map? up-r) (contains? up-r :ok))
                 (when (and dispatch build-ready)
                   (dispatch (build-ready {:agent-id       agent-id
                                           :vec-storage-id vec-storage-id
                                           :turn           turn})))
                 (emit-failed! (str (or (:error up-r) up-r)))))))
         (catch Throwable t
           (emit-failed! (.getMessage t))))))))

(ev/reg-fx
 :transcript/flip-embedding-status
 (fn [{:keys [agent-id vec-storage-id status attempts]}]
   ;; Mutate the structural Datalevin row: status flip + optional attempts bump.
   ;; The split-store exposes the structural half via `structural-store`.
   (r/rescue nil
     (let [get-store    (requiring-resolve 'hive-agent.loop.transcript.handlers/get-store)
           split-struct (requiring-resolve 'hive-agent.loop.transcript.split-store/structural-store)
           flip!        (requiring-resolve 'hive-agent.loop.transcript.datalevin-store/flip-embedding-status!)]
       (when-let [store (and get-store (get-store agent-id))]
         (when-let [structural (and split-struct (split-struct store))]
           (when flip!
             (cond-> [structural vec-storage-id status]
               attempts (conj :attempts attempts)
               true     (->> (apply flip!))))))))))
