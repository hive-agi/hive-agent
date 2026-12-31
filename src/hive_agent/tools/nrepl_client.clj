(ns hive-agent.tools.nrepl-client
  "A direct in-JVM nREPL client: how a project-nrepl eval reaches the nREPL a
   clojure_eval port argument names, with no editor in between.

   INreplClient is the port. hive-agent.tools.eval-target's ProjectNreplTarget
   holds one under :nrepl-client; production uses `shared`, a
   PooledNreplClient over nrepl.core, and tests hand it a stub.

   Each eval clones its own nREPL session, evaluates in it and closes it. So
   concurrent callers on one port never share a session (there is no
   `port-<n>` session name to collide on), and what one eval binds in its
   session (in-ns, set!) never leaks into the next.

   Connections are pooled per port. A connection returns to the pool only
   after a clean eval and a clean session close; a failed, timed-out or broken
   one is closed. A pooled connection that no longer answers (its server
   restarted) is closed with every other idle connection to that port, and
   the eval moves to a fresh connection. Nothing is retried once the eval op
   has been sent.

   Failures are plain: connection refused on port N, a timeout, an eval
   error. No editor is involved, so none can be named."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [nrepl.core :as nrepl]
            [nrepl.transport :as transport]))

(defprotocol INreplClient
  (nrepl-eval! [this port code opts]
    "Evaluate CODE (one or more top-level forms) on the nREPL listening on
     PORT. OPTS :timeout-ms caps the whole eval (default: the client's).
     Result: (ok text) or (err category {:message m}). Never throws."))

(def default-timeout-ms
  "How long an eval may run before it is interrupted: 10 minutes, the same
   ceiling bb-mcp's clojure_eval uses."
  600000)

(def ^:private session-op-timeout-ms
  "How long clone and close may take. A healthy server answers both at once."
  10000)

;; -----------------------------------------------------------------------------
;; Responses (pure)
;; -----------------------------------------------------------------------------

(defn- status?
  "True when nREPL response MSG carries status S."
  [msg s]
  (boolean (some #(= s (name %)) (:status msg))))

(defn render
  "The tool text for the responses to one eval, as a Result. Pure.
   stdout, then stderr, then one `=> value` line per form evaluated. An eval
   error is an :eval-target/eval-failed err carrying the exception class and
   that same text."
  [responses]
  (let [out    (apply str (keep :out responses))
        err    (apply str (keep :err responses))
        values (keep :value responses)
        ex     (some :ex responses)
        text   (->> [(str/trimr out)
                     (str/trimr err)
                     (str/join "\n" (map #(str "=> " %) values))]
                    (remove str/blank?)
                    (str/join "\n"))]
    (if (or ex (some #(status? % "eval-error") responses))
      (r/err :eval-target/eval-failed
             {:message (str (or ex "eval-error") (when-not (str/blank? text) (str "\n" text)))})
      (r/ok (if (str/blank? text) "=> nil" text)))))

;; -----------------------------------------------------------------------------
;; One exchange on one connection (effectful)
;; -----------------------------------------------------------------------------

(defn- now [] (System/currentTimeMillis))

(defn- close-quietly!
  [t]
  (try (.close ^java.io.Closeable t) (catch Throwable _ nil)))

(defn- exchange!
  "Send MSG on transport T and collect the responses to it until one carries
   a done status or DEADLINE (epoch ms) passes: {:responses [..] :done? bool}.
   Responses to any other message are skipped. Throws when the connection
   fails."
  [t msg deadline]
  (let [id (str (random-uuid))]
    (transport/send t (assoc msg :id id))
    (loop [acc []]
      (let [left (- deadline (now))
            m    (when (pos? left) (transport/recv t left))]
        (cond
          (nil? m)           {:responses acc :done? false}
          (not= id (:id m))  (recur acc)
          (status? m "done") {:responses (conj acc m) :done? true}
          :else              (recur (conj acc m)))))))

(defn- open-session!
  "The id of a new nREPL session on T. Throws when the server does not open
   one by DEADLINE (capped at `session-op-timeout-ms`)."
  [t deadline]
  (let [{:keys [responses done?]}
        (exchange! t {:op "clone"} (min deadline (+ (now) session-op-timeout-ms)))]
    (or (some :new-session responses)
        (throw (ex-info (if done?
                          "the server answered clone without a session"
                          (str "no answer to clone within " session-op-timeout-ms " ms"))
                        {:responses responses})))))

(defn- close-session!
  "True when T closed SESSION cleanly. Never throws."
  [t session]
  (try
    (:done? (exchange! t {:op "close" :session session} (+ (now) session-op-timeout-ms)))
    (catch Throwable _ false)))

(defn- abandon!
  "Interrupt and close SESSION without waiting, then close T. Never throws."
  [t session]
  (doseq [op ["interrupt" "close"]]
    (try (transport/send t {:op op :session session :id (str (random-uuid))})
         (catch Throwable _ nil)))
  (close-quietly! t))

;; -----------------------------------------------------------------------------
;; Connection pool: port -> [idle transport ..]
;; -----------------------------------------------------------------------------

(defn- take-idle!
  "An idle connection to PORT, removed from POOL, or nil."
  [pool port]
  (let [[before] (swap-vals! pool (fn [m]
                                    (let [v (get m port)]
                                      (if (seq v) (assoc m port (pop v)) m))))]
    (peek (get before port))))

(defn- give-back!
  "Return T to POOL as an idle connection to PORT; close it instead when
   MAX-IDLE are idle already."
  [pool port t max-idle]
  (let [[before after] (swap-vals! pool (fn [m]
                                          (let [v (get m port [])]
                                            (if (< (count v) max-idle)
                                              (assoc m port (conj v t))
                                              m))))]
    (when (identical? before after)
      (close-quietly! t))))

(defn- drop-idle!
  "Close and forget every idle connection to PORT in POOL."
  [pool port]
  (let [[before] (swap-vals! pool dissoc port)]
    (run! close-quietly! (get before port))))

(defn connect
  "Default connector: a bencode Transport to the nREPL on HOST:PORT. Throws
   when nothing accepts the connection."
  [host port]
  (nrepl/connect :host host :port port))

(defn- acquire!
  "{:transport t :session id} on PORT. An idle pooled connection is reused
   when it still opens a session; one that does not is closed with every
   other idle connection to PORT, and a fresh connection is made. Throws when
   the fresh connection cannot be made or opens no session."
  [{:keys [pool connect-fn host]} port deadline]
  (or (when-let [t (take-idle! pool port)]
        (try
          {:transport t :session (open-session! t deadline)}
          (catch Throwable _
            (close-quietly! t)
            (drop-idle! pool port)
            nil)))
      (let [t (connect-fn host port)]
        (try
          {:transport t :session (open-session! t deadline)}
          (catch Throwable e
            (close-quietly! t)
            (throw e))))))

(defn- unreachable
  "The err for an nREPL on HOST:PORT that could not be reached, from E."
  [host port ^Throwable e]
  (r/err :eval-target/unreachable
         {:message (if (instance? java.net.ConnectException e)
                     (str (str/lower-case (or (ex-message e) "connection failed"))
                          " on port " port " (" host ":" port "): no nREPL accepts connections there")
                     (str "cannot open an nREPL session on port " port " (" host ":" port "): "
                          (.getName (class e)) ": " (ex-message e)))}))

(defrecord PooledNreplClient [host pool connect-fn max-idle timeout-ms]
  INreplClient
  (nrepl-eval! [this port code opts]
    (try
      (let [ms       (or (:timeout-ms opts) timeout-ms default-timeout-ms)
            deadline (+ (now) ms)
            conn     (try (r/ok (acquire! this port deadline))
                          (catch Throwable e (unreachable host port e)))]
        (r/let-ok [{t :transport session :session} conn]
          (let [outcome (try (exchange! t {:op "eval" :code code :session session} deadline)
                             (catch Throwable e {:failure e}))]
            (cond
              (:failure outcome)
              (do (close-quietly! t)
                  (r/err :eval-target/connection-lost
                         {:message (str "lost the connection to the nREPL on port " port
                                        " during the eval: " (ex-message (:failure outcome)))}))

              (not (:done? outcome))
              (let [out (str/trim (apply str (keep :out (:responses outcome))))]
                (abandon! t session)
                (r/err :eval-target/timeout
                       {:message (str "no answer from the nREPL on port " port " within " ms
                                      " ms; the eval was interrupted"
                                      (when-not (str/blank? out) (str "\noutput so far:\n" out)))}))

              :else
              (do (if (close-session! t session)
                    (give-back! pool port t max-idle)
                    (close-quietly! t))
                  (render (:responses outcome)))))))
      (catch Throwable e
        (r/err :eval-target/eval-failed
               {:message (str (.getName (class e)) ": " (ex-message e))})))))

(defn pooled-client
  "A PooledNreplClient with its own pool. OPTS: :host (default \"localhost\"),
   :connect-fn (fn [host port] -> nrepl Transport; default `connect`),
   :max-idle connections kept per port (default 4), :timeout-ms per eval
   (default `default-timeout-ms`), :pool (an atom; default a fresh one)."
  ([] (pooled-client {}))
  ([{:keys [host connect-fn max-idle timeout-ms pool]}]
   (->PooledNreplClient (or host "localhost") (or pool (atom {})) (or connect-fn connect)
                        (or max-idle 4) (or timeout-ms default-timeout-ms))))

(defn idle-count
  "How many idle connections to PORT CLIENT pools."
  [client port]
  (count (get @(:pool client) port)))

(defn close!
  "Close every idle connection CLIENT pools. Evals in flight keep theirs."
  [client]
  (let [[before] (reset-vals! (:pool client) {})]
    (run! close-quietly! (mapcat val before))))

(defonce ^:private shared-pool
  ;; Outlives a reload of this namespace, so a hot reload neither leaks the
  ;; idle connections nor strands them on a stale record class.
  (atom {}))

(def shared
  "The JVM-wide client the project-nrepl target uses: one pool for every agent."
  (pooled-client {:pool shared-pool}))
