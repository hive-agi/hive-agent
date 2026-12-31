(ns hive-agent.swarm.admission
  "The host's spawn admission, read from hive-agent (GUARD-ROUTE-PIN, an earlier bug report).

   hive-mcp judges the provider and model a spawn will actually run through
   the fn a policy addon (hive-guard) registers under the extension key
   :spawn/admission: (admit route) -> nil | refusal map. hive-agent has two
   spawn paths that must ask the same question:

     - ling-wave members, which start through the headless backend directly
       and never pass hive-mcp's Ling.spawn!;
     - the router overlay's pools, which must not pick a member the policy
       refuses (the pool is filtered, so a pinned member is chosen instead of
       the spawn being refused).

   The host is soft-resolved: hive-mcp is not a dependency of the shipped
   tree. No host, or no admission registered, admits everything. A throwing
   admission refuses (fail closed)."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def host-admission-port
  "The ONE definition of the admission key: the host's port var. hive-mcp,
   hive-guard and hive-agent all read it there; none carries its own copy."
  'hive-mcp.extensions.spawn-admission/ext-key)

(defn ext-key
  "The host extension key the admission fn is registered under, read from
   the host's port at call time (soft: no hive-mcp require). nil without a
   host."
  []
  (try (some-> (requiring-resolve host-admission-port) deref)
       (catch Throwable _ nil)))

(defn host-admission
  "The admission fn the host registered, or nil."
  []
  (try
    (when-let [k (ext-key)]
      (when-let [get-ext (requiring-resolve 'hive-mcp.extensions.registry/get-extension)]
        (get-ext k)))
    (catch Throwable _ nil)))

(def ^:dynamic *admission*
  "0-arg port answering the admission fn (or nil). Rebound by tests."
  host-admission)

(defn- label [{:keys [provider model]}]
  (str (or (some-> provider name) "?") ":" (or model "?")))

(defn refusal
  "nil when ROUTE ({:provider :model ...}) may run, else a refusal map with
   :message naming the route. ADMIT defaults to the host's."
  ([route] (refusal route (*admission*)))
  ([route admit]
   (when admit
     (let [ans (try (admit route)
                    (catch Throwable t
                      {:reason "spawn-admission-failed"
                       :message (str "Spawn refused: the spawn admission check failed ("
                                     (ex-message t) ") on " (label route) ".")}))]
       (cond
         (nil? ans) nil
         (map? ans) (merge {:reason "spawn-model-off-policy"
                            :message (str "Spawn refused: " (label route) " is outside the model policy.")}
                           ans
                           {:refused true :provider (some-> (:provider route) name)
                            :model (:model route)})
         :else {:refused true :reason "spawn-admission-failed"
                :provider (some-> (:provider route) name) :model (:model route)
                :message (str "Spawn refused: the spawn admission check answered "
                              (pr-str ans) " for " (label route) ".")})))))

(defn refused-members
  "The [provider model] pairs among MEMBERS the admission refuses, as a set
   (the router strategy's :unhealthy shape). Empty with no admission."
  ([members] (refused-members members (*admission*)))
  ([members admit]
   ;; One admission per distinct [provider model] of this call: a pool lists
   ;; a pair once per weight or pool, and each admission reads the matrix.
   (if-not admit
     #{}
     (into #{} (filter (fn [[p mdl]] (refusal {:provider p :model mdl} admit)))
           (distinct (map (juxt :provider :model) members))))))

(defn wave-refusals
  "One refusal per resolved wave member DESCRIPTORS the admission refuses,
   each with :member (its index). Empty when every member may run."
  ([descriptors] (wave-refusals descriptors (*admission*)))
  ([descriptors admit]
   (into [] (keep-indexed
             (fn [i d]
               (when-let [r (refusal {:provider (:provider d) :model (:model d)
                                      :presets (:presets d) :task (:task d)}
                                     admit)]
                 (assoc r :member i))))
         descriptors)))

(defn wave-refusal-message
  [refusals]
  (str "ling-wave refused before any member started: "
       (str/join "; " (map #(str "member " (:member %) " " (:message %)) refusals))))

(m/=> ext-key [:=> [:cat] [:maybe :qualified-keyword]])
(m/=> host-admission [:=> [:cat] [:maybe ifn?]])
(m/=> refusal [:function [:=> [:cat :map] [:maybe :map]] [:=> [:cat :map [:maybe ifn?]] [:maybe :map]]])
(m/=> refused-members [:function [:=> [:cat [:sequential :map]] [:set :any]]
                       [:=> [:cat [:sequential :map] [:maybe ifn?]] [:set :any]]])
(m/=> wave-refusals [:function [:=> [:cat [:sequential :map]] [:vector :map]]
                     [:=> [:cat [:sequential :map] [:maybe ifn?]] [:vector :map]]])
