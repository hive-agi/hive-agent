(ns hive-agent.sixth-sense.attach-test
  "A source that finds no host at start! is remembered and retried lazily by
   reads (bounded), and `ss status` reports every source's attachment."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest testing is]]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.mcp-tool :as tool]))

(defprotocol StubDeliveryChannel
  (channel-id [this])
  (available? [this])
  (deliver! [this event]))

(defn- flaky-port
  "A delivery port that is absent until `up?` is set; counts lookups."
  []
  (let [up? (atom false) lookups (atom 0) channels (atom {})]
    {:up? up? :lookups lookups :channels channels
     :port-fn (fn []
                (swap! lookups inc)
                (when @up?
                  {:protocol StubDeliveryChannel
                   :register! (fn [ch] (swap! channels assoc :sixth-sense ch))
                   :unregister! (fn [id] (swap! channels dissoc id))}))}))

(deftest delivery-source-reports-its-attachment
  (let [{:keys [up? port-fn]} (flaky-port)
        src (collect/delivery-channel-source port-fn)]
    (collect/attach! src identity)
    (is (false? (collect/attached? src)) "no host: not attached")
    (reset! up? true)
    (collect/attach! src identity)
    (is (true? (collect/attached? src)))
    (collect/detach! src)
    (is (false? (collect/attached? src))))
  (testing "a throwing registry is a miss, not an exception"
    (let [src (collect/delivery-channel-source
               (constantly {:protocol nil :register! (fn [_] (throw (ex-info "boom" {})))
                            :unregister! identity}))]
      (is (= src (collect/attach! src identity)))
      (is (false? (collect/attached? src)))))
  (is (= :pending-asks (collect/source-name (collect/pending-ask-source (constantly nil) (constantly 0))))))

(deftest retry-due-is-pure
  (is (api/retry-due? nil 0 5000))
  (is (not (api/retry-due? 1000 5999 5000)))
  (is (api/retry-due? 1000 6000 5000)))

(deftest a-missed-source-is-retried-lazily-and-boundedly
  (api/stop!)
  (let [{:keys [up? lookups port-fn]} (flaky-port)
        src (collect/delivery-channel-source port-fn)]
    (try
      (is (= 1 (api/start! [src] nil)))
      (is (= [{:id :delivery-channel :attached false}] (api/sources-status)))
      (let [n @lookups]
        (api/drain {})
        (api/recent {})
        ((:drain! (api/sense-port)) {:consumer "attach-test"})
        (is (= n @lookups) "within the retry interval reads do not retry"))
      (reset! up? true)
      (testing "a later start! is not blocked by the cached partial attach"
        (is (= 1 (api/start! [src] nil)))
        (is (= [{:id :delivery-channel :attached true}] (api/sources-status))))
      (testing "once attached, reads never look the host up again"
        (let [n @lookups]
          (api/ensure-attached! true)
          (api/drain {})
          (is (= n @lookups))))
      (finally (api/stop!)))))

(deftest a-read-retries-after-the-interval
  (api/stop!)
  (let [{:keys [up? port-fn]} (flaky-port)
        src (collect/delivery-channel-source port-fn)]
    (try
      (api/start! [src] nil)
      (reset! up? true)
      (let [cell @#'api/attached*]
        (swap! cell assoc :last-try (- (System/currentTimeMillis) api/retry-interval-ms 1)))
      (api/recent {})
      (is (true? (collect/attached? src)) "the read re-attached it")
      (finally (api/stop!)))))

(deftest ss-status-is-read-only-and-complete
  (api/stop!)
  (try
    (api/start! [(collect/pending-ask-source (constantly nil) (constantly 0))] nil)
    (let [r    (tool/handle-ss {:command "ss status"})
          body (json/read-str (:text r))]
      (is (not (:isError r)))
      (is (= [{"id" "pending-asks" "attached" false}] (get body "sources")))
      (is (integer? (get body "head")))
      (is (string? (get body "epoch")))
      (is (map? (get body "consumers")))
      (is (some #{"truncated"} (get body "classes")))
      (is (pos? (get body "aliases")))
      (is (string? (get-in body ["snapshot" "path"]))))
    (testing "a port may supply its own status"
      (let [st {:sources [] :head 3 :epoch nil :consumers {"c" 2} :classes [:sense/ask]
                :aliases 0 :snapshot {:path "/x" :attached true}}]
        (is (= {"sources" [] "head" 3 "consumers" {"c" 2} "classes" ["ask"] "aliases" 0
                "snapshot" {"path" "/x" "attached" true}}
               (json/read-str (:text (tool/handle-status {:status (constantly st)})))))))
    (finally (api/stop!))))

(deftest the-classes-enum-is-derived-from-the-registry
  (let [desc (get-in tool/param-specs ["classes" :description])]
    (is (nil? (get-in tool/param-specs ["classes" :items :enum])) "the class set is open: no enum")
    (doseq [c ["ask" "blocked" "rate-limited" "completed" "truncated" "error" "context-death" "never-started" "commit" "progress"]]
      (is (re-find (re-pattern (str "\\b" c "\\b")) desc) c))))
