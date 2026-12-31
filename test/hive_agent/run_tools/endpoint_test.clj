(ns hive-agent.run-tools.endpoint-test
  "Unit, HTTP, token, dispatch, and ACP golden projection tests for the
   per-run loopback MCP endpoint."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.run-tools.attach :as attach]
            [hive-agent.run-tools.dispatch :as dispatch]
            [hive-agent.run-tools.endpoint :as endpoint]
            [hive-agent.run-tools.scope :as scope]
            [hive-agent.run-tools.token :as token]
            [hive-agent.tools.bridge :as bridge]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]
            [propolis.acp.v1.schema :as acp-schema])
  (:import [java.net ConnectException InetAddress URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers
            HttpResponse HttpResponse$BodyHandlers]))

(def ^:private http-client (delay (HttpClient/newHttpClient)))

(defn- post-json
  ([url tok body] (post-json url tok body {}))
  ([url tok body extra-headers]
   (let [builder (cond-> (HttpRequest/newBuilder (URI/create url))
                   tok (.header "Authorization" (str "Bearer " tok))
                   true (.header "Content-Type" "application/json"))]
     (doseq [[k v] extra-headers]
       (.header builder (str k) (str v)))
     (let [req  (.. builder (POST (HttpRequest$BodyPublishers/ofString body)) build)
           ^HttpResponse resp (.send ^HttpClient @http-client req (HttpResponse$BodyHandlers/ofString))]
       {:status (.statusCode resp)
        :body   (let [b (.body resp)]
                  (when (seq b)
                    (try (json/read-str b :key-fn keyword) (catch Exception _ b))))}))))

(def ^:private sample-surface
  (reify dispatch/IToolSurface
    (tool-schemas [_]
      [{:name "memory" :description "Hive memory."
        :inputSchema {:type "object"
                      :properties {"command" {:type "string" :enum ["add" "search"]}
                                   :query {:type "string"}}
                      :required ["command"]}}
       {:name "code" :description "Hive code."
        :inputSchema {:type "object"
                      :properties {:command {:type "string"} :file {:type "string"}}}}
       {:name "bash" :description "Shell execution."
        :inputSchema {:type "object" :properties {:command {:type "string"}}}}
       {:name "web" :description "Web search and fetch."
        :inputSchema {:type "object"
                      :properties {:command {:type "string"} :url {:type "string"}}}}])))

(defn- recording-dispatch [calls]
  (reify dispatch/IToolDispatch
    (dispatch-call [_ tool args]
      (swap! calls conj [tool args])
      {:text (str "ok:" tool ":" (:command args)) :error? false})))

(deftest token-is-redacted-everywhere-and-matched-constant-time
  (let [tok (token/mint)
        raw (token/reveal tok)]
    (is (token/token? tok))
    (is (<= 40 (count raw)))
    (is (= "[REDACTED]" (str tok)))
    (is (= "#token[REDACTED]" (pr-str tok)))
    (is (not (str/includes? (pr-str (ex-info (str "fail " tok) {:token tok})) raw)))
    (is (true? (token/matches? tok raw)))
    (is (false? (token/matches? tok (str raw "x"))))
    (is (false? (token/matches? tok nil)))))

(deftest endpoint-enforces-auth-scope-guards-and-lifecycle
  (let [calls (atom [])
        ws    (str (java.nio.file.Files/createTempDirectory
                    "rt-ep-ws-" (make-array java.nio.file.attribute.FileAttribute 0)))
        ep    (endpoint/start!
               {:scope     (scope/scope :hive-tools/read-only)
                :dispatch  (recording-dispatch calls)
                :surface   sample-surface
                :guard-ctx {:workspace ws :sandbox-root "/tmp/hive-workspace"
                            :resolve   (constantly [(InetAddress/getByAddress
                                                     (byte-array [127 0 0 1]))])}
                :run-id    "ep-test"})
        {:keys [url token name]} (:descriptor ep)
        raw (token/reveal token)]
    (try
      (is (= "hive" name))
      (is (str/starts-with? url "http://127.0.0.1:"))
      (testing "HTTP hardening: 401 missing/wrong token, 403 Origin, 405 GET, 400 parse"
        (is (= 401 (:status (post-json url nil "{}"))))
        (is (= 401 (:status (post-json url "wrong-token" "{}"))))
        (is (= 403 (:status (post-json url raw "{}" {"Origin" "https://evil.example"}))))
        (let [req  (.. (HttpRequest/newBuilder (URI/create url))
                       (header "Authorization" (str "Bearer " raw))
                       GET build)
              resp (.send ^HttpClient @http-client req (HttpResponse$BodyHandlers/ofString))]
          (is (= 405 (.statusCode resp))))
        (is (= 400 (:status (post-json url raw "{not-json"))))
        (is (= 400 (:status (post-json url raw "[]")))))
      (testing "MCP initialize, notification, ping"
        (let [init (post-json url raw (json/write-str {:jsonrpc "2.0" :id 1 :method "initialize"
                                                       :params {:protocolVersion "2025-06-18"
                                                                :capabilities {}
                                                                :clientInfo {:name "t" :version "0"}}}))]
          (is (= 200 (:status init)))
          (is (= "2025-06-18" (get-in init [:body :result :protocolVersion])))
          (is (= "hive" (get-in init [:body :result :serverInfo :name]))))
        (is (= 202 (:status (post-json url raw (json/write-str {:jsonrpc "2.0"
                                                                :method "notifications/initialized"})))))
        (is (= {} (get-in (post-json url raw (json/write-str {:jsonrpc "2.0" :id 2 :method "ping"}))
                          [:body :result]))))
      (testing "tools/list exposes ONLY granted tools on the host surface with narrowed enums"
        (let [res   (post-json url raw (json/write-str {:jsonrpc "2.0" :id 3 :method "tools/list" :params {}}))
              tools (get-in res [:body :result :tools])
              by-name (into {} (map (juxt :name identity)) tools)]
          (is (= #{"code" "memory" "web"} (set (keys by-name)))
              "bash is omitted and host-absent project/carto/kg are omitted")
          (let [mem-enum (set (get-in by-name ["memory" :inputSchema :properties :command :enum]))]
            (is (contains? mem-enum "search"))
            (is (contains? mem-enum "kg traverse"))
            (is (not (contains? mem-enum "add"))))))
      (testing "tools/call admits allowed read call and projects sandbox workspace path"
        (let [r1 (post-json url raw (json/write-str {:jsonrpc "2.0" :id 4 :method "tools/call"
                                                     :params {:name "memory"
                                                              :arguments {:command "search" :query "hi"}}}))
              r2 (post-json url raw (json/write-str {:jsonrpc "2.0" :id 5 :method "tools/call"
                                                     :params {:name "code"
                                                              :arguments {:command "carto read-file"
                                                                          :file "/tmp/hive-workspace/a.clj"}}}))]
          (is (false? (boolean (get-in r1 [:body :result :isError]))))
          (is (= "ok:memory:search" (get-in r1 [:body :result :content 0 :text])))
          (is (false? (boolean (get-in r2 [:body :result :isError]))))
          (is (= [["memory" {:command "search" :query "hi"}]
                  ["code" {:command "carto read-file" :file (str ws "/a.clj")}]]
                 @calls))))
      (testing "tools/call refuses denied tools, denied commands, host escape, and private fetch"
        (reset! calls [])
        (doseq [[id params]
                [[6 {:name "bash" :arguments {:command "ls"}}]
                 [7 {:name "memory" :arguments {:command "add" :content "x"}}]
                 [8 {:name "code" :arguments {:command "carto read-file" :file "/etc/passwd"}}]
                 [9 {:name "web" :arguments {:command "fetch" :url "http://127.0.0.1:7911/mcp"}}]
                 [10 {:name "memory" :arguments {:command "search" :extra_params {:command "add"}}}]]]
          (let [r (post-json url raw (json/write-str {:jsonrpc "2.0" :id id
                                                      :method "tools/call" :params params}))]
            (is (= 200 (:status r)))
            (is (true? (get-in r [:body :result :isError])) (str "id " id " must be refused"))))
        (is (= [] @calls) "no refused call ever reaches the dispatch port"))
      (finally
        (endpoint/stop! ep)
        (endpoint/stop! ep)
        (is (true? (endpoint/stopped? ep)))
        (is (thrown? ConnectException (post-json url raw "{}")))
        (.delete (java.io.File. ws))))))

(deftest bridge-dispatch-strips-untrusted-agent-id
  (let [seen (atom nil)
        d    (dispatch/->BridgeDispatch
              (assoc (bridge/make-context {:cwd "/tmp"})
                     :resolve-executor (fn [] (fn [tool args] (reset! seen [tool args]) {:success true :result "ok"}))))]
    (is (= {:text "ok" :error? false}
           (dispatch/dispatch-call d "memory" {:command "search" :query "q"
                                               :agent_id "spoof" :agent-id "spoof2"})))
    (is (= ["memory" {:command "search" :query "q"}] @seen))))

(deftest nested-extra-params-is-refused-on-the-endpoint
  (let [calls (atom [])
        ws    (str (java.nio.file.Files/createTempDirectory
                    "rt-ep-nested-" (make-array java.nio.file.attribute.FileAttribute 0)))
        ep    (endpoint/start!
               {:scope     (scope/scope :hive-tools/read-only)
                :dispatch  (recording-dispatch calls)
                :surface   sample-surface
                :guard-ctx {:workspace ws :sandbox-root "/tmp/hive-workspace"
                            :resolve   (constantly [(InetAddress/getByAddress
                                                     (byte-array [127 0 0 1]))])}
                :run-id    "ep-nested"})
        {:keys [url token]} (:descriptor ep)
        raw (token/reveal token)]
    (try
      (doseq [[id params]
              [[20 {:name "memory"
                    :arguments {:command "search"
                                :extra_params {:extra_params {:command "add"}}}}]
               [21 {:name "code"
                    :arguments {:command "carto read-file"
                                :file (str ws "/a.clj")
                                :extra_params {:extra_params {:file "/etc/passwd"}}}}]
               [22 {:name "web"
                    :arguments {:command "fetch"
                                :url "https://example.com"
                                :extra_params {:extra_params {:url "http://127.0.0.1:7911/mcp"}}}}]]]
        (let [r (post-json url raw (json/write-str {:jsonrpc "2.0" :id id
                                                    :method "tools/call" :params params}))]
          (is (= 200 (:status r)))
          (is (true? (get-in r [:body :result :isError]))
              (str "nested extra_params id " id " must be refused"))))
      (is (= [] @calls) "a nested call never reaches the dispatch port")
      (finally
        (endpoint/stop! ep)
        (.delete (java.io.File. ws))))))

(deftest-golden acp-projection-is-pinned
  "test/golden/run-tools/acp-projection.edn"
  (let [tok  (token/->Token "golden-fixed-token-value")
        desc {:url "http://127.0.0.1:41234/mcp" :token tok :name "hive"}
        proj (attach/project :acp desc)]
    (assert (m/validate acp-schema/McpServer proj) "ACP projection must validate against propolis")
    {:single              proj
     :mcp-servers-present (attach/mcp-servers desc)
     :mcp-servers-nil     (attach/mcp-servers nil)
     :http-supported      [(attach/supports-http-mcp? {:agentCapabilities {:mcpCapabilities {:http true}}})
                           (attach/supports-http-mcp? {:agentCapabilities {:mcpCapabilities {:http false}}})
                           (attach/supports-http-mcp? {:agentCapabilities {}})]}))

(deftest attachment-projection-is-open-for-extension
  (is (= :run-tools/no-attachment
         (:error (ex-data (is (thrown? clojure.lang.ExceptionInfo
                                       (attach/project ::unknown {:url "http://127.0.0.1:1/mcp"
                                                                  :token (token/mint) :name "hive"})))))))
  (defmethod attach/project ::custom [_ {:keys [url name]}]
    {:kind :custom :url url :name name})
  (try
    (is (= {:kind :custom :url "http://127.0.0.1:1/mcp" :name "hive"}
           (attach/project ::custom {:url "http://127.0.0.1:1/mcp"
                                     :token (token/mint) :name "hive"})))
    (finally
      (remove-method attach/project ::custom))))
