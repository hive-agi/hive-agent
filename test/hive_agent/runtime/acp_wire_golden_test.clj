(ns hive-agent.runtime.acp-wire-golden-test
  "Golden: every JSON-RPC frame the ACP client writes and every inbound frame
   it accepts, read off a real StdioRpc over a piped process. A change of
   method string, envelope member, error code or reply shape fails here."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [hive-agent.runtime.acp :as acp]
            [hive-agent.runtime.fs-bridge :as fs-bridge]
            [hive-agent.runtime.rpc :as rpc]
            [hive-test.golden :refer [deftest-golden]])
  (:import [java.io BufferedReader ByteArrayInputStream InputStreamReader
            OutputStreamWriter PipedInputStream PipedOutputStream]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- fixture
  "A StdioRpc over a fake process. :read answers the next frame the client
   wrote, :reply writes one frame to the client."
  [opts]
  (let [stdout (PipedInputStream. 65536)
        server-out (OutputStreamWriter. (PipedOutputStream. stdout))
        server-in (PipedInputStream. 65536)
        stdin (PipedOutputStream. server-in)
        process (proxy [Process] []
                  (getInputStream [] stdout)
                  (getOutputStream [] stdin)
                  (getErrorStream [] (ByteArrayInputStream. (byte-array 0)))
                  (waitFor [] 0)
                  (exitValue [] 0)
                  (destroy [] (try (.close server-out) (catch Exception _))))
        client (rpc/connect-process! process opts)
        reader (BufferedReader. (InputStreamReader. server-in))]
    {:client client
     :read #(json/read-str (.readLine reader) :key-fn keyword)
     :reply (fn [value] (.write server-out (str (json/write-str value) "\n")) (.flush server-out))
     :close #(do (rpc/close! client) (.close reader) (.close stdout) (.close stdin))}))

(defn- with-fixture [opts f]
  (let [{:keys [close] :as fx} (fixture opts)]
    (try (f fx) (finally (close)))))

(defn- outbound-frames
  "Every client -> agent frame, in order, for one session lifecycle."
  []
  (with-fixture {}
    (fn [{:keys [client read]}]
      (let [sent (fn [call] {:returned call :frame (read)})]
        [(sent (acp/initialize! client))
         (sent (acp/initialize! client :read-only))
         (sent (acp/initialize! client :read-write))
         (sent (acp/authenticate! client))
         (sent (acp/new-session! client "/workspace"))
         (sent (acp/restore-session! client {:agentCapabilities {:loadSession true}} "owned" "/workspace"))
         (sent (acp/restore-session! client {:agentCapabilities {:sessionCapabilities {:resume {}}}}
                                     "owned" "/workspace"))
         (sent (acp/set-model! client "owned" "kimi-k3"))
         (sent (acp/prompt! client "owned" "Hello"))
         (sent (acp/cancel! client "owned"))
         (sent (acp/close-session! client "owned"))]))))

(defn- refused-without-a-frame
  "Inputs the client refuses before anything reaches the wire."
  []
  (with-fixture {}
    (fn [{:keys [client]}]
      {:new-session (acp/new-session! client "relative")
       :restore-unsupported (acp/restore-session! client {:agentCapabilities {}} "owned" "/workspace")
       :restore-invalid (acp/restore-session! client {:agentCapabilities {:loadSession true}} "../x" "/workspace")
       :set-model (acp/set-model! client "owned" "")
       :prompt (acp/prompt! client "owned" "")
       :cancel (acp/cancel! client "../x")
       :close (acp/close-session! client nil)})))

(defn- client-request-handler
  "The reverse-request handler a driver installs (kimi-driver/client-request's shape)."
  [mode workspace]
  (fn [request]
    (let [reply (or (acp/client-reply (acp/client mode workspace) request)
                    (throw (ex-info "Unsupported client request." {})))]
      (if (contains? reply :error) reply {:result reply}))))

(def ^:private reverse-requests
  [{:method "session/request_permission"
    :params {:sessionId "owned" :options [{:optionId "deny" :kind "reject_once"}
                                          {:optionId "allow" :kind "allow_once"}]}}
   {:method "session/request_permission"
    :params {:sessionId "owned" :options [{:optionId "deny" :kind "reject_once"}]}}
   {:method "fs/read_text_file" :params {:sessionId "owned" :path "/tmp/hive-workspace/a.txt"}}
   {:method "fs/readTextFile" :params {:sessionId "owned" :path "a.txt"}}
   {:method "fs/read_text_file" :params {:sessionId "owned" :path "/tmp/hive-workspace/missing.txt"}}
   {:method "fs/read_text_file" :params {:sessionId "owned" :path "/etc/passwd"}}
   {:method "fs/write_text_file" :params {:sessionId "owned" :path "/tmp/hive-workspace/b.txt" :content "B"}}
   {:method "fs/writeTextFile" :params {:sessionId "owned" :path "c.txt" :content "C"}}
   {:method "fs/write_text_file" :params {:sessionId "owned" :path "../escape.txt" :content "X"}}
   {:method "fs/write_text_file" :params {:sessionId "owned" :path "d.txt"}}
   {:method "terminal/create" :params {:sessionId "owned" :command "ls"}}
   {:method "elicitation/create" :params {:sessionId "owned"}}])

(defn- replies-to-reverse-requests
  "Agent -> client requests, and the reply frame the client writes for each."
  [opts]
  (with-fixture opts
    (fn [{:keys [read reply]}]
      (vec (map-indexed (fn [i request]
                          (reply (assoc request :jsonrpc "2.0" :id (+ 100 i)))
                          [(:method request) (read)])
                        reverse-requests)))))

(defn- reverse-replies []
  (let [dir (.toFile (Files/createTempDirectory "acp-wire" (make-array FileAttribute 0)))
        ws (.getPath dir)]
    (spit (io/file dir "a.txt") "A")
    {:deny-default (replies-to-reverse-requests {})
     :read-only (replies-to-reverse-requests {:on-request (client-request-handler :read-only nil)})
     :read-write (replies-to-reverse-requests {:on-request (client-request-handler :read-write ws)})
     :written {"b.txt" (slurp (io/file dir "b.txt")) "c.txt" (slurp (io/file dir "c.txt"))}}))

(defn- inbound-responses
  "Agent -> client responses and what await-response makes of each."
  []
  (with-fixture {}
    (fn [{:keys [client read reply]}]
      (vec (for [response [{:result {:stopReason "end_turn"}}
                           {:result {:stopReason "cancelled"}}
                           {:error {:code -32000 :message "Authentication required" :data {:token "t"}}}
                           {:error {:code "x" :message "m"}}
                           {}]]
             (let [id (:ok (rpc/send-request! client "session/prompt" {:sessionId "owned"}))]
               (read)
               (reply (merge {:jsonrpc "2.0" :id id} response))
               [response (rpc/await-response client id 2000)]))))))

(defn- inbound-notifications
  "session/update notifications and what the client reads from each."
  []
  (let [kinds (sort (keys acp/update-roles))
        note (fn [kind extra] {:method "session/update"
                               :params {:sessionId "owned"
                                        :update (merge {:sessionUpdate kind} extra)}})
        text {:content {:type "text" :text "T"}}
        read-it (fn [n] {:public (acp/public-update "owned" n)
                         :tool-step? (acp/tool-call-start? "owned" n)})]
    {:kinds kinds
     :roles (into (sorted-map) acp/update-roles)
     :per-kind (into (sorted-map)
                     (for [kind (conj (vec kinds) "future_kind_update")]
                       [kind (read-it (note kind (merge text {:toolCallId "t1" :title "read"})))]))
     :with-meta (read-it (assoc-in (note "agent_message_chunk" text) [:params :_meta] {"k" "v"}))
     :message-id (read-it (note "agent_message_chunk" (assoc text :messageId "m1")))
     :foreign (read-it (assoc-in (note "agent_message_chunk" text) [:params :sessionId] "other"))
     :wrong-method (read-it (assoc (note "agent_message_chunk" text) :method "session/updates"))
     :bare-kind (read-it (note "tool_call" {}))
     :image (read-it (note "agent_message_chunk" {:content {:type "image" :data "AA==" :mimeType "image/png"}}))}))

(defn- stop-table []
  (into (sorted-map)
        (for [r ["end_turn" "max_tokens" "max_turn_requests" "refusal" "cancelled" "paused" nil]]
          [(pr-str r) (acp/prompt-run-state (if r {:stopReason r} {}))])))

(defn- wire []
  {:outbound (outbound-frames)
   :refused (refused-without-a-frame)
   :capabilities {:read-only (acp/client-capabilities :read-only)
                  :read-write (acp/client-capabilities :read-write)}
   :reverse (reverse-replies)
   :deny-request (into (sorted-map)
                       (for [m ["session/request_permission" "fs/read_text_file" "terminal/create"]]
                         [m (rpc/deny-request {:method m})]))
   :fs-methods {:read (vec (sort fs-bridge/read-methods)) :write (vec (sort fs-bridge/write-methods))}
   :responses (inbound-responses)
   :notifications (inbound-notifications)
   :stop-table (stop-table)})

(deftest-golden acp-client-wire-is-pinned
  "test/golden/runtime/acp-client-wire.edn"
  (wire))
