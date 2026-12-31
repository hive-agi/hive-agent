(ns hive-agent.runtime.codex
  "Codex app-server operations over the shared native-runtime ports."
  (:require [clojure.java.io :as io]
            [hive-agent.runtime.process :as process]
            [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.workspace :as ws]
            [hive-dsl.result :as result]))

(defn launch-plan [{:keys [binary profile workspace home codex-home] :as paths}]
  (doseq [path [binary profile workspace home codex-home]]
    (when-not (and (string? path) (.isAbsolute (io/file path)))
      (throw (ex-info "Absolute launch paths required." {:error :runtime/invalid-path}))))
  {:argv ["/usr/bin/bwrap"
          "--ro-bind" "/" "/"
          "--tmpfs" "/home" "--tmpfs" "/root" "--tmpfs" "/tmp"
          "--dir" home
          "--bind" profile "/tmp/hive-runtime"
          "--ro-bind" binary "/tmp/hive-runtime/codex"
          ;; Directory binding preserves native atomic auth refresh.
          "--bind" codex-home codex-home
          "--ro-bind" (str profile "/config.toml") (str codex-home "/config.toml")
          (ws/bind-flag (ws/mode paths)) workspace "/tmp/hive-workspace"
          "--proc" "/proc" "--dev" "/dev"
          "--unshare-pid" "--unshare-ipc" "--unshare-uts"
          "--die-with-parent" "--new-session"
          "--setenv" "CODEX_HOME" codex-home
          "--chdir" "/tmp/hive-workspace"
          "/tmp/hive-runtime/codex" "app-server" "--stdio"]
   :environment-keys ["HOME" "PATH" "LANG" "LC_ALL"]})

(defn start!
  ([paths callbacks] (start! (process/->JdkProcessLauncher) paths callbacks))
  ([launcher paths callbacks]
   (process/connect-owned! launcher (launch-plan paths) callbacks)))

(defn initialize! [client]
  (rpc/send-request! client "initialize"
                     {:clientInfo {:name "hive_claw" :title "Hive Claw" :version "0.1"}}))

(defn initialized! [client]
  (rpc/notify! client "initialized" {}))

(defn account! [client]
  (rpc/send-request! client "account/read" {:refreshToken false}))

(defn subscription-account?
  "Validate auth mode without exposing account identity or token values."
  [account-response]
  (= "chatgpt" (get-in account-response [:ok :account :type])))

(defn sandbox-name
  "The app-server sandbox a workspace mode asks for."
  [mode]
  (if (ws/writable? mode) "workspace-write" "read-only"))

(defn sandbox-policy
  "The per-turn sandbox policy for a mode. Network stays off in both."
  [mode]
  {:type (if (ws/writable? mode) "workspaceWrite" "readOnly") :networkAccess false})

(defn new-thread!
  ([client workspace] (new-thread! client workspace ws/default-mode))
  ([client workspace mode] (new-thread! client workspace mode nil))
  ([client workspace mode model]
   (if-not (and (string? workspace) (.startsWith workspace "/")
                (<= (count workspace) 4096))
     (result/err :codex/invalid-workspace)
     (rpc/send-request! client "thread/start"
                        (cond-> {:cwd workspace :modelProvider "openai"
                                 :approvalPolicy "never" :sandbox (sandbox-name mode)
                                 :ephemeral false}
                          model (assoc :model model))))))

(defn identifier? [value]
  (and (string? value)
       (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9:_.-]{0,255}" value))))

(defn prompt!
  ([client thread-id task] (prompt! client thread-id task ws/default-mode))
  ([client thread-id task mode]
   (if-not (and (identifier? thread-id) (string? task) (<= 1 (count task) 65536))
     (result/err :codex/invalid-prompt)
     ;; turn/start only acknowledges creation; turn/completed certifies its outcome.
     (rpc/send-request! client "turn/start"
                        {:threadId thread-id
                         :input [{:type "text" :text task}]
                         :approvalPolicy "never"
                         :sandboxPolicy (sandbox-policy mode)}))))

(defn interrupt! [client thread-id turn-id]
  (if (and (identifier? thread-id) (identifier? turn-id))
    (rpc/send-request! client "turn/interrupt" {:threadId thread-id :turnId turn-id})
    (result/err :codex/invalid-turn)))

(defn read-thread! [client thread-id]
  (if (identifier? thread-id)
    (rpc/send-request! client "thread/read" {:threadId thread-id :includeTurns true})
    (result/err :codex/invalid-thread)))

(defn resume-thread!
  ([client thread-id workspace] (resume-thread! client thread-id workspace ws/default-mode))
  ([client thread-id workspace mode] (resume-thread! client thread-id workspace mode nil))
  ([client thread-id workspace mode model]
   (if-not (and (identifier? thread-id) (string? workspace)
                (.startsWith workspace "/") (<= (count workspace) 4096))
     (result/err :codex/invalid-thread)
     (rpc/send-request! client "thread/resume"
                        (cond-> {:threadId thread-id :cwd workspace :modelProvider "openai"
                                 :approvalPolicy "never" :sandbox (sandbox-name mode)}
                          model (assoc :model model))))))

(defn public-update
  "Only owned assistant text/completion. Never expose reasoning or raw errors."
  [thread-id turn-id {:keys [method params]}]
  (when (= thread-id (:threadId params))
    (cond
      (and (= method "item/agentMessage/delta") (= turn-id (:turnId params))
           (string? (:delta params)))
      {:role :assistant :content (:delta params)}

      (and (= method "turn/completed") (= turn-id (get-in params [:turn :id])))
      (let [status (get-in params [:turn :status])]
        (when (#{"completed" "interrupted" "failed"} status)
          {:terminal true :status status}))

      :else nil)))

(def tool-item-types
  "Thread item types that are a tool step taken by the agent."
  #{"commandExecution" "fileChange" "mcpToolCall" "dynamicToolCall" "webSearch" "imageView"})

(defn tool-step?
  "True for the notification that the owned turn started a tool item."
  [thread-id turn-id {:keys [method params]}]
  (boolean
    (and (= method "item/started")
         (= thread-id (:threadId params))
         (= turn-id (:turnId params))
         (contains? tool-item-types (get-in params [:item :type])))))
