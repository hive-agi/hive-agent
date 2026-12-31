(ns hive-agent.runtime.claude
  "Claude native subscription transport. Launch paths are operator-owned."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.runtime.event-stream :as stream]
            [hive-agent.runtime.process :as process]
            [hive-dsl.result :as result]))

(defn session-id? [value]
  (and (string? value)
       (boolean (re-matches
                  #"[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}"
                  value))))

(defn supported-model?
  "Only Claude CLI model families may be selected; the CLI resolves availability."
  [model]
  (and (string? model)
       (or (#{"opus" "sonnet" "haiku" "fable"} model)
           (some (fn [prefix]
                   (and (.startsWith model prefix)
                        (< (count prefix) (count model))
                        (every? #(or (Character/isLetterOrDigit ^char %)
                                     (= % \-)) model)))
                 ["claude-opus-" "claude-sonnet-" "claude-haiku-" "claude-fable-"]))))

(defn launch-plan
  [{:keys [binary profile workspace home claude-home session-id resume? model]}]
  (doseq [path [binary profile workspace home claude-home]]
    (when-not (and (string? path) (.isAbsolute (io/file path)))
      (throw (ex-info "Absolute launch paths required." {:error :runtime/invalid-path}))))
  (when-not (session-id? session-id)
    (throw (ex-info "Owned session UUID required." {:error :claude/invalid-session})))
  (when (and model (not (supported-model? model)))
    (throw (ex-info "Unsupported Claude model." {:error :claude/unsupported-model :model model})))
  {:argv (into ["/usr/bin/bwrap"
               "--ro-bind" "/" "/"
               "--tmpfs" "/home" "--tmpfs" "/root" "--tmpfs" "/tmp"
               "--dir" home
               "--bind" profile "/tmp/hive-runtime"
               "--ro-bind" binary "/tmp/hive-runtime/claude"
               ;; Native auth refresh and history remain owned by Claude.
               "--bind" claude-home claude-home
               "--ro-bind" workspace "/tmp/hive-workspace"
               "--proc" "/proc" "--dev" "/dev"
               "--unshare-pid" "--unshare-ipc" "--unshare-uts"
               "--die-with-parent" "--new-session"
               "--setenv" "CLAUDE_CONFIG_DIR" claude-home
               "--chdir" "/tmp/hive-workspace"
               "/tmp/hive-runtime/claude" "--print"
               "--input-format" "stream-json" "--output-format" "stream-json" "--verbose"
               "--safe-mode" "--restricted"
               "--tools" "Read" "--permission-mode" "dontAsk" "--permission-prompts" "none"
               "--strict-mcp-config" "--mcp-config" "{\"mcpServers\":{}}"
               "--disable-slash-commands" "--no-chrome"]
              (concat (when model ["--model" model])
                      [(if resume? "--resume" "--session-id") session-id]))
   :environment-keys ["HOME" "PATH" "LANG" "LC_ALL"]})

(defn start!
  ([paths callbacks] (start! (process/->JdkProcessLauncher) paths callbacks))
  ([launcher paths callbacks]
   (process/connect-owned! launcher (launch-plan paths) callbacks stream/connect-process!)))

(defn prompt! [client session-id task]
  (if-not (and (session-id? session-id) (string? task) (<= 1 (count task) 65536))
    (result/err :claude/invalid-prompt)
    (stream/send-message!
      client {:type "user" :session_id session-id :parent_tool_use_id nil
              :message {:role "user" :content task}})))

(defn public-update
  "Only owned top-level assistant text and explicit result outcomes.
   The caller serializes turns; an assistant message alone is not completion."
  [session-id event]
  (when (and (session-id? session-id) (= session-id (:session_id event))
             (nil? (:parent_tool_use_id event)))
    (case (:type event)
      "assistant"
      (let [text (->> (get-in event [:message :content])
                      (keep #(when (and (= "text" (:type %)) (string? (:text %)))
                               (:text %)))
                      (str/join ""))]
        (when (and (nil? (:error event)) (seq text)) {:role :assistant :content text}))
      "result"
      (when (boolean? (:is_error event))
        {:terminal true :status (if (:is_error event) "failed" "completed")})
      nil)))
