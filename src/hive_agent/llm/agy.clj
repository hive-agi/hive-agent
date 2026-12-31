;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-agent.llm.agy
  "Gemini through the Antigravity CLI (agy), as an LLM provider.

   One chat completion is one agy ACP turn. The messages are flattened into
   one text prompt; the CLI runs in its usual sandbox over a fresh, empty,
   read-only workspace, with no tool kind permitted and no hive tool bridge;
   the assistant text it streams back is the answer. The login is the
   operator's own: the binary, state, home and bus paths of the `:agy` entry
   in subscriptions.edn, the same one agy lings use. No credential is read
   here.

   The CLI runs its own agent loop and cannot hand OpenAI tool_calls back, so
   a request that carries :tools is refused. This provider is meant for
   one-shot text work (synthesis, summaries, classification), not for driving
   a hive-agent tool loop."
  (:require [clojure.core.async :as async]
            [clojure.string :as str]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.provider.vendors :as vendors]
            [hive-agent.runtime.rpc-driver :as rpc-driver]
            [hive-agent.runtime.worker :as worker])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def model-prefixes
  "Routing prefixes an agy model id may arrive wearing; none is part of the
   id the CLI's model option takes. The vendor table's :google prefixes plus
   the agy/antigravity spellings."
  (into (vendors/model-prefixes vendors/seed-table :google)
        ["agy/" "antigravity:" "antigravity/"]))

(def default-timeout-ms
  "Wall-clock bound on one completion when the request names none."
  300000)

(defn model-id
  "The id agy's model option takes for MODEL, every leading `model-prefixes`
   entry stripped; nil for a nil or blank MODEL (the CLI's configured model).
   A thinking-level suffix (gemini-4-neon-high) is kept: the driver splits it."
  [model]
  (when (string? model)
    (let [id (vendors/strip-prefixes model-prefixes model)]
      (when-not (str/blank? id) id))))

(defn- text-of
  "The text of one OpenAI message CONTENT: a string as is, the text parts of
   a content vector joined by newlines, else empty."
  [content]
  (cond
    (string? content) content
    (sequential? content) (->> content
                               (keep #(when (= "text" (some-> (:type %) name)) (:text %)))
                               (str/join "\n"))
    :else ""))

(def ^:private role-labels
  {"system" "System" "user" "User" "assistant" "Assistant" "tool" "Tool result"})

(defn prompt-text
  "MESSAGES (OpenAI format) as the one text prompt an agy turn takes. A lone
   user message is sent as is; otherwise every message with text becomes a
   labelled section, in order. Pure."
  [messages]
  (let [msgs (->> messages
                  (map (fn [m] {:role (or (some-> (:role m) name) "user")
                                :text (text-of (:content m))}))
                  (remove #(str/blank? (:text %))))]
    (if (and (= 1 (count msgs)) (= "user" (:role (first msgs))))
      (:text (first msgs))
      (->> msgs
           (map (fn [{:keys [role text]}]
                  (str (get role-labels role "User") ":\n" text)))
           (str/join "\n\n")))))

(defn run-paths
  "The paths one completion runs under: the operator's binary, state, home
   and bus over WORKSPACE, read-only. The operator's own workspace, its mode,
   :permit and :hive-tools are dropped. Pure."
  [paths workspace]
  (assoc (select-keys paths [:binary :state :home :bus])
         :workspace workspace
         :workspace-mode :read-only))

(defn operator-paths
  "The operator's :agy subscription paths, or a typed refusal naming where
   they belong. The subscriptions namespace is resolved at call time, so the
   router does not load every runtime namespace with this one."
  []
  (or (get-in ((requiring-resolve 'hive-agent.runtime.subscriptions/configuration) {})
              [:providers :agy])
      (throw (ex-info (str "No Antigravity subscription configured: add an :agy entry under "
                           ":providers in ~/.config/hive-agent/subscriptions.edn.")
                      {:error :agy/not-configured}))))

(defn execute-turn!
  "Run one agy turn of TASK under PATHS with MODEL (nil: the CLI's own), no
   tool kind permitted and no bridge. EMIT! receives each public assistant
   message; CANCELLED? is polled by the driver's wait loops. Returns the
   driver outcome ({:state :succeeded|:failed|:cancelled ...})."
  [{:keys [paths model task emit! cancelled?]}]
  (let [driver ((requiring-resolve 'hive-agent.runtime.agy-driver/driver)
                (rpc-driver/->NativeRuntime :agy paths) #{} nil)]
    (worker/execute! (cond-> driver model (worker/select-model model))
                     (str (random-uuid)) task emit! cancelled?)))

(defn- temp-workspace!
  []
  (str (Files/createTempDirectory "hive-agy-llm" (make-array FileAttribute 0))))

(defn- deadline-cancel
  "A CANCELLED? fn true once TIMEOUT-MS has passed or the calling thread was
   interrupted (a caller's future cancelled)."
  [timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)
        caller   (Thread/currentThread)]
    (fn [] (or (.isInterrupted caller) (> (System/currentTimeMillis) deadline)))))

(defn- refuse-tools!
  [params]
  (when (seq (:tools params))
    (throw (ex-info "The agy provider takes no tools: the Antigravity CLI runs its own agent loop."
                    {:error :agy/tools-unsupported}))))

(defn- outcome->answer
  "The OpenAI-format assistant message for a driver OUTCOME whose streamed
   text is TEXT, or a typed ex-info for a turn that did not succeed."
  [outcome text model]
  (case (:state outcome)
    :succeeded {:role "assistant" :content text :model model}
    :cancelled (throw (ex-info "Antigravity turn cancelled or timed out." {:error :agy/cancelled}))
    (let [error (or (:error outcome) :agy/turn-failed)]
      (throw (ex-info (str "Antigravity turn failed: " (or (:message outcome) (name error)))
                      {:error error})))))

(defn complete!
  "One completion of PARAMS over the provider's ports, streaming each text
   chunk to ON-TEXT as it arrives. Returns the assistant message."
  [{:keys [paths execute workspace! cleanup!]} params on-text]
  (refuse-tools! params)
  (let [model (model-id (:model params))
        dir   (workspace!)
        text  (StringBuilder.)]
    (try
      (let [outcome (execute {:paths      (run-paths (paths) dir)
                              :model      model
                              :task       (prompt-text (:messages params))
                              :emit!      (fn [{:keys [content]}]
                                            (when (string? content)
                                              (.append text ^String content)
                                              (on-text content)))
                              :cancelled? (deadline-cancel (or (:timeout-ms params) default-timeout-ms))})]
        (outcome->answer outcome (str text) (or model "agy")))
      (finally (cleanup! dir)))))

;; paths      : (fn [] operator-paths-map)                    : operator-paths
;; execute    : (fn [{:paths :model :task :emit! :cancelled?}] outcome) : execute-turn!
;; workspace! : (fn [] absolute-dir)                          : a fresh temp dir
;; cleanup!   : (fn [dir])                                    : deletes it
(defrecord AgyProvider [paths execute workspace! cleanup!]
  proto/ILLMProvider
  (chat-completion [this params]
    (complete! this params (fn [_])))
  (chat-completion-stream [this params]
    (let [ch (async/chan 64)]
      (async/thread
        (try
          (complete! this params #(async/>!! ch {:role "assistant" :content %}))
          (async/>!! ch {:role "assistant" :finish_reason "stop"})
          (catch Throwable e
            (async/>!! ch {:role "assistant" :finish_reason "error" :error (ex-message e)}))
          (finally (async/close! ch))))
      ch)))

(defn make-provider
  "The agy provider over the operator's subscription paths and the real CLI.
   OVERRIDES replaces any port by key (see AgyProvider). The defaults are
   vars, so they resolve at call time."
  ([] (make-provider {}))
  ([overrides]
   (map->AgyProvider
     (merge {:paths      #'operator-paths
             :execute    #'execute-turn!
             :workspace! temp-workspace!
             :cleanup!   (fn [dir] (.delete (File. ^String dir)))}
            overrides))))
