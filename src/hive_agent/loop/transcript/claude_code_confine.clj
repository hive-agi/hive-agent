;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.claude-code-confine
  "What a Claude Code session ingest may read, and who may ask for it.

   File. The canonical path of the file (symlinks resolved) must lie in a
   direct sub-directory of the canonical Claude Code projects directory
   (<CLAUDE_CONFIG_DIR, else ~/.claude>/projects), and its name must be
   `<session-id>.jsonl` for a UUID-shaped session id. A subagent file, a
   file anywhere else, or a symlink whose target fails either rule is
   refused.

   Lines. Every line that names a session must name this one, and every
   conversation line must name it.

   Project. The cwd the file records is believed only when the sub-directory
   the file sits in is the one Claude Code derives from that cwd: every
   character outside [A-Za-z0-9] replaced by `-` (`project-slug`).

   Caller. A ling's call is refused; a coordinator may ingest only its own
   session: its caller id must be `coordinator:<first 8 hex of the session
   id>`, the id the ingest files the session under.

   Every refusal is data: a reason keyword and the facts, never line content."
  (:require [clojure.string :as str]
            [clojure.java.io :as io])
  (:import [java.nio.file LinkOption Path]))

(def session-id-re
  "The shape of a Claude Code session id."
  #"[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}")

(defn claude-config-dir
  "CLAUDE_CONFIG_DIR when set (ENV-FN reads it), else <HOME>/.claude."
  [env-fn home]
  (let [v (some-> (env-fn "CLAUDE_CONFIG_DIR") str str/trim)]
    (if (str/blank? v) (str home "/.claude") v)))

(defn default-projects-root
  "The Claude Code projects directory of this JVM's user."
  []
  (str (claude-config-dir #(System/getenv %) (System/getProperty "user.home")) "/projects"))

(defn project-slug
  "The projects sub-directory name Claude Code derives from CWD."
  [cwd]
  (str/replace (str cwd) #"[^A-Za-z0-9]" "-"))

(defn- real-path
  "The canonical Path of P (symlinks resolved), nil when it does not exist."
  ^Path [p]
  (try (.toRealPath (.toPath (io/file (str p))) (make-array LinkOption 0))
       (catch Exception _ nil)))

(defn- refuse [reason facts] {:error reason :details facts})

(defn check-file
  "{:ok {:file canonical-path :dir-name name}} when PATH is the session file
   of SESSION-ID under PROJECTS-ROOT, else {:error reason :details facts}."
  [projects-root session-id path]
  (let [sid  (str session-id)
        root (real-path projects-root)
        f    (real-path path)]
    (cond
      (not (re-matches session-id-re sid))
      (refuse :ingest/bad-session-id {:session-id sid})

      (nil? root)
      (refuse :ingest/no-projects-root {:projects-root (str projects-root)})

      (or (nil? f) (not (.isFile (.toFile f))))
      (refuse :ingest/no-such-file {:transcript-path (str path)})

      (not (.startsWith f root))
      (refuse :ingest/outside-projects-dir {:transcript-path (str path)})

      (not= root (some-> f .getParent .getParent))
      (refuse :ingest/not-a-session-file {:transcript-path (str path)})

      (not= (str sid ".jsonl") (str (.getFileName f)))
      (refuse :ingest/name-mismatch {:session-id sid :file-name (str (.getFileName f))})

      :else
      {:ok {:file (str f) :dir-name (str (.getFileName (.getParent f)))}})))

(defn check-lines
  "nil when every line naming a session names SESSION-ID and every line for
   which CONVERSATION? is true names it; else a refusal counting the rest."
  [session-id lines conversation?]
  (let [bad (count (filter (fn [l]
                             (let [s (:sessionId l)]
                               (if (some? s)
                                 (not= (str session-id) (str s))
                                 (boolean (conversation? l)))))
                           lines))]
    (when (pos? bad)
      (refuse :ingest/foreign-session-line {:session-id (str session-id) :lines bad}))))

(defn check-project
  "nil when CWD is what DIR-NAME was derived from, else a refusal."
  [dir-name cwd]
  (cond
    (str/blank? (str cwd))
    (refuse :ingest/no-cwd {})

    (not= dir-name (project-slug cwd))
    (refuse :ingest/cwd-not-the-files-project {:dir-name dir-name :cwd-slug (project-slug cwd)})))

(defn caller-refusal
  "nil when the caller may ingest the session filed as SESSION-AGENT-ID.
   CALLER: {:ling? bool :caller-id string-or-nil}."
  [{:keys [ling? caller-id]} session-agent-id]
  (let [cid (some-> caller-id str str/trim)]
    (cond
      ling?                                     (refuse :ingest/ling-caller {})
      (str/blank? cid)                          (refuse :ingest/no-caller {})
      (not (str/starts-with? cid "coordinator:")) (refuse :ingest/not-a-coordinator {:caller-id cid})
      (not= cid session-agent-id)               (refuse :ingest/not-own-session
                                                        {:caller-id cid :session-agent-id session-agent-id}))))
