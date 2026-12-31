;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.transcript.claude-code-ingest
  "Ingest of Claude Code coordinator sessions (JSONL) into the transcript
   store, so a coordinator's exchanges are queryable like a ling's.

   Mapping (pure, `map-lines`):
     agent id   coordinator:<first 8 hex of the sessionId>
     :assistant one entry per message.id: its text blocks joined, its
                tool_use blocks as :tool-calls (arguments redacted by
                normalize-entry). Thinking blocks are never read.
     :tool      one entry per tool_result block: call id, tool name (from
                the call it answers), ok? = not is_error, the result text.
     :user      a prompt (string content, or the text blocks of an array).
     turn       ordinal of the assistant message.id; user and tool rows
                carry the turn of the latest assistant message.
     skipped    every other line type (attachment, api-request*,
                data-flow-records, setting and latch lines, file-history,
                system, ...), sidechain lines and meta prompts.

   Cursor: the uuid of the last line ingested per session, with the turn
   counter and the calls still unanswered, so a resumed ingest continues
   the ordinal and names a tool whose call came before the boundary.

   Privacy, enforced here:
     - off unless the project is opted in (config
       [:services :agent :transcript :claude-code-ingest-projects]);
     - a project in a cloak enclave (sealed or made private) is refused by
       the store decorator this namespace registers, through the existing
       decorator seam (`decorators`), before any store is handed out;
     - tool arguments pass `entry/redact-arguments` (normalize-entry);
     - results of secret-bearing tools are dropped (`secret-tool-rules`);
     - thinking is dropped; content is capped by normalize-entry like every
       other entry.

   The JVM is the only writer: `ingest!` runs in the process that owns the
   store registry, reached through the `transcript ingest` command."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-agent.loop.transcript.claude-code-confine :as confine]
            [hive-agent.loop.transcript.decorators :as decorators]
            [hive-agent.loop.transcript.store :as tstore]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Vocabulary
;; =============================================================================

(def conversation-types
  "Line types that carry the conversation. Every other type is skipped."
  #{"user" "assistant"})

(def Cursor
  "Where the ingest of one session has got to."
  [:map {:closed false}
   [:last-uuid {:optional true} [:maybe :string]]
   [:turn {:optional true} [:maybe :int]]
   [:last-message-id {:optional true} [:maybe :string]]
   [:calls {:optional true} [:maybe [:map-of :string :map]]]])

(def IngestEntry
  "One mapped entry, the loose message shape `tstore/normalize-entry` reads."
  [:map {:closed false}
   [:role [:enum :user :assistant :tool]]
   [:content :string]
   [:turn :int]
   [:timestamp [:maybe :int]]])

(defn session-agent-id
  "coordinator:<first 8 hex of SESSION-ID>, or nil when it has fewer than 8
   hex digits."
  [session-id]
  (let [hex (str/lower-case (str/replace (str session-id) #"[^0-9a-fA-F]" ""))]
    (when (>= (count hex) 8)
      (str "coordinator:" (subs hex 0 8)))))

(defn parse-line
  "One JSONL line as a keyword-keyed map, nil when blank or unreadable."
  [s]
  (when-not (str/blank? s)
    (try (let [v (json/read-str s :key-fn keyword)] (when (map? v) v))
         (catch Exception _ nil))))

(defn- line-ts
  "The line's ISO timestamp as epoch ms, nil when absent or unreadable."
  [line]
  (try (.toEpochMilli (java.time.Instant/parse (str (:timestamp line))))
       (catch Exception _ nil)))

(defn ingestible?
  "True for a main-thread conversation line carrying a message."
  [line]
  (and (contains? conversation-types (:type line))
       (not (true? (:isSidechain line)))
       (map? (:message line))))

;; =============================================================================
;; Secret-bearing tools: their RESULTS are dropped
;; =============================================================================

(def dropped-result-marker
  "Content a dropped tool result is recorded with."
  "<result dropped: secret-bearing tool>")

(def secret-tool-rules
  "Data, not branches. A rule matches a tool call when its :tool regex finds
   the tool name and, if present, its :input regex finds the call's
   arguments JSON. A matched call's RESULT is never stored."
  [{:rule :pass-store    :tool #"(?i)^(bash|shell|exec)" :input #"(?:^|[\s;&|\"'(])pass(?:\s+show)?\s"}
   {:rule :env-dump      :tool #"(?i)^(bash|shell|exec)" :input #"(?:^|[\s;&|\"'(])(printenv|env)(?:\s|\"|$)|\bset\s*(?:\||\"|$)|/proc/[^\s]*/environ"}
   {:rule :secret-file   :tool #"(?i)read|bash|shell|fs" :input #"(?i)\.credentials\.json|\.netrc|id_(?:rsa|ed25519)|\.password-store|\.env(?:\"|\s|$)"}
   {:rule :cloak         :tool #"(?i)cloak"}
   {:rule :auth          :tool #"(?i)(^|__)auth$"}
   {:rule :pass-tool     :tool #"(?i)(^|__)pass$"}])

(defn secret-call?
  "The rule id that marks call {:name :input} secret-bearing, or nil."
  [{:keys [name input]}]
  (let [args (if (string? input) input (json/write-str (or input {})))]
    (some (fn [{:keys [rule tool] :as r}]
            (when (and (re-find tool (str name))
                       (or (nil? (:input r)) (re-find (:input r) args)))
              rule))
          secret-tool-rules)))

;; =============================================================================
;; Blocks
;; =============================================================================

(defn- blocks
  "A message's content as a vector of blocks; a string is one text block."
  [content]
  (cond (string? content)     [{:type "text" :text content}]
        (sequential? content) (vec (filter map? content))
        :else                 []))

(defn- text-of
  "The text blocks of BS joined by a blank line. Thinking is never read."
  [bs]
  (->> bs
       (filter #(= "text" (:type %)))
       (keep :text)
       (remove str/blank?)
       (str/join "\n\n")))

(defn- result-text
  "A tool_result's content as text."
  [content]
  (cond (string? content)     content
        (sequential? content) (text-of (blocks content))
        (nil? content)        ""
        :else                 (str content)))

(defn- tool-use->call
  "A tool_use block as a normalize-entry tool call; the arguments are the
   input as JSON (redacted downstream)."
  [{:keys [id name input]}]
  {:id (str id) :name (str name) :arguments (json/write-str (or input {}))})

;; =============================================================================
;; The fold
;; =============================================================================

(defn- flush-assistant
  "Emit the pending assistant message (one entry per message.id) and move
   the boundary to its last line."
  [{:keys [pending] :as st}]
  (if-not pending
    st
    (let [{:keys [texts calls ts uuid]} pending
          text (str/join "\n\n" (remove str/blank? texts))]
      (cond-> (assoc st :pending nil :last-uuid uuid)
        (or (seq calls) (not (str/blank? text)))
        (update :entries conj {:role       :assistant
                               :content    text
                               :tool_calls (vec calls)
                               :turn       (:turn st)
                               :timestamp  ts})))))

(defn- on-assistant
  [st line]
  (let [msg   (:message line)
        mid   (some-> (:id msg) str)
        bs    (blocks (:content msg))
        uses  (filter #(= "tool_use" (:type %)) bs)
        same? (and mid (= mid (get-in st [:pending :id])))
        st    (if same? st (flush-assistant st))
        ;; A new message.id is a new turn, unless the boundary fell inside
        ;; it (the cursor names it): then this continues that turn.
        st    (if (or same? (and mid (= mid (:last-message-id st))))
                st
                (update st :turn inc))]
    (-> st
        (assoc :last-message-id mid)
        (update :calls into (map (fn [u] [(str (:id u)) {:name (str (:name u)) :input (:input u)}])) uses)
        (update :pending (fn [p]
                           (-> (or p {:id mid :texts [] :calls []})
                               (update :texts conj (text-of bs))
                               (update :calls into (map tool-use->call) uses)
                               (assoc :ts (or (:ts p) (line-ts line)) :uuid (:uuid line))))))))

(defn- tool-entry
  [st block ts]
  (let [id   (str (:tool_use_id block))
        call (get-in st [:calls id])
        nm   (or (:name call) "unknown")
        rule (when call (secret-call? call))]
    {:role         :tool
     :content      (if rule dropped-result-marker (result-text (:content block)))
     :tool-call-id id
     :tool-name    nm
     :ok?          (not (true? (:is_error block)))
     :turn         (:turn st)
     :timestamp    ts}))

(defn- on-user
  [st line]
  (let [st   (flush-assistant st)
        ts   (line-ts line)
        bs   (blocks (get-in line [:message :content]))
        res  (filter #(= "tool_result" (:type %)) bs)
        text (text-of bs)]
    (cond-> (assoc st :last-uuid (:uuid line))
      (and (not (str/blank? text)) (not (true? (:isMeta line))))
      (update :entries conj {:role :user :content text :turn (:turn st) :timestamp ts})

      (seq res)
      (update :entries into (map #(tool-entry st % ts)) res)

      (seq res)
      (update :calls #(apply dissoc % (map (comp str :tool_use_id) res))))))

(defn- after-boundary
  "LINES after the one whose uuid is LAST-UUID. nil LAST-UUID: all of them.
   A boundary that is not in LINES answers nil (nothing is ingested twice)."
  [lines last-uuid]
  (if (nil? last-uuid)
    lines
    (let [tail (drop-while #(not= last-uuid (:uuid %)) lines)]
      (when (seq tail) (rest tail)))))

(defn map-lines
  "Map parsed Claude Code JSONL LINES (in file order) past CURSOR into
   transcript entries. Pure.

   Returns {:entries [IngestEntry ...] :cursor Cursor :skipped n
            :boundary-found? bool}."
  ([lines] (map-lines lines nil))
  ([lines cursor]
   (let [lines (vec lines)
         tail  (after-boundary lines (:last-uuid cursor))
         st0   {:turn            (long (or (:turn cursor) 0))
                :last-message-id (:last-message-id cursor)
                :calls           (or (:calls cursor) {})
                :last-uuid       (:last-uuid cursor)
                :entries         []
                :pending         nil
                :skipped         0}
         st    (flush-assistant
                (reduce (fn [st line]
                          (cond
                            (not (ingestible? line))         (update st :skipped inc)
                            (= "assistant" (:type line))     (on-assistant st line)
                            :else                            (on-user st line)))
                        st0 tail))]
     {:entries         (:entries st)
      :cursor          (select-keys st [:last-uuid :turn :last-message-id :calls])
      :skipped         (:skipped st)
      :boundary-found? (or (nil? (:last-uuid cursor)) (some? tail))})))

(m/=> map-lines [:function
                 [:=> [:cat [:sequential :map]] :map]
                 [:=> [:cat [:sequential :map] [:maybe Cursor]] :map]])

;; =============================================================================
;; Project: id, opt-in, enclave
;; =============================================================================

(def project-file ".hive-project.edn")

(defn- read-project-file [^java.io.File dir]
  (let [f (io/file dir project-file)]
    (when (.isFile f)
      (try (let [v (edn/read-string (slurp f))] (when (map? v) v))
           (catch Exception _ nil)))))

(defn project-of-dir
  "{:project-id :enclave :dir} for directory DIR: the :project-id of the
   nearest .hive-project.edn walking up, and the first :seal/enclave any of
   them declares (an enclave on an ancestor covers its descendants, as
   cloak reads it). nil when no project file is found."
  [dir]
  (when-not (str/blank? (str dir))
    (loop [d (.getAbsoluteFile (io/file dir)) found nil]
      (if (nil? d)
        found
        (let [cfg   (read-project-file d)
              found (cond-> found
                      (and cfg (nil? found) (:project-id cfg))
                      (assoc :project-id (str (:project-id cfg)) :dir (str d))
                      (and cfg (:seal/enclave cfg) (nil? (:enclave found)))
                      (assoc :enclave (str (:seal/enclave cfg))))]
          (recur (.getParentFile d) found))))))

(defonce ^:private project-dirs (atom {}))

(defn- cloak-enclave
  "The enclave hive-cloak's host port names for PROJECT-ID, nil when the
   addon is absent or names none."
  [project-id]
  (try (when-let [f (requiring-resolve 'hive-cloak.enclave-host/host-project-enclave)]
         (f project-id))
       (catch Throwable _ nil)))

(defn project-enclave
  "The enclave sealing PROJECT-ID, from the project file seen at ingest and
   from hive-cloak when it is mounted; nil when the project is not sealed."
  [project-id]
  (or (some-> (get @project-dirs project-id) project-of-dir :enclave)
      (cloak-enclave project-id)))

(defn opted-in-projects
  "Project ids opted in to coordinator ingest (config)."
  []
  ((requiring-resolve 'hive-agent.config/resolve-claude-code-ingest-projects)))

(defn privacy-refusal
  "Why a coordinator transcript for PROJECT-ID must not be stored, or nil.
   OPTED-IN is the set of project ids opted in; ENCLAVE-FN answers a
   project's enclave. Pure over its arguments."
  [project-id opted-in enclave-fn]
  (cond
    (str/blank? (str project-id))               :ingest/no-project
    (not (contains? (set opted-in) project-id)) :ingest/not-opted-in
    (some? (enclave-fn project-id))             :ingest/sealed-project))

;; =============================================================================
;; The store decorator (the existing seam): sealed or not opted in = refused
;; =============================================================================

(def decorator-id :hive-agent/claude-code-ingest-privacy)

(defn coordinator-agent? [agent-id]
  (str/starts-with? (str agent-id) "coordinator:"))

(defn privacy-decorator
  "Store decorator: a coordinator transcript store is refused for a project
   that is not opted in or is sealed by a cloak enclave. Other agents pass."
  [{:keys [agent-id project-id]}]
  (if-not (coordinator-agent? agent-id)
    (r/ok nil)
    (if-let [why (privacy-refusal project-id (opted-in-projects) project-enclave)]
      (r/err why {:agent-id agent-id :project-id project-id})
      (r/ok nil))))

(decorators/register-store-decorator! decorator-id #'privacy-decorator)

;; =============================================================================
;; Boundary: cursor file, store, ingest!
;; =============================================================================

(defn default-cursor-dir
  "Where per-session cursors live: beside the transcript partitions."
  []
  (str ((requiring-resolve 'hive-agent.config/resolve-transcript-datalevin-root))
       "/.claude-code-ingest"))

(defn- cursor-file [dir session-id]
  (io/file dir (str (str/replace (str session-id) #"[^A-Za-z0-9._-]" "_") ".edn")))

(defn read-cursor
  "The saved cursor of SESSION-ID under DIR, nil when none."
  [dir session-id]
  (let [f (cursor-file dir session-id)]
    (when (.isFile f)
      (try (edn/read-string (slurp f)) (catch Exception _ nil)))))

(defn write-cursor!
  "Persist CURSOR for SESSION-ID under DIR (write then rename)."
  [dir session-id cursor]
  (let [f   (cursor-file dir session-id)
        tmp (io/file (str (.getPath f) ".tmp"))]
    (.mkdirs (.getParentFile f))
    (spit tmp (pr-str cursor))
    (.renameTo tmp f)
    cursor))

(defn read-lines
  "Parsed lines of the JSONL file at PATH, in order; unreadable lines dropped."
  [path]
  (with-open [rdr (io/reader (io/file path))]
    (into [] (keep parse-line) (line-seq rdr))))

(defn- registry-store
  "Default store port: the configured store through the handlers' ensure
   path, so the registered decorators (this namespace's privacy decorator
   among them) run before any store is handed out. Result<{:store :opened?}>."
  [agent-id project-id]
  (let [get-store (requiring-resolve 'hive-agent.loop.transcript.handlers/get-store)
        ensure!   (requiring-resolve 'hive-agent.loop.transcript.handlers/handle-transcript-ensure-store!)
        existing  (get-store agent-id)]
    (decorators/clear-refused! agent-id)
    (when-not existing (ensure! {:agent-id agent-id :project-id project-id}))
    (if-let [s (get-store agent-id)]
      (r/ok {:store s :opened? (nil? existing)})
      (do (decorators/clear-refused! agent-id)
          (r/err :ingest/store-refused {:agent-id agent-id :project-id project-id})))))

(defn- release-store! [agent-id]
  ((requiring-resolve 'hive-agent.loop.transcript.handlers/handle-transcript-close!)
   {:agent-id agent-id}))

(defn confine
  "The B1 boundary, before anything is stored: the caller, the file, its
   lines, its project. Result<{:agent-id :file :lines :cwd :project}> or a
   refusal naming why (claude-code-confine). LINES-FN reads a canonical path."
  [session-id transcript-path {:keys [caller projects-root lines-fn]}]
  (let [agent-id (session-agent-id session-id)
        root     (or projects-root (confine/default-projects-root))
        file-res (confine/check-file root session-id transcript-path)]
    (cond
      (nil? agent-id)        (r/err :ingest/bad-session-id {:session-id (str session-id)})
      :else
      (if-let [no (confine/caller-refusal caller agent-id)]
        (r/err (:error no) (:details no))
        (if (:error file-res)
          (r/err (:error file-res) (:details file-res))
          (let [{:keys [file dir-name]} (:ok file-res)
                lines (vec ((or lines-fn read-lines) file))
                cwd   (some :cwd lines)]
            (if-let [no (or (confine/check-lines session-id lines ingestible?)
                            (confine/check-project dir-name cwd))]
              (r/err (:error no) (:details no))
              (r/ok {:agent-id agent-id :file file :lines lines :cwd cwd
                     :project (project-of-dir cwd)}))))))))

(defn ingest!
  "Ingest the Claude Code session SESSION-ID from TRANSCRIPT-PATH into the
   transcript store, past the session's saved cursor.

   Refused as data, nothing read into a store, unless `confine` admits the
   call: the caller is the coordinator whose session this is (never a
   ling), the file is `<session-id>.jsonl` in a sub-directory of the Claude
   Code projects directory (symlinks resolved), every session line names
   this session, and the file sits in the sub-directory Claude Code derives
   from the cwd it records. Then the project must be opted in and unsealed.

   opts (ports for tests):
     :caller        {:ling? bool :caller-id string} (required: absent = refused)
     :projects-root default `confine/default-projects-root`
     :opted-in      project ids opted in (default config)
     :enclave-fn    project-id -> enclave or nil (default `project-enclave`)
     :store-fn      (fn [agent-id project-id]) -> Result<{:store :opened?}>
     :release-fn    (fn [agent-id]) called when :store-fn opened the store
     :cursor-dir    default `default-cursor-dir`

   Returns Result<{:agent-id :project-id :ingested n :skipped n :cursor}>.
   Never writes content into memory or the KG."
  ([session-id transcript-path] (ingest! session-id transcript-path {}))
  ([session-id transcript-path {:keys [opted-in enclave-fn store-fn release-fn cursor-dir] :as opts}]
   (let [admitted (confine session-id transcript-path opts)]
     (if (r/err? admitted)
       admitted
       (let [{:keys [agent-id lines project]} (:ok admitted)
             project-id (:project-id project)
             _          (when project-id (swap! project-dirs assoc project-id (:dir project)))
             enclave-fn (or enclave-fn
                            (fn [pid] (or (when (= pid project-id) (:enclave project))
                                          (project-enclave pid))))
             why        (privacy-refusal project-id (or opted-in (opted-in-projects)) enclave-fn)]
         (if why
           (r/err why {:agent-id agent-id :project-id project-id})
           (let [cdir   (or cursor-dir (default-cursor-dir))
                 cursor (read-cursor cdir session-id)
                 mapped (map-lines lines cursor)
                 sres   ((or store-fn registry-store) agent-id project-id)]
             (cond
               (r/err? sres) sres

               (not (:boundary-found? mapped))
               (r/err :ingest/cursor-not-found {:agent-id agent-id :last-uuid (:last-uuid cursor)})

               :else
               (let [{:keys [store opened?]} (:ok sres)]
                 (try
                   (doseq [e (:entries mapped)]
                     (let [res (tstore/append-entry!
                                store
                                (assoc (tstore/normalize-entry
                                        e {:agent-id agent-id :turn (:turn e)
                                           :timestamp (:timestamp e) :cost-usd nil})
                                       :transcript/project-id project-id))]
                       (when (r/err? res)
                         (throw (ex-info "append failed" {:error res})))))
                   (write-cursor! cdir session-id (:cursor mapped))
                   (log/info "[claude-code-ingest] ingested"
                             {:agent-id agent-id :project-id project-id
                              :entries (count (:entries mapped))})
                   (r/ok {:agent-id   agent-id
                          :project-id project-id
                          :ingested   (count (:entries mapped))
                          :skipped    (:skipped mapped)
                          :cursor     (dissoc (:cursor mapped) :calls)})
                   (catch Throwable t
                     (r/err :ingest/append-failed {:agent-id agent-id :message (.getMessage t)}))
                   (finally
                     (when opened? ((or release-fn release-store!) agent-id)))))))))))))
