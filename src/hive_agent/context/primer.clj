(ns hive-agent.context.primer
  "The TOOL PRIMER every spawned ling starts with: the top hive tools, when to
   use each, and the rules (an earlier bug report, LING-TOOL-PRIMER).

   Assembled at spawn from three SOURCES behind one port, `PrimerSource`,
   in order:

     1. memory      live hive memory: conventions tagged `ling-primer` (one
                    `primer:` line each) and the memory-map hub ids, from
                    every scope the ling's project sees, nearest first, read
                    through the host, TIME-BOXED (default 2 s). A slow or
                    absent store answers nothing, never blocks a spawn.
                    A convention also tagged `task:<kind>` reaches only a ling
                    whose kanban card carries that tag.
     2. skill-pack  the shipped seed pack (card HIVE-SEED-PACK):
                    resources hive-mcp/seed-pack.edn + skills/<name>/SKILL.md,
                    one `metadata.hive-primer` frontmatter line per skill,
                    read through hive-mcp.memory.seed.pack/load-pack when the
                    host has it, else from the classpath directly (`read-pack`:
                    propolis.skills.frontmatter reads it, propolis.skills.spec
                    judges it). Needs no memory store.
     3. floor       the fixed core below, always present.

   Lines are scoped to the ling's tools: a line names the tools it is about
   (:tools), and is kept only when the ling holds one of them, so a read-only
   ling is never told to write_form. The result is cut to a token budget
   (default 700) with the floor kept first, versioned (`primer/v1-<hash>`),
   and carries the memory ids it used, so a coordinator can see which primer a
   ling got. A last-good memory answer is cached per project for when the
   store is down."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]
            [propolis.skills.frontmatter :as frontmatter]
            [propolis.skills.spec :as skills-spec])
  (:import [java.security MessageDigest]
           [java.util.concurrent TimeUnit TimeoutException]))

;; =============================================================================
;; Data
;; =============================================================================

(def Line
  "One primer line: TEXT, the TOOLS it is about (empty = always relevant),
   where it came from, the memory id behind it when there is one, and the
   seed-pack SKILL it speaks for when it does. ALL-TOOLS, when present, are
   the tools the line needs TOGETHER: it shows only to a ling holding every
   one of them. KINDS, when present, are the kinds of task the line is for."
  [:map [:text :string] [:tools [:set :string]] [:source :keyword]
   [:all-tools {:optional true} [:set :string]]
   [:kinds {:optional true} [:set :string]]
   [:id {:optional true} [:maybe :string]]
   [:skill {:optional true} [:maybe :string]]])

(def Primer
  [:map [:text :string] [:version :string] [:tokens :int]
   [:sources [:vector :keyword]] [:memory-ids [:vector :string]]
   [:kinds {:optional true} [:vector :string]]
   [:memory-backend {:optional true} [:maybe :keyword]]])

(def ^:const default-budget-tokens 700)
(def ^:const default-memory-timeout-ms 2000)
(def ^:const default-card-timeout-ms 1000)
(def ^:const version-prefix "primer/v1")

(defprotocol PrimerSource
  "Where primer lines come from."
  (source-id [this] "Keyword naming the source.")
  (lines [this opts]
    "Primer Lines for a spawn. OPTS: {:project-id :tool-names :timeout-ms}.
     Never throws; nil or [] when the source has nothing."))

;; =============================================================================
;; Floor: the fixed core
;; =============================================================================

(def floor-lines
  "The floor. Present in every primer, whatever memory or the pack say."
  [{:tools #{"read_form" "carto_search"}
    :text  "Clojure source: read_form {file, name} reads one form; carto_search {query} finds a definition. Not read_file/grep/bash cat on .clj."}
   {:tools #{"write_form" "insert_form" "delete_form" "ns_edit"}
    :text  "Change Clojure by form: write_form (replace), insert_form (add after/before), delete_form, ns_edit (requires/imports). Never edit/file_write/sed an existing .clj."}
   {:tools #{"read_file" "grep" "glob_files" "fs"}
    :text  "Other files: read_file, grep, glob_files (or fs read/grep/glob)."}
   {:tools #{"git"}
    :text  "Git: the git tool with directory=<your worktree> (status, diff, log, commit, push); open PRs with git ship land."}
   {:tools #{"clojure_eval" "code"}
    :text  "REPL: one per worktree: code command=\"cider spawn\" directory=<worktree> name=<you>, then clojure_eval with port=<that port> on EVERY call. No port means 7910, the operator's shared runtime: forbidden. Never stop, signal or reload into 7910."}
   {:tools #{"project"}
    :text  "Cards: project command=\"kanban get\" task_id=<id> first; it is the spec."}
   {:tools #{"memory"}
    :text  "Knowledge: memory search query=... before guessing; memory add what you learned."}
   {:tools #{"request_turns"}
    :text  "Turns: request_turns early (turns, minutes, reason, progress). At the lease bound it is a plea to your supervisor: keep working, the answer comes on a later turn. borrow_from=parent or sibling id."}
   {:tools #{"swarm"}
    :text  "JVM tests and builds: swarm command=\"ss heavy\" cmd=... timeout_ms=...; only there is a wait for a slot free on your clock."}
   {:tools #{"swarm" "project"} :all-tools #{"swarm" "project"}
    :text  "Split work of more than one step, or more than the lease covers: type=plan memory (EDN), kanban plan-to-kanban, one helper ling per card; max 6 live, depth 3. Guard refuses (only lead-* ids convert)? Shout the plan id up. Collect every child before you end or park; answer their PLEAS with swarm ss reply."}
   {:tools #{}
    :text  "bash only for what no tool covers; never `cd X && cat/sed/grep`. Run the repo's CI gates before pushing. Kill your cider session when done."}])

(def floor
  (reify PrimerSource
    (source-id [_] :floor)
    (lines [_ _] (mapv #(assoc % :source :floor) floor-lines))))

;; =============================================================================
;; Shared helpers
;; =============================================================================

(defn primer-line
  "The one primer line of a markdown/skill TEXT: its `primer:` line when it
   has one, else its first non-blank, non-heading, non-front-matter line; cut
   to 200 characters. nil for blank text."
  [text]
  (when (string? text)
    (let [ls (map str/trim (str/split-lines text))
          tagged (some #(second (re-find #"^(?i)primer:\s*(.+)$" %)) ls)
          plain  (some #(when-not (or (str/blank? %) (str/starts-with? % "#")
                                      (= "---" %) (re-find #"^[a-z_-]+:\s" %))
                          %)
                       ls)
          line (or tagged plain)]
      (when line (subs line 0 (min 200 (count line)))))))

(defn tools-of-tags
  "The tool names TAGS declare with `tool:<name>` tags."
  [tags]
  (into #{} (keep #(second (re-find #"^tool:(.+)$" (str %)))) tags))

(defn kinds-of-tags
  "The task kinds TAGS declare with `task:<kind>` tags."
  [tags]
  (into #{} (keep #(second (re-find #"^task:(.+)$" (str %)))) tags))

(defn- time-boxed
  "(f) on another thread, or nil when it takes longer than TIMEOUT-MS or throws."
  [timeout-ms f]
  (let [fut (future (f))]
    (try (.get ^java.util.concurrent.Future fut (long timeout-ms) TimeUnit/MILLISECONDS)
         (catch TimeoutException _ (future-cancel fut) nil)
         (catch Throwable _ nil))))

;; =============================================================================
;; Memory source
;; =============================================================================

(defonce ^:private last-good (atom {}))

(def memory-query-sym
  "The host's memory query: hive-mcp's live vector-db facade (the read path the
   `memory` tool's query command uses), keyword args :tags :project-id :limit."
  'hive-mcp.vectordb.facade/query-entries)

(defn resolve-memory-query
  "{:sym :status :fn} for SYM (default `memory-query-sym`): :status :resolved
   with :fn when the var loads, else :unresolved with :error naming why. Never
   throws."
  ([] (resolve-memory-query memory-query-sym))
  ([sym]
   (try
     (if-let [v (requiring-resolve sym)]
       {:sym sym :status :resolved :fn @v}
       {:sym sym :status :unresolved :error "no such var"})
     (catch Throwable t
       {:sym sym :status :unresolved :error (ex-message t)}))))

(def memory-backend
  "The memory query resolved when this namespace LOADS, so a host without it
   is known (and reported on every primer as :memory-backend) instead of
   silently answering nothing at each spawn."
  (resolve-memory-query))

(def seed-tag
  "Tag hive-mcp's `memory seed` (seed pack, hive-mcp.memory.seed) puts on
   every entry it writes; skill entries also carry `skill:<name>`."
  "seed-pack")

(defn- sha256-hex [^String s]
  (let [d (.digest (MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) d))))

(defn- tag-value [prefix tags]
  (some #(when (str/starts-with? (str %) prefix) (subs (str %) (count prefix))) tags))

(defn seeded-skill-line
  "The primer Line of a seeded skill ENTRY (tags `seed-pack` + `skill:<name>`),
   or nil when the shipped pack line already says it. An entry with its own
   `primer:` line answers that line. An entry the operator EDITED since it was
   seeded (its text no longer hashes to its `seed-hash:` tag) answers its first
   prose line. An untouched entry answers nil: the pack's primer line stands.
   The Line carries :skill, so the pack line for the same skill is dropped."
  [{:keys [id content tags]}]
  (when-let [skill (tag-value "skill:" tags)]
    (let [text    (str content)
          tagged  (some #(second (re-find #"^(?i)\s*primer:\s*(.+)$" %)) (str/split-lines text))
          edited? (not= (tag-value "seed-hash:" tags) (sha256-hex text))
          line    (or tagged (when edited? (primer-line text)))]
      (when line
        {:text (subs line 0 (min 200 (count line))) :tools (tools-of-tags tags)
         :source :memory :id (some-> id str) :skill skill}))))

(defn- convention-line [e]
  (when-let [t (primer-line (:content e))]
    (let [kinds (kinds-of-tags (:tags e))]
      (cond-> {:text t :tools (tools-of-tags (:tags e)) :source :memory :id (some-> (:id e) str)}
        (seq kinds) (assoc :kinds kinds)))))

(def visible-scopes-sym
  "The host's scope walk: a project, its ancestors nearest first, then global."
  'hive-mcp.project.scope/visible-scopes)

(defn visible-scopes
  "The scopes whose primer entries a ling of PROJECT-ID reads, nearest first,
   from the host's project registry; PROJECT-ID and global when the host has
   none. Never throws."
  [project-id]
  (or (when-let [f (try-resolve visible-scopes-sym)]
        (try (seq (f project-id)) (catch Throwable _ nil)))
      (distinct (remove nil? [project-id "global"]))))

(defn- nearest-first
  "ENTRIES ordered by the place of their :project-id in SCOPES, then by id."
  [scopes entries]
  (let [place (zipmap scopes (range))]
    (sort-by (juxt #(get place (:project-id %) (count place)) (comp str :id)) entries)))

(defn- hubs-line [hubs]
  (when (seq hubs)
    {:text (str "Memory hubs to start from: " (str/join ", " (distinct (keep :id hubs)))
                " (memory get id=...; then kg traverse).")
     :tools #{"memory"} :source :memory :id (some-> hubs first :id str)}))

(defn read-memory-lines
  "Every memory Line visible from SCOPES (nearest first) through Q (keyword-arg
   query fn): the operator's `ling-primer` conventions, the seeded skill
   entries (global, so read without a project filter), and the memory-map hubs.
   Throws what Q throws."
  [q scopes]
  (let [scopes (vec scopes)
        conv   (nearest-first scopes (q :tags ["ling-primer"] :project-ids scopes :limit 40))
        seeded (q :tags [seed-tag] :limit 20)
        hubs   (concat (nearest-first scopes (q :tags ["memory-map" "hub"] :project-ids scopes :limit 5))
                       (filter #(some #{"memory-map"} (:tags %)) seeded))]
    (vec (concat (keep convention-line conv)
                 (keep seeded-skill-line seeded)
                 (some-> (hubs-line hubs) vector)))))

(defn memory-source
  "Lines from live memory (see `read-memory-lines`), read by QUERY-FN (fn [&
   kvs] -> entries), default the host query `memory-backend` resolved at load.
   Time-boxed; a timeout or failure answers the last good answer for the
   project, else nothing. An unresolved backend answers nothing, and `build`
   reports it as :memory-backend."
  ([] (memory-source nil))
  ([query-fn]
   (reify PrimerSource
     (source-id [_] :memory)
     (lines [_ {:keys [project-id timeout-ms]}]
       (let [q (or query-fn (:fn memory-backend))]
         (if-not q
           []
           (if-let [ls (time-boxed (or timeout-ms default-memory-timeout-ms)
                                   #(read-memory-lines q (visible-scopes project-id)))]
             (do (swap! last-good assoc project-id ls) ls)
             (get @last-good project-id []))))))))

;; =============================================================================
;; Skill-pack source (HIVE-SEED-PACK)
;; =============================================================================

(def pack-index-resource "hive-mcp/seed-pack.edn")

(defn read-skill
  "One skill of the pack from its SKILL.md TEXT in directory DIR-NAME (nil
   skips the name/directory check): {:skill/name :skill/primer
   :skill/description :skill/problems}. The frontmatter is read by
   propolis.skills.frontmatter and judged by propolis.skills.spec, the same
   rules hive-mcp's seed and bb-mcp apply; the primer line is the spec
   metadata key `hive-primer`, as hive-mcp.memory.seed.pack reads it.
   :skill/problems is empty for a valid skill. Never throws: unreadable
   frontmatter is a problem."
  [text dir-name]
  (try
    (let [{fm :frontmatter} (frontmatter/read-skill-md text)
          primer (some-> (get-in fm ["metadata" "hive-primer"]) str str/trim not-empty)]
      {:skill/name        (some-> (get fm "name") str)
       :skill/primer      primer
       :skill/description (some-> (get fm "description") str)
       :skill/problems    (vec (skills-spec/problems fm dir-name))})
    (catch Throwable e
      {:skill/name nil :skill/primer nil :skill/description nil
       :skill/problems [(str "unreadable SKILL.md: " (ex-message e))]})))

(defn- read-indexed-skill
  "The primer view of index entry {:skill/name :skill/path} read through
   RESOURCE-FN, or nil when the file is missing, breaks the Agent Skills spec
   or names another skill."
  [resource-fn {:skill/keys [name path]}]
  (when-let [r (some-> path resource-fn)]
    (let [s (read-skill (slurp r) (some-> path (str/split #"/") butlast last))]
      (when (and (empty? (:skill/problems s)) (= name (:skill/name s)))
        (dissoc s :skill/problems)))))

(defn read-pack
  "The seed pack straight from the classpath (RESOURCE-FN maps a path to a URL,
   default io/resource): {:pack/version :pack/skills [{:skill/name
   :skill/primer :skill/description}]}, or nil when the pack is absent. Each
   SKILL.md goes through `read-skill`; a skill that breaks the Agent Skills
   spec, or whose frontmatter names another skill, is left out, as the host's
   hive-mcp.memory.seed.pack/load-pack refuses it."
  ([] (read-pack io/resource))
  ([resource-fn]
   (try
     (when-let [idx (resource-fn pack-index-resource)]
       (let [{:pack/keys [version skills]} (edn/read-string (slurp idx))]
         {:pack/version version
          :pack/skills  (vec (keep #(read-indexed-skill resource-fn %) skills))}))
     (catch Throwable _ nil))))

(defn- pack-line [s]
  (when-let [t (some-> (or (:skill/primer s) (:skill/description s)) primer-line)]
    {:text t :tools #{} :source :skill-pack
     :id (some->> (:skill/name s) (str "skill:")) :skill (:skill/name s)}))

(defn- load-default-pack []
  (if-let [f (try-resolve 'hive-mcp.memory.seed.pack/load-pack)] (f) (read-pack)))

(defn skill-pack-source
  "Lines from the shipped seed pack: the host's hive-mcp.memory.seed.pack/load-pack
   when it resolves, else `read-pack`. LOAD-FN replaces both (tests). A pack
   line carries :skill, so a live seeded entry for the same skill replaces it
   (see `build`)."
  ([] (skill-pack-source nil))
  ([load-fn]
   (reify PrimerSource
     (source-id [_] :skill-pack)
     (lines [_ _]
       (let [pack (try ((or load-fn load-default-pack)) (catch Throwable _ nil))]
         (vec (keep pack-line (:pack/skills pack))))))))

;; =============================================================================
;; Assembly
;; =============================================================================

(defn default-sources [] [(memory-source) (skill-pack-source) floor])

(defn relevant?
  "True when LINE is about a tool in TOOL-NAMES, or about no tool in particular.
   A line with :all-tools also needs every one of those in TOOL-NAMES.
   A nil TOOL-NAMES keeps every line."
  [tool-names {:keys [tools all-tools]}]
  (or (nil? tool-names)
      (let [held (set tool-names)]
        (and (or (empty? tools) (boolean (some held tools)))
             (every? held all-tools)))))

(defn for-kinds?
  "True when LINE is for a task of one of KINDS, or for every kind of task."
  [kinds {line-kinds :kinds}]
  (or (empty? line-kinds) (boolean (some (set kinds) line-kinds))))

(defn- sha8 [^String s]
  (let [d (.digest (MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) (take 4 d)))))

(defn- tokens [s] (long (Math/ceil (/ (count s) 4.0))))

(defn- source-lines
  "{source-id [Line]} of SRCS for OPTS; a source that throws answers []."
  [srcs opts]
  (into {} (map (fn [s] [(source-id s) (try (vec (lines s opts)) (catch Throwable _ []))])) srcs))

(defn- drop-superseded
  "LINES without a skill-pack Line whose :skill a memory Line already covers:
   the operator's live (possibly edited) seeded entry wins over the shipped
   file."
  [lines]
  (let [live (into #{} (keep #(when (= :memory (:source %)) (:skill %))) lines)]
    (remove #(and (= :skill-pack (:source %)) (live (:skill %))) lines)))

(def ^:private header "## Hive tool primer\nUse these first; they are what your tools are for.\n")

(defn- render [ls] (str header (str/join "" (map #(str "- " (:text %) "\n") ls))))

(defn- fill-budget
  "FLOOR then as many of EXTRA as fit BUDGET tokens, each text once."
  [floor extra budget]
  (reduce (fn [acc l]
            (if (or (some #(= (:text %) (:text l)) acc)
                    (> (tokens (render (conj acc l))) budget))
              acc
              (conj acc l)))
          (vec floor) extra))

(defn build
  "The Primer for a spawn. OPTS: {:project-id :tool-names :budget-tokens
   :timeout-ms :sources}. The floor's lines come first and are never cut for
   memory or pack lines; those fill what budget is left, memory before pack,
   each text once, and a pack line gives way to a live seeded entry for the
   same skill. Lines about tools the ling lacks are dropped, and so are lines
   for task kinds outside :kinds; a line for one of :kinds comes before the
   lines for every kind. :memory-backend says whether the host memory query
   resolved (:resolved/:unresolved)."
  [{:keys [tool-names budget-tokens sources kinds] :as opts}]
  (let [srcs   (or sources (default-sources))
        by-src (source-lines srcs opts)
        keep?  (partial relevant? (some-> tool-names set))
        extra  (->> (remove #{:floor} (map source-id srcs))
                    (mapcat #(get by-src %))
                    drop-superseded
                    (filter keep?)
                    (filter (partial for-kinds? kinds))
                    (sort-by (comp empty? :kinds)))
        chosen (fill-budget (filter keep? (get by-src :floor)) extra
                            (or budget-tokens default-budget-tokens))
        text   (str/trim (render chosen))]
    {:text           text
     :version        (str version-prefix "-" (sha8 text))
     :tokens         (tokens text)
     :sources        (vec (distinct (map :source chosen)))
     :memory-ids     (vec (keep #(when (= :memory (:source %)) (:id %)) chosen))
     :kinds          (vec (sort kinds))
     :memory-backend (:status memory-backend)}))

(defn enabled?
  "Whether a spawn gets the primer: its :tool-primer (false/:off disables),
   else env HIVE_AGENT_TOOL_PRIMER (off/false/0 disables), else ON."
  [cfg]
  (let [v (:tool-primer cfg)]
    (cond
      (contains? #{false :off "off"} v) false
      (some? v) true
      :else (not (contains? #{"off" "false" "0"}
                            (some-> (System/getenv "HIVE_AGENT_TOOL_PRIMER") str/lower-case))))))

(def card-read-sym
  "The host's entry read that finds a kanban card by its id."
  'hive-mcp.vectordb.facade/get-entry-any-store)

(defn card-kinds
  "The task kinds of the kanban card CARD-ID: its `task:<kind>` tags, read with
   READ-FN (default: the host's entry read) within TIMEOUT-MS. #{} without a
   card id, a host or an answer. Never throws."
  ([card-id] (card-kinds card-id (try-resolve card-read-sym) default-card-timeout-ms))
  ([card-id read-fn timeout-ms]
   (if (and read-fn (not (str/blank? card-id)))
     (kinds-of-tags (:tags (time-boxed timeout-ms #(read-fn card-id))))
     #{})))

(defn for-spawn
  "The Primer a spawn CFG gets for TOOL-NAMES, or nil when it is disabled. The
   task kinds come from the card the spawn serves (:kanban-task-id, see
   `card-kinds`). A string :tool-primer is a role's own override: used
   verbatim, versioned `primer/override-<hash>`."
  [cfg tool-names]
  (when (enabled? cfg)
    (let [v (:tool-primer cfg)]
      (if (string? v)
        {:text v :version (str "primer/override-" (sha8 v)) :tokens (tokens v)
         :sources [:override] :memory-ids []}
        (build {:project-id (:project-id cfg) :tool-names tool-names
                :kinds (card-kinds (some-> (:kanban-task-id cfg) str))
                :budget-tokens (:tool-primer-budget cfg)})))))

(def ShippedSkill
  "One skill as `read-skill` answers it."
  [:map [:skill/name [:maybe :string]] [:skill/primer [:maybe :string]]
   [:skill/description [:maybe :string]] [:skill/problems [:vector :string]]])

(m/=> read-skill [:=> [:cat :any [:maybe :string]] ShippedSkill])
(m/=> read-pack [:function
                 [:=> [:cat] [:maybe :map]]
                 [:=> [:cat ifn?] [:maybe :map]]])

(m/=> primer-line [:=> [:cat :any] [:maybe :string]])
(m/=> relevant? [:=> [:cat [:maybe [:set :string]] :map] :boolean])
(m/=> kinds-of-tags [:=> [:cat [:maybe [:sequential :any]]] [:set :string]])
(m/=> visible-scopes [:=> [:cat [:maybe :string]] [:sequential :string]])
(m/=> for-kinds? [:=> [:cat [:maybe [:or [:set :string] [:sequential :string]]] :map] :boolean])
(m/=> card-kinds [:function
                  [:=> [:cat [:maybe :string]] [:set :string]]
                  [:=> [:cat [:maybe :string] [:maybe ifn?] :int] [:set :string]]])
(m/=> build [:=> [:cat :map] Primer])
(m/=> for-spawn [:=> [:cat :map [:maybe [:sequential :string]]] [:maybe Primer]])
