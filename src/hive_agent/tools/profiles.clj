(ns hive-agent.tools.profiles
  "Preset-driven tool profile resolution for headless agents.

   Profiles are sets of tool name strings and presets are profile
   combinations, both plain data. Resolution reads ONE thing beyond that data:
   the live advertised tool set, so a preset can never grant a tool the
   executor cannot dispatch. That read is the only non-pure part.

   Architecture (DDD + SOLID + FP):
   - SRP: This ns only knows about tool→profile and preset→profiles mappings
   - OCP: New tools/presets = new data entries, no code changes
   - ISP: Agents get only tools they need
   - IO Sandwich: Caller reads preset (IO) → resolve here → inject (IO)"
  (:require [hive-agent.tools.definitions :as defs]))

;; =============================================================================
;; Tool Profiles — composable building blocks
;; =============================================================================

(def vessel-tool-names
  "Tool roots contributed by a VESSEL addon — an editor adapter.

   A vessel is whichever editor or terminal the operator drives; Emacs
   (`emacs`, contributed by the hive-emacs addon) is one of them, and a Vim
   or VS Code vessel would contribute its own root beside it. These names are
   ADAPTER-provided, never a default: a headless runtime advertises none of
   them, and every profile entry is intersected with the live advertised set
   anyway, so an absent vessel costs nothing."
  #{"emacs"})

(def profiles
  "Named sets of tool name strings. Each profile is a cohesive capability group.

   Names must be ones the host actually advertises; `preset-tool-names`
   intersects with the live set, and `unknown-profile-tools` reports any that
   have gone stale rather than letting them vanish quietly.

   `request_turns` rides in :base: every preset that can read a file can also
   ask for more turns, so no role runs out silently.

   `:repl` carries the vessel tool roots (`vessel-tool-names`) because a
   vessel may be where the REPL boundary lives. They are adapter-contributed
   names, not an assumption that the vessel is Emacs."
  {:base          #{"read_file" "glob_files" "grep" "bash" "request_turns" "park"}
   :analysis      #{"analysis" "code" "read_form" "carto_search"}
   :repl          (into #{"clojure_eval" "code"} vessel-tool-names)
   :knowledge     #{"memory" "web"}
   :coordination  #{"swarm" "project" "events" "transcript"}
   :editing       #{"file_write" "edit" "fs" "git"
                   "write_form" "insert_form" "delete_form" "ns_edit"}
   :project-ctrl  #{"project" "preset" "multi" "auth"}
   :workflow-ctrl #{"project" "ling-wave" "migrate_kanban"}})

;; =============================================================================
;; Presets — named combinations of profiles
;; =============================================================================

(def presets
  "Maps preset keywords to vectors of profile keys.
   Each preset defines what an agent role needs.

   `::all` is not a profile list: it means EVERY advertised tool, resolved
   live. A hand-listed union here would silently omit whatever the host gains."
  {:default       ::all
   :implementer   [:base :analysis :repl :knowledge :coordination :editing]
   :code-reviewer [:base :analysis :repl :knowledge]
   :researcher    [:base :analysis :knowledge :project-ctrl]
   :explorer      [:base :analysis]})

;; =============================================================================
;; Pure resolution functions
;; =============================================================================

(defn profile-tools
  "Returns set of tool name strings for a profile key.
   Returns empty set for unknown profiles."
  [profile-key]
  (get profiles profile-key #{}))

(defn preset-tool-names
  "Returns the set of tool names a preset grants.

   :default — and any unknown preset — resolves to every ADVERTISED tool, read
   live. Other presets are the union of their profiles, intersected with the
   advertised set: a profile cannot hand an agent a tool the executor is
   unable to dispatch."
  [preset-key]
  (let [advertised (defs/tool-names)
        spec       (get presets preset-key ::all)]
    (if (= ::all spec)
      advertised
      (into #{} (comp (mapcat profile-tools) (filter advertised)) spec))))

(defn unknown-profile-tools
  "Tool names the profiles ask for that the host does not advertise.

   Empty is the healthy answer. Non-empty means a profile has gone stale
   against the executor's surface — the agents still work (the name is simply
   dropped) but the capability the profile intended is missing."
  []
  (let [advertised (defs/tool-names)]
    (into #{} (remove advertised) (reduce into #{} (vals profiles)))))

(defn resolve-tool-schemas
  "Returns filtered vector of OpenRouter tool schemas for a preset.
   Only includes schemas whose tool names are in the preset's tool set."
  [preset-key]
  (let [allowed (preset-tool-names preset-key)]
    (defs/tool-definitions allowed)))

(defn available-presets
  "Returns sorted list of available preset keys."
  []
  (sort (keys presets)))

(defn available-profiles
  "Returns sorted list of available profile keys."
  []
  (sort (keys profiles)))
