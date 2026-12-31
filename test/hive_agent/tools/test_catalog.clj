(ns hive-agent.tools.test-catalog
  "Stub `IToolCatalog` sources for tests.

   A bare test JVM has no booted MCP server, so the real catalog reports zero
   delegated tools. Tests that need a delegated surface inject one through the
   port instead of depending on that concretion — same rule the rest of the
   suite follows for stores and transports."
  (:require [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.profiles :as profiles]))

(defn source-of
  "An IToolCatalog offering exactly `names`, in MCP schema shape."
  [names]
  (let [schemas (mapv (fn [n]
                        {:name        n
                         :description (str "Stub tool " n)
                         :inputSchema {:type       "object"
                                       :properties {"command" {:type "string"}}
                                       :required   ["command"]}})
                      (sort names))]
    (reify catalog/IToolCatalog
      (tool-schemas [_] schemas))))

(def profile-surface
  "Every tool name the profiles ask for.

   Derived from `profiles/profiles`, never listed by hand — a hand-listed copy
   would be one more thing to drift, which is the defect these tests exist to
   prevent."
  (reduce into #{} (vals profiles/profiles)))

(defn with-source
  "clojure.test fixture: install `src` for the duration, then restore."
  [src]
  (fn [f]
    (catalog/install-source! src)
    (try (f)
         (finally (catalog/uninstall-source!)))))

(def with-profile-surface
  "Fixture: a host offering exactly what the profiles ask for."
  (with-source (source-of profile-surface)))

(def with-empty-source
  "Fixture: a host offering nothing (the off-host baseline)."
  (with-source catalog/empty-source))
