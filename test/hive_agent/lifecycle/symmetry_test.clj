(ns hive-agent.lifecycle.symmetry-test
  "Install/uninstall symmetry for the registry-backed lifecycle seams.

   These namespaces hold no domain values — they are register!/unregister!
   pairs that mutate registries living OUTSIDE hive-agent (hive-mcp's
   spawn-mode registry, its extension registry). A malli schema over
   `(defn register! [] ...)` would be ceremony; the invariant that actually
   matters is that every installer has an uninstaller that puts global state
   back exactly as it found it.

   That is not hypothetical here. This repo already has a family of tests that
   pass alone and fail inside the full suite,
   and the working hypothesis is image-level state left behind by an earlier
   namespace. A seam registered and never removed is precisely that failure,
   and nothing checked these pairs.

   Each test restores whatever it found, so this namespace cannot become the
   thing it is testing for."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.catchup.persona-lens :as lens]
            [hive-agent.lifecycle.spawn-mode :as spawn-mode]))

;; =============================================================================
;; persona-lens — a registry hive-agent owns outright
;; =============================================================================

(deftest persona-lens-register-unregister-round-trips
  (let [before @@#'lens/registry]
    (try
      (testing "register then unregister leaves the registry as it was"
        (lens/register-persona-lens! "caller-1" {:priority-tags #{"auth"}})
        (is (= {:priority-tags #{"auth"}} (lens/provider "caller-1" nil)))
        (lens/unregister-persona-lens! "caller-1")
        (is (nil? (lens/provider "caller-1" nil)))
        (is (= before @@#'lens/registry)
            "registry must be byte-identical after the round trip"))

      (testing "register is idempotent — last write wins, no accumulation"
        (lens/register-persona-lens! "caller-2" {:a 1})
        (lens/register-persona-lens! "caller-2" {:a 2})
        (is (= {:a 2} (lens/provider "caller-2" nil)))
        (lens/unregister-persona-lens! "caller-2")
        (is (= before @@#'lens/registry)))

      (testing "unregister is idempotent — removing twice is not an error"
        (lens/unregister-persona-lens! "never-registered")
        (is (= before @@#'lens/registry)))

      (finally
        (reset! @#'lens/registry before)))))

(deftest persona-lens-default-is-a-fallback-not-an-override
  (let [before @@#'lens/registry]
    (try
      (lens/register-persona-lens! :default {:source :fallback})
      (lens/register-persona-lens! "exact" {:source :exact})

      (testing "an exact match wins over the catch-all"
        (is (= {:source :exact} (lens/provider "exact" nil))))
      (testing "an unknown caller falls back to :default"
        (is (= {:source :fallback} (lens/provider "unknown-caller" nil))))
      (testing "project-id is accepted but does not change resolution"
        (is (= (lens/provider "exact" nil)
               (lens/provider "exact" "some-project"))))

      (finally
        (reset! @#'lens/registry before)))))

(deftest persona-lens-provider-never-throws
  (testing "the seam contract: a pure read that answers nil rather than failing"
    (doseq [caller [nil "" "missing" :weird 42]]
      (is (or (nil? (lens/provider caller nil))
              (map? (lens/provider caller nil)))
          (str "provider must return nil or a lens for " (pr-str caller))))))

;; =============================================================================
;; spawn-mode — a registry that lives in hive-mcp
;; =============================================================================

(defn- spawn-mode-registered? []
  (when-let [modes (try (requiring-resolve
                         'hive-mcp.agent.spawn-mode-registry/registered-modes)
                        (catch Throwable _ nil))]
    (contains? (set (keys (modes))) :hive-agent)))

(deftest spawn-mode-register-unregister-round-trips
  (if (nil? (spawn-mode-registered?))
    (is true "SKIPPED: hive-mcp spawn-mode registry not on the classpath")
    (let [before (spawn-mode-registered?)]
      (try
        (testing "register! then unregister! restores the prior state"
          (spawn-mode/register!)
          (is (true? (spawn-mode-registered?)))
          (spawn-mode/unregister!)
          (is (false? (spawn-mode-registered?))))

        (testing "both halves are idempotent, as their docstrings claim"
          (spawn-mode/register!)
          (spawn-mode/register!)
          (is (true? (spawn-mode-registered?)))
          (spawn-mode/unregister!)
          (spawn-mode/unregister!)
          (is (false? (spawn-mode-registered?))))

        (finally
          ;; Put the registry back exactly as this namespace found it.
          (if before (spawn-mode/register!) (spawn-mode/unregister!)))))))
