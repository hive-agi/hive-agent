(ns hive-agent.runtime.preflight
  "Configured subscription paths must EXIST, not merely be absolute.

   A launch plan only checks that a path is absolute; it is pure and stays so.
   A workspace deleted under a configured subscription then passed boot and
   failed inside bwrap at submit as the opaque :driver/execution-failed. This
   namespace names the missing path instead, at both seams:

     boot    subscriptions/runtime-ports throws :runtime/missing-path
     submit  native-control refuses the RunSpec with err :runtime/missing-path
             before any process is launched

   The filesystem is a PORT: every function takes `exists?`, a predicate over
   a path string, so the decision is pure and tests inject a stub. The only
   impure value here is `filesystem-exists?`, the production adapter."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as result]))

;; ------------------------------------------------------------------ adapter

(defn filesystem-exists?
  "Production existence port: true when `path` names an existing file or directory."
  [path]
  (.exists (io/file ^String path)))

;; --------------------------------------------------------------------- pure

(defn missing-paths
  "Every configured path in `paths` that `exists?` reports absent, as a vector
   of {:key k :path p} sorted by key. Non-string values (modes, regions) are
   not paths and are ignored; their validation belongs to the launch plan."
  [paths exists?]
  (->> paths
       (filter (fn [[_ path]] (string? path)))
       (remove (fn [[_ path]] (exists? path)))
       (sort-by (comp str key))
       (mapv (fn [[k path]] {:key k :path path}))))

(defn message
  "Human-readable refusal naming every missing path of `provider`."
  [provider missing]
  (str "Subscription " provider " is configured with missing path(s): "
       (str/join ", " (map (fn [{:keys [key path]}] (str key " " path)) missing))))

(defn refusal
  "The err Result for `missing` paths of `provider`, or nil when none are missing."
  [provider missing]
  (when (seq missing)
    (result/err :runtime/missing-path
                {:provider provider :missing missing :message (message provider missing)})))

(defn submit-check
  "A zero-arg preflight for native-control: nil while every path in `paths`
   exists, else the :runtime/missing-path err Result. Re-evaluated per submit,
   so a workspace deleted after boot is still refused by name."
  [provider paths exists?]
  (fn [] (refusal provider (missing-paths paths exists?))))

;; ------------------------------------------------------------------- boot

(defn require-paths!
  "Throw ex-info {:error :runtime/missing-path ...} naming every missing path."
  [provider paths exists?]
  (when-let [err (refusal provider (missing-paths paths exists?))]
    (throw (ex-info (:message err) err))))
