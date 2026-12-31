;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.resume.tool
  "The `project resume` verb: one leaf contributed to the `project` root
   through hive-addon.registry.commands/contribute!, the seam `project
   metrics` and `project guard` use. Its :params are declared on the
   contribution because the host forwards a contributed verb only the params
   it declares.

   The verb runs every registered section (hive-agent.resume.sections) with
   hive-agent.resume.run, puts each section's data under its id in the
   report, trims the report to the budget (hive-agent.resume.budget) and
   answers the compact text, or the map with format=edn. With no section
   registered it answers the header only."
  (:require [clojure.string :as str]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-agent.resume.budget :as budget]
            [hive-agent.resume.run :as run]
            [hive-agent.resume.sections :as sections])
  (:import [java.time ZonedDateTime]
           [java.time.format DateTimeFormatter]
           [java.time.temporal ChronoUnit]))

(def target-tool
  "The root the verb is contributed to."
  "project")

(def verb "resume")

(def owner
  "Contribution owner id; retract-all! with it at shutdown."
  :hive-agent.resume)

(def params
  "Declared params of `project resume`."
  {"parent" {:type "string"
             :description "[resume] coordinator id whose swarm is resumed, e.g. coordinator:ac1e1fda"}
   "plan"   {:type "string"
             :description "[resume] plan memory id that scopes the cards (optional)"}
   "budget" {:type "integer"
             :description "[resume] characters of rendered text allowed (default 9000)"}
   "format" {:type "string" :enum ["text" "edn"]
             :description "[resume] text (default): one line per row; edn: the report map"}})

(defn- param [p k]
  (let [v (or (get p k) (get p (name k)))]
    (when-not (and (string? v) (str/blank? v)) v)))

(def ^:private budget-error
  "budget must be a positive whole number of characters, e.g. budget=9000 (300 to 50000); got ")

(defn parse-params
  "{:ok {:parent :plan :budget :format}}, {:help true} or {:error message};
   never throws. parent is required; budget is a positive integer or a
   string of digits (default 9000; the trim clamps it to 300..50000);
   format is text or edn (default text)."
  [p]
  (try
    (let [p      (if (map? p) p {})
          b      (param p :budget)
          f      (param p :format)
          fmt    (when (or (string? f) (keyword? f)) (str/lower-case (name f)))
          budget (cond (nil? b)     budget/default-budget
                       (integer? b) b
                       (and (string? b) (re-matches #"\s*\d{1,9}\s*" b)) (parse-long (str/trim b))
                       :else        ::bad)
          parent (param p :parent)]
      (cond
        (or (= "help" (some-> parent str str/trim)) (= "help" (some-> (param p :command) str str/trim)))
        {:help true}
        (or (= ::bad budget) (not (pos? budget)))
        {:error (str budget-error (pr-str b))}
        (and (some? f) (not (#{"text" "edn"} fmt)))
        {:error (str "format must be text or edn; got " (pr-str f))}
        (nil? parent)
        {:error "parent is required: project resume parent=<coordinator id>, e.g. parent=coordinator:ac1e1fda"}
        :else
        {:ok {:parent (str parent)
              :plan   (some-> (param p :plan) str)
              :budget budget
              :format (keyword (or fmt "text"))}}))
    (catch Throwable t
      {:error (str "project resume: could not read the params: " (ex-message t))})))

(defn- now-str []
  (.format DateTimeFormatter/ISO_OFFSET_DATE_TIME
           (.truncatedTo (ZonedDateTime/now) ChronoUnit/SECONDS)))

(defn header
  "The report's header for CTX: the fields every answer carries."
  [{:keys [parent plan budget]}]
  {:resume/parent parent
   :plan          plan
   :at            (now-str)
   :budget        budget
   :chars         0
   :receptor      {:set? :unknown}
   :unavailable   []})

(defn- key-specs
  "{report-key key-spec} of SECS, each key spec with its section's :order."
  [secs]
  (into {} (for [{:keys [order provides]} secs
                 [k ks] provides]
             [k (assoc ks :order (or order 100))])))

(defn report
  "Run SECS (default the registered sections) for CTX and fold their data
   into the header, trimmed to the budget in the requested format. Rows a
   section's cap left out in the runner are counted under :dropped. OPTS
   go to run/run-sections."
  ([ctx] (report ctx (sections/sections) {}))
  ([ctx secs opts]
   (let [{:keys [sections unavailable cut prints]} (run/run-sections secs ctx opts)]
     (-> (header ctx)
         (merge sections)
         (update :unavailable into unavailable)
         (cond-> (seq cut) (assoc :dropped (into (sorted-map) cut)))
         (budget/with-specs (key-specs secs))
         (budget/with-prints prints)
         (budget/trim (:budget ctx) (or (:format ctx) :text))))))

(defn- text [s & [error?]]
  (cond-> {:type "text" :text s} error? (assoc :isError true)))

(def help-text
  "What `project resume help` answers; no section is read for it."
  (str "project resume parent=<coordinator id> [plan=<memory id>] [budget=9000] [format=text|edn]\n"
       "The read a coordinator needs after a restart: orphaned lings with their resume calls, "
       "running, ended, cards, branches, waiting, residue. parent is required. budget is clamped "
       "to 300..50000 characters of the returned string (UTF-16 code units). Sections a host "
       "cannot read are listed under unavailable; every cut is counted under dropped."))

(defonce ^:private host-ports
  ;; what the addon's init received from the host (e.g. :tools/invoke,
  ;; :memory/store); handed to every section as ctx :ports
  (atom nil))

(defn set-ports!
  "Keep PORTS (a map, or nil) for the sections' ctx."
  [ports]
  (reset! host-ports ports)
  nil)

(defn handle-resume
  "The `project resume` handler: params parent, plan, budget, format.
   Never throws: a refusal or a failure answers isError text."
  [params]
  (try
    (let [{:keys [ok error help]} (parse-params params)]
      (cond
        help  (text help-text)
        error (text error true)
        :else (let [r (report (assoc ok :ports @host-ports))]
                (text (budget/render-string r (:format ok))))))
    (catch Throwable t
      (text (str "project resume failed: " (ex-message t)) true))))

(defn- live-handler
  "Looks `handle-resume` up per call, so an in-place reload of this
   namespace is live without contributing again."
  [params]
  ((ns-resolve (the-ns 'hive-agent.resume.tool) 'handle-resume) params))

(def contribution
  "The `project resume` leaf as a hive-addon command contribution."
  {verb {:handler     live-handler
         :params      params
         :summary     "what a coordinator needs to resume its swarm after a restart"
         :description (str "Resume read for one coordinator: orphaned lings with their resume "
                           "calls, running, ended, cards, branches, waiting, residue, within a "
                           "character budget. resume parent=<coordinator id> [plan=<id>] "
                           "[budget=9000] [format=text|edn]. Sections a host cannot read are "
                           "listed under unavailable.")}})

(defn contribute!
  "Contribute `project resume`. Returns the contributed names; nil (never
   a throw) when the host registry refuses."
  []
  (try (addon-cmds/contribute! target-tool owner contribution)
       (catch Throwable _ nil)))

(defn retract!
  "Withdraw everything this namespace contributed, and clear the section
   registry, the in-flight atom and the host ports (the addon's shutdown)."
  []
  (try (addon-cmds/retract-all! owner) (catch Throwable _ nil))
  (sections/clear!)
  (run/clear-in-flight!)
  (set-ports! nil))
