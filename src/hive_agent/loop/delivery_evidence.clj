;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.delivery-evidence
  "The port that reads delivery evidence from a ling's cwd, and the one
   effectful step that stamps it on a completed exit payload.

   `IDeliveryEvidence` is the port (DIP): `(evidence port cwd)` ->
   {:branch str :base str :commits-ahead n :dirty? bool} or nil when it
   cannot tell (no cwd, not a git repo, git failed). `git-evidence` is the
   shipped adapter; tests hand a stub. The verdict on the evidence is pure
   (hive-agent.loop.delivery/no-deliverable); `attach` only gathers and
   applies it.

   Stratum: L2 boundary (shells out to git). Never throws."
  (:require [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-agent.loop.delivery :as delivery]
            [taoensso.timbre :as log]))

(defprotocol IDeliveryEvidence
  (evidence [this cwd]
    "{:branch :base :commits-ahead :dirty?} for the git work tree at `cwd`,
     or nil when it cannot be read."))

(def default-bases
  "Refs tried in order as the base commits are counted against: the remote's
   default branch first, then the usual integration branch names."
  ["origin/HEAD" "gitea/HEAD" "origin/staging" "gitea/staging" "staging" "main" "master"])

(defn- git
  "Trimmed stdout of `git args` in `cwd`, or nil on a non-zero exit."
  [cwd & args]
  (let [{:keys [exit out]} (apply sh/sh "git" "-C" (str cwd) args)]
    (when (zero? exit) (str/trim out))))

(defn- resolves? [cwd ref]
  (some? (git cwd "rev-parse" "--verify" "--quiet" (str ref "^{commit}"))))

(defrecord GitEvidence [bases]
  IDeliveryEvidence
  (evidence [_ cwd]
    (try
      (when (and (string? cwd) (not (str/blank? cwd))
                 (= "true" (git cwd "rev-parse" "--is-inside-work-tree")))
        (when-let [base (some #(when (resolves? cwd %) %) bases)]
          (let [ahead  (some-> (git cwd "rev-list" "--count" (str base "..HEAD")) parse-long)
                status (git cwd "status" "--porcelain" "--untracked-files=normal")]
            (when (and ahead (some? status))
              {:dir           (git cwd "rev-parse" "--show-toplevel")
               :branch        (git cwd "rev-parse" "--abbrev-ref" "HEAD")
               :base          base
               :commits-ahead ahead
               :dirty?        (not (str/blank? status))}))))
      (catch Throwable t
        (log/debug t "[delivery] git evidence unreadable" {:cwd cwd})
        nil))))

(defn git-evidence
  "The git adapter of the port, counting against `bases` (default
   `default-bases`)."
  ([] (git-evidence default-bases))
  ([bases] (->GitEvidence bases)))

(defn attach
  "`payload` (a :spawn/completed exit payload) with delivery :evidence
   read from the recorded work trees, or `cwd` when none was recorded, through
   `port` and the :no-deliverable verdict on it (delivery/no-deliverable).
   A payload whose run is not kanban-linked is returned untouched without
   reading anything. Never throws."
  ([port cwd payload] (attach port cwd payload nil))
  ([port cwd payload dirs]
   (if (nil? (:kanban-task-id payload))
     payload
     (let [dirs (or (seq dirs) (when cwd [cwd]))
           found (mapv (fn [dir]
                         (try
                           (some-> (evidence port dir) (assoc :dir dir))
                           (catch Throwable _ nil)))
                       dirs)
           known (vec (keep identity found))
           ev (when (seq known) (if (= 1 (count known)) (first known) known))
           v  (when (every? some? found)
                (delivery/no-deliverable {:termination    (:termination payload)
                                          :kanban-task-id (:kanban-task-id payload)
                                          :evidence       ev}))]
       (cond-> payload
         ev (assoc :evidence ev)
         v  (assoc :suspect (:suspect v)))))))
