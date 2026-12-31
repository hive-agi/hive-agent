;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.pack.ends
  "How one ling ended, from what each source recorded, and whether it runs.

   Three sources report an end:
     :sense  what the sixth-sense log heard, with its time. The log is bounded.
     :run    the finished run (hive-agent.loop.finished-runs). It has no time,
             but it is the end of the run it names.
     :beat   a kill noted in the pulse. For a ling that holds no turn lease it
             is the only trace of the kill.
   The newest end decides, so an error that a completion followed is not the end
   of that run, and an older run of the same name does not speak for the new one.

   Pure."
  (:require [clojure.string :as str]
            [hive-agent.loop.exit-signal :as exit-signal]
            [hive-agent.sixth-sense.pulse :as pulse]
            [malli.core :as m]))

(def outcomes
  "The groups a child can be in, in the order the text lists them."
  [:failed :killed :truncated :never-started :unknown :parked :running :completed])

(def ^:private severity
  "Which of two ends of the same moment decides: the higher."
  {:failed 6 :killed 5 :truncated 4 :unknown 3 :parked 2 :completed 1 :never-started 0})

(def ^:private class->outcome
  {:sense/completed     :completed
   :sense/truncated     :truncated
   :sense/error         :failed
   :sense/context-death :failed
   :sense/parked        :parked
   :sense/never-started :never-started})

(def ^:private event->outcome
  "The terminal events of hive-agent.loop.exit-signal as groups."
  {:completed     :completed
   :truncated     :truncated
   :error         :failed
   :context-death :failed
   :aborted       :killed
   :parked        :parked})

(defn present [m]
  (into {} (remove (comp nil? val)) m))

(defn- exit-turns
  "The turns the loop's own exit line reports, or nil. Other text is not read:
   a ling may write anything."
  [text]
  (some->> text
           (re-find #"^(?:SUSPECT [^:]*: )?bb-ling exit\b.*?\bturns=(\d+)")
           second
           parse-long))

(defn sense-end
  "The end `sense` reports, or nil when it ends nothing. A terminal class nobody
   mapped to a group is an :unknown end."
  [{:sense/keys [class terminal? text at detail]}]
  (when (or terminal? (= :sense/never-started class))
    (present {:source      :sense
              :outcome     (get class->outcome class :unknown)
              :termination (:termination detail)
              :error-type  (:error/type detail)
              :awaiter-id  (:awaiter-id detail)
              :suspect     (:suspect detail)
              :run-id      (:run-id detail)
              :turns       (or (:turns detail) (exit-turns text))
              :text        (not-empty (str/trim (str text)))
              :at          at})))

(defn run-end
  "The end a finished `run` records. A record that names no termination says that
   the run ended, not how: :unknown."
  [{:keys [termination killed-by awaiter-id run-id ended-at] :as run}]
  (present {:source      :run
            :outcome     (if termination
                           (get event->outcome (exit-signal/exit-event run) :unknown)
                           :unknown)
            :termination termination
            :error-type  (:error/type run)
            :killed-by   killed-by
            :awaiter-id  awaiter-id
            :run-id      run-id
            :at          ended-at}))

(defn beat-end
  "The kill `beat` notes, or nil. Every other end of a beat is a sense too."
  [{:beat/keys [end state run at]}]
  (when (and (= :ended state) (= :aborted end))
    (present {:source :beat :outcome :killed :run-id run :at at})))

(defn- suspicion
  "What makes the completion that closes `ends` suspect, or nil. A finished run
   does not say it, so it is asked of the senses of that run; when none names the
   run, of the end just before, if that one names no run either."
  [ends]
  (let [{:keys [outcome run-id suspect]} (peek ends)
        before (rseq (pop ends))
        own    (when run-id (filter #(= run-id (:run-id %)) before))]
    (when (= :completed outcome)
      (or suspect
          (some :suspect own)
          (when (and (= :run (:source (peek ends))) (empty? own))
            (let [{:keys [run-id suspect]} (first before)]
              (when (nil? run-id) suspect)))))))

(defn- time-of
  "When `end` was, given when each run was `heard` last. A finished run that went
   well stands at its own time, so whatever was heard later beats it, and one
   without a time is the oldest. One that went wrong closes its run: it stands no
   earlier than the last end heard of it, and without any time it is the newest."
  [heard {:keys [source at run-id outcome]}]
  (let [own (when (= :run source) (get heard run-id))]
    (cond
      (#{:completed :parked} outcome) (or at 0)
      (or at own)                     (max (or at 0) (or own 0))
      :else                           Long/MAX_VALUE)))

(defn in-order
  "`ends`, oldest first, by `time-of`; of two at the same moment the finished run
   is the later one, then the worse one. The last one carries the `suspicion` of
   its run."
  [ends]
  (let [heard  (reduce (fn [m {:keys [run-id at]}]
                         (if (and run-id at) (update m run-id (fnil max at) at) m))
                       {} ends)
        sorted (vec (sort-by (juxt #(time-of heard %) #(= :run (:source %)) (comp severity :outcome)) ends))]
    (if-let [suspect (when (seq sorted) (suspicion sorted))]
      (assoc-in sorted [(dec (count sorted)) :suspect] suspect)
      sorted)))

(defn- own-words
  "`text` without what the host wrote around it: the SUSPECT mark goes, and of
   an exit line only the error at its end stays. nil when nothing is left."
  [text]
  (let [text (str/replace text #"^SUSPECT [^:]*: " "")]
    (if (some #(str/starts-with? text %) ["bb-ling exit" "Completed turns="])
      (second (re-find #"(?s)(?:tool-calls=\d+|termination=\S+|run=\S+|\(resumable\)) — (.+)$" text))
      text)))

(def ^:private host-copy-re
  "How the host opens its own, shortened copy of what a ling said last."
  #"^Agent \S+ (?:completed|failed): ")

(defn said
  "What the ling said about the last of its `ends`, or nil: the newest words of
   that outcome since another run ended. The copy the host makes is cut, so it
   is used only when the ling itself said nothing."
  [ends]
  (let [{:keys [outcome run-id]} (peek ends)
        other-run? #(and (:run-id %) (not= run-id (:run-id %)))
        words      (->> (rseq ends)
                        (take-while (complement other-run?))
                        (filter #(= outcome (:outcome %)))
                        (keep #(some-> (:text %) own-words)))]
    (or (first (remove #(re-find host-copy-re %) words))
        (some-> (first words) (str/replace-first host-copy-re "")))))

(def ^:private needs-somebody
  "Beat states of a ling that waits for an answer: no words of a run that is over."
  #{:ask :blocked})

(defn- of-ended-run
  "What words of a run that `end` closed say: nothing, unless the ling had
   completed and then asks for somebody."
  [{:beat/keys [state]} end]
  (when (and (= :completed (:outcome end)) (needs-somebody state))
    :unclear))

(defn- of-unended-run
  "What words after `end` say when no end names their run. They are of another run
   when both runs are named, or when `end` is of a ling that never started. After
   a park they are late: a parked run goes on under a new name."
  [{:beat/keys [run]} {:keys [run-id outcome]}]
  (cond
    (and run run-id)            :run
    (= :never-started outcome)  :run
    (not= :parked outcome)      :unclear))

(defn news
  "What `beat` says that `ends`, oldest first, do not: nil for nothing, :run when
   the ling runs or ran again after the last of them, :unclear when it was heard
   after that end and the two do not agree or nothing tells whose words they were.
   A start heard after the last end opens a new run."
  [{:beat/keys [state at run started] :as beat} ends]
  (let [end   (peek ends)
        ended (transduce (keep :at) max 0 ends)]
    (when (and beat (not= :ended state))
      (cond
        (nil? end)                          :run
        (< ended (or started 0))            :run
        (<= at ended)                       nil
        (some #{run} (keep :run-id ends))   (of-ended-run beat end)
        :else                               (of-unended-run beat end)))))

(defn beating?
  "Does `beat` show a ling at work at `now`: a run of its own (`news`), heard not
   too long ago?"
  [{:beat/keys [at] :as beat} ends now]
  (and (= :run (news beat ends))
       (<= (- now at) pulse/default-ttl-ms)))

(def Outcome (into [:enum] outcomes))

(def Turns [:int {:min 0}])

(def End
  [:map
   [:source [:enum :sense :run :beat]]
   [:outcome Outcome]
   [:at {:optional true} :int]
   [:turns {:optional true} Turns]])

(m/=> sense-end [:=> [:cat :map] [:maybe End]])
(m/=> run-end [:=> [:cat :map] End])
(m/=> beat-end [:=> [:cat [:maybe :map]] [:maybe End]])
(m/=> in-order [:=> [:cat [:maybe [:sequential End]]] [:vector End]])
