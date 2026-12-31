;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.budget.hivemind-judge
  "The :hivemind judge: the SWARM decides whether a ling earns more turns.

   Registers `budget/adjudicate :hivemind`. Where the :llm judge asks a second
   model in private, this one puts the question on the hivemind conversation
   protocol and parks until somebody answers: a coordinator, a human at the
   console, or a peer ling holding context this run does not have.

   Transport is INJECTED, not imported. The budget carries `:ask-fn`, a
   (fn [envelope] ...) that puts the :conversation/ask envelope on whatever
   bus this deployment runs. This namespace owns correlation and parking
   (`conversation/register-ask!` + `await-response!`); it owns no transport,
   so it works local-first and over NATS without knowing which it got.
   The envelope reaches it with the park's :timeout-ms. On a hive-mcp host
   the spawn factories inject it from hive-agent.loop.budget.ask-port, which
   makes the question a host hivemind ask: sixth-sense hears it with the
   ling's parent and project, and `swarm ss reply` answers it.

   Silence is a DENIAL, not a grant. A timeout, a missing :ask-fn and a
   garbled answer all return no verdict, which `budget/safe-adjudicate` folds
   into the :policy chain. On an exhausted run the policy chain denies, so a
   swarm that has stopped listening cannot spend turns by failing to object.

   Hiveminds coordinate through it. :judge-to is one hivemind id or an
   ordered list of them: a silent one passes the question to the next, and
   an answer of `defer <id>` hands it to that peer, carrying :deferred-by so
   the peer reads who passed it on (`consult`, bounded by `max-hops`). The
   :vitals judge sends stuck and unclear runs here, so the answer grammar
   names the higher-level moves too: `kill` (deny, and report now), `respawn`
   (a handover and a fresh run on the same model), `escalate <model>`, `split`
   (a small grant and the order to hand the work out).

   A plea (hive-agent.loop.budget.plead) walks the same chain without parking
   the run; a run that ran out with one open waits here for its answer.

   JVM only: parks a thread on core.async/alt!!.

   Stratification:
     L1  question-text, parse-answer, answer->verdict   pure
     L2  ask!                                            register + dispatch + park
     L3  adjudicate :hivemind                            compose"
  (:require [clojure.string :as str]
            [hive-agent.loop.budget :as budget]
            [hive-agent.loop.time-budget :as tb]
            [hive-agent.loop.vitals :as vitals]
            [hive-agent.swarm.hivemind.conversation :as conv]
            [hive-dsl.adt :as adt]
            [taoensso.timbre :as log]
            [clojure.core.async :as async]
            [hive-agent.loop.budget.plea :as plea]))

;; =============================================================================
;; L1: pure
;; =============================================================================

(def ^:const default-ask-timeout-ms
  "Two minutes. Shorter than the conversation layer's own five, because this
   ask parks a ling mid-run: an unanswered question costs the run its
   remaining wall-clock, so it fails to the policy chain sooner."
  120000)

(def ^:const default-judge-to
  "Who the question goes to when the budget names nobody."
  "coordinator")

(defn- asked-text
  "What `request` asks for, in words: turns, minutes, or both."
  [{:keys [turns minutes]}]
  (let [time? (pos? (long (or minutes 0)))]
    (str (when-not (and time? (zero? (long (or turns 0)))) (str turns " more turns"))
         (when (and time? (pos? (long (or turns 0)))) " and ")
         (when time? (str minutes " more minutes")))))

(def ^:const max-headline-reason
  "Longest reason a headline quotes."
  160)

(defn headline
  "`request` in one line, for whoever is told how it was answered. Pure."
  [{:keys [reason] :as request}]
  (let [reason (->> (str/split-lines (str reason))
                    (map str/trim)
                    (remove str/blank?)
                    (str/join " "))]
    (str (asked-text request)
         (when (seq reason)
           (str ": " (subs reason 0 (min (count reason) (long max-headline-reason))))))))

(defn- state-text
  "What the lease stands at: turns, clock, model."
  [budget]
  (let [{:keys [granted used extensions]} (budget/summary budget)]
    (str "Task budget: " used " of " granted " turns used, "
         (count extensions) " extension(s) already recorded"
         (when-let [h (budget/headroom budget)]
           (str ", " h " turns still grantable under the hard cap"))
         (when-let [c (:ceiling budget)] (str "; you may grant up to " c " turns in all"))
         ".\n"
         (when-let [t (:time budget)]
           (str "Clock: " (tb/duration-text (:time/granted-ms t)) " granted, "
                (tb/duration-text (tb/time-left t (budget/now-ms budget))) " left\n"))
         "Model: " (or (:model budget) "unknown") "\n")))

(defn- claim-text
  "What the run asks for and says for itself, and what its vitals say."
  [{:keys [reason progress vitals deferred-by] :as request}]
  (str "Asking for: " (asked-text request) "\n"
       "Reason given: " (or (not-empty (str reason)) "(none)") "\n"
       "Progress claimed: " (or (not-empty (str progress)) "(none)") "\n"
       (when vitals
         (str "Vitals: " (vitals/summarize vitals)
              (when-let [[tool args] (:top-call vitals)]
                (str "\nMost repeated call: " tool " " (subs (str args) 0 (min 200 (count (str args))))
                     " (x" (:top-count vitals) ")"))
              "\n"))
       (when (seq deferred-by)
         (str "Deferred to you by: " (str/join ", " deferred-by) "\n"))))

(def answer-grammar
  "What a supervisor may answer. `parse-answer` reads the leading verb."
  (str "Answer with ONE of:\n"
       "  yes                -- give it what it asks for\n"
       "  grant <n> [<m>m]   -- give it n more turns and m more minutes (either alone is fine)\n"
       "  no | deny          -- nothing more; it ends with a report when what it has is spent\n"
       "  kill               -- it writes its report now and ends\n"
       "  split [<n>]        -- it breaks the work into cards and helpers, with n turns for that\n"
       "  escalate <model>   -- more turns, but on a stronger model\n"
       "  respawn            -- end it with a handover; a fresh run continues on the same model\n"
       "  defer <hivemind>   -- hand this question to another hivemind (coordinator id)\n"
       "Start with the verdict; any reason after `--` is free text and does not "
       "change it. Grant only on evidence of real "
       "progress; escalate instead when the transcript reads as a model that "
       "cannot do this task rather than one that ran short; respawn when the "
       "run is looping on a context it cannot get out of; split when the work "
       "left is larger than one agent should carry."))

(defn question-text
  "The question the swarm reads. Pure.

   States the ask in the terms a decision needs: what was spent, what is
   being claimed as progress, what an answer may say. The answer grammar is
   spelled out because the parser reads only the leading verb."
  [budget request]
  (str "TURN BUDGET REQUEST from a running agent"
       (if (:plea/id request)
         " (a plea: it keeps working on the turns it has while you decide).\n"
         ".\n")
       (state-text budget)
       (claim-text request)
       "\n"
       answer-grammar))

(defn- first-int
  "The first run of digits in `s` as a long, nil when there is none."
  [s]
  (some-> (re-find #"\d+" (str s)) parse-long))

(def ^:private span-re
  "A span of time in an answer: 30m, 30 min, 2h, 1.5 hours."
  #"(\d+(?:\.\d+)?)\s*(h|hr|hrs|hours?|m|min|mins|minutes?)\b")

(defn- first-span
  "The first span of time in `s` as whole minutes, at least one, nil when
   there is none."
  [s]
  (when-let [[_ n unit] (re-find span-re (str s))]
    (let [mins (* (parse-double n) (if (str/starts-with? unit "h") 60 1))]
      (max 1 (Math/round (double mins))))))

(defn- amounts
  "The turns and minutes a verdict clause names, each nil when absent. A
   number with a unit of time is minutes, never turns."
  [head]
  {:turns   (first-int (str/replace (str head) span-re " "))
   :minutes (first-span head)})

(def ^:private leading-verbs
  [[:escalate #"^escalat\w*\b"]
   [:respawn  #"^(?:respawn|restart|fresh)\w*\b"]
   [:split    #"^(?:split|delegate|decompose|divide)\w*\b"]
   [:defer    #"^(?:defer|forward|ask|route)\w*\b"]
   [:kill     #"^(?:stop|kill|killed|abort)\b"]
   [:deny     #"^(?:deny|denied|no|refuse|refused|reject|rejected)\b"]
   [:grant    #"^(?:grant|granted|yes|approve|approved|continue|ok|extend|lend)\b"]])

(defn- head-clause
  "The verdict clause of `t`: the text before the first reason separator."
  [t]
  (first (str/split t #"--|\s-\s|[,;(]|\.(?:\s|$)" 2)))

(defn- parse-string-answer
  "Read a free-text answer into a normalized decision map. Pure.

   The leading verb alone decides; the turn count and model are read from the
   clause before the first separator (`--`, `,`, `;`). Whatever follows is the
   reason and never changes the verdict. Nil when the text does not open with a
   verdict."
  [s]
  (let [t    (str/triml (str/replace (str/lower-case (str s)) #"^[\s\"'`*>]+" ""))
        verb (some (fn [[decision re]] (when (re-find re t) decision)) leading-verbs)
        head (head-clause t)]
    (case verb
      :escalate {:decision  :escalate
                 :model     (second (re-find #"^escalat\w*\s+(?:to\s+)?([a-z][\w.:/\-]*)" head))
                 :turns     (first-int head)
                 :rationale (str s)}
      :respawn  {:decision :respawn :rationale (str s)}
      :defer    {:decision  :defer
                 :to        (second (re-find #"^\w+\s+(?:to\s+)?(\S+)" head))
                 :rationale (str s)}
      :deny     {:decision :deny :rationale (str s)}
      :kill     {:decision :deny :kill? true :rationale (str s)}
      :split    {:decision :split :turns (first-int head) :rationale (str s)}
      :grant    (cond-> {:decision :grant :turns (:turns (amounts head)) :rationale (str s)}
                  (:minutes (amounts head)) (assoc :minutes (:minutes (amounts head))))
      nil)))

(declare parse-answer)

(defn- said
  "The decision map of a structured answer: the fields it names, normalized."
  [decision {:keys [turns grant minutes model escalate rationale reason to]}]
  (let [n (first (filter number? [turns grant]))]
    (cond-> {:decision  decision
             :turns     (some-> n long)
             :model     (or model (when (string? escalate) escalate))
             :rationale (str (or rationale reason ""))}
      (number? minutes) (assoc :minutes (long minutes))
      (some? to)        (assoc :to (str to)))))

(defn- parse-map-answer
  "Read the structured shape a programmatic responder sends. Pure."
  [{:keys [timeout decision grant turns minutes deny denied escalate model] :as answer}]
  (cond
    timeout                                nil
    (some? decision)                       (said (keyword decision) answer)
    (or escalate model)                    (said :escalate answer)
    (or deny denied)                       (said :deny answer)
    (some number? [grant turns minutes])   (said :grant answer)
    :else                                  (parse-answer (:answer answer))))

(defn parse-answer
  "Normalize whatever came back into {:decision :turns :model :rationale},
   or nil when nothing usable did. Pure.

   Accepts the structured shape a programmatic responder sends and the free
   text a human types, because both reach the same promise-chan."
  [answer]
  (cond
    (string? answer) (parse-string-answer answer)
    (map? answer)    (parse-map-answer answer)
    :else            nil))

(def split-turns
  "Turns a `split` answer without a number gives: enough to write the cards,
   spawn the helpers and collect them."
  25)

(defn- not-empty-long
  "`n` as a long when it is positive, else nil."
  [n]
  (let [n (long (or n 0))] (when (pos? n) n)))

(defn- wanted-turns
  "Turns a decision asks the lease for: the number it names, else its default."
  [budget request {:keys [decision turns minutes]}]
  (cond
    (some? turns)                         turns
    (= :split decision)                   split-turns
    (and (some? minutes) (:time budget))  0
    :else                                 (or (:turns request) (:initial budget) 1)))

(defn- ceiling [budget] (or (:ceiling budget) (:hard-cap budget)))

(defn- asked-minutes
  "The minutes the decision `parsed` stands for on a run with a clock: those it
   names, or for an answer that names neither amount those `request` asked for;
   nil when that is none."
  [budget request {:keys [turns minutes]}]
  (when (:time budget)
    (not-empty-long (if (or turns minutes) minutes (:minutes request)))))

(defn- measure-minutes
  "{:minutes n-or-nil :short text-or-nil :late text-or-nil}: what of the `named`
   minutes the clock takes at `now`, up to its ceiling. A yes without minutes
   that lands after the deadline gives a few (`budget/late-minutes`)."
  [budget named now]
  (if named
    (let [n (or (budget/grantable-minutes budget named now) 0)]
      {:minutes (not-empty-long n)
       :short   (when (< n named) (str " (" n " of " named " minutes, the clock's ceiling)"))})
    (let [n (budget/late-minutes budget now)]
      {:minutes n
       :late    (when n (str " (your clock had run out, so " n " minutes come with it)"))})))

(defn- measure
  "What the decision `parsed` really gives on `budget`: {:asked turns :grant
   supervisor-grant :minutes n-or-nil :why text :late text-or-nil}. An answer
   that names neither amount gives what was asked."
  [budget request {:keys [rationale] :as parsed}]
  (let [named (asked-minutes budget request parsed)
        {:keys [minutes short late]} (measure-minutes budget named (:now request 0))
        asked (max (if named 0 1) (long (wanted-turns budget request parsed)))
        grant (budget/supervisor-grant budget asked)
        added (long (:turns grant))]
    {:asked   asked
     :grant   grant
     :minutes minutes
     :late    late
     :why     (str (or (not-empty (str rationale)) "the swarm answered")
                   (when (< added asked)
                     (str " (granted " added " of " asked ", clamped to the lease ceiling "
                          (ceiling budget) ")"))
                   short)}))

(defn- denied [why]
  (adt/make-variant :BudgetVerdict :verdict/denied {:judge :hivemind :rationale why}))

(defn- granted
  "The grant a `measure` found, with `fields` over it."
  [{:keys [grant minutes why late]} fields]
  (adt/make-variant :BudgetVerdict :verdict/granted
                    (cond-> (merge grant {:judge :hivemind :rationale why} fields)
                      minutes (assoc :minutes minutes)
                      late    (update :rationale str late))))

(defn- onto-model
  "An escalation onto `model`: a fresh run continues from a handover."
  [budget {:keys [asked]} model why]
  (adt/make-variant :BudgetVerdict :verdict/escalate
                    {:judge :hivemind :turns (budget/clamp-grant budget asked)
                     :model model :rationale why}))

(defn answer->verdict
  "Turn a normalized decision into a BudgetVerdict, or nil to fall through to
   the policy chain. Pure.

   A supervisor's yes is a yes: a grant of n gives n turns, fewer than asked
   included, and grows the lease's own bounds to fit, up to the :ceiling
   (`budget/supervisor-grant`). Only a grant the ceiling leaves no room for is
   a denial, and it names the moves that are left. A bare yes gives what was
   asked; an answer that names only minutes gives no turns. Minutes count only
   for a run with a clock. A split is a small grant that tells the run to hand
   its work out. An escalation with no reachable model is downgraded to a
   plain grant. A respawn is an escalation onto the SAME model; with no model
   on record the spawner could not tell what to start, so the run ends with
   its report and the hivemind respawns it by hand."
  [budget request parsed]
  (when-let [{:keys [decision model rationale kill?]} parsed]
    (let [{:keys [why grant minutes] :as measured} (measure budget request parsed)]
      (case decision
        :deny     (cond-> (denied why) kill? (assoc :verdict/kill? true))
        :split    (granted measured {:verdict/split? true})
        :escalate (if-let [to (or (not-empty (str model)) (budget/next-model budget))]
                    (onto-model budget measured to why)
                    (granted measured {:rationale (str why " (no model to escalate to; granted instead)")}))
        :respawn  (if-let [same (not-empty (str (:model budget)))]
                    (onto-model budget measured same (str "respawn: " why))
                    (denied (str "respawn (no model on record; ends with a report): " why)))
        :grant    (if (or minutes (pos? (long (:turns grant))))
                    (granted measured {})
                    (denied (str "lease ceiling reached (" (ceiling budget)
                                 " turns), so a grant adds nothing: the work goes on in "
                                 "smaller cards or a fresh run; " why)))
        nil))))

;; =============================================================================
;; L2: the one effect
;; =============================================================================

(defn ask!
  "Put the question on the bus and park for an answer. Returns the raw answer,
   or nil when there is no transport or nobody answered in time.

   Parks on the promise-chan HELD FROM REGISTRATION (`conversation/build-ask!`),
   not on a second lookup by ask-id. `deliver-response!` clears the correlation
   entry as it delivers, so `await-response!` called afterwards finds nothing
   and reports :no-such-ask. Any responder quick enough to answer between
   registering and parking would have had its answer dropped and the run denied
   on a timeout that never happened. That responder is not hypothetical: an
   in-process coordinator answers inline, which is the local-first case this
   protocol exists to serve.

   The envelope carries a :closed-chan, closed when this park ends however it
   ends, so the port drops its host entry with it: an ask nobody waits on any
   more must not be offered to a supervisor."
  [budget request]
  (when-let [ask-fn (:ask-fn budget)]
    (let [{:keys [envelope ask-id response-chan]}
          (conv/build-ask!
           {:from     (str (or (:judge-from budget) "budget-judge"))
            :to       (str (or (:judge-to budget) default-judge-to))
            :question (question-text budget request)
            :data     {:kind    :budget/turn-request
                       :headline (headline request)
                       :request (cond-> (select-keys request [:turns :minutes :reason :progress :source :turn
                                                              :deferred-by])
                                  (:plea/id request) (assoc :plea-id (:plea/id request))
                                  (:vitals request) (assoc :vitals (dissoc (:vitals request) :top-call)))
                       :budget  (budget/summary budget)}})
          timeout-ms  (long (or (:ask-timeout-ms budget) default-ask-timeout-ms))
          closed-chan (async/chan)]
      (try
        ;; the timeout rides along so the port's host entry expires with this park
        (ask-fn (assoc envelope :timeout-ms timeout-ms :closed-chan closed-chan))
        (async/alt!! response-chan ([v] v)
                     (async/timeout timeout-ms) nil)
        (catch Throwable t
          (log/warn t "[hivemind-judge] ask failed; falling back to policy")
          nil)
        (finally
          (async/close! closed-chan)
          (conv/cancel-ask! ask-id))))))

;; =============================================================================
;; L3: registration
;; =============================================================================

(def ^:const max-hops
  "How many hiveminds one budget question may visit, deferrals included,
   before it falls through to the policy chain. Each hop can park the run
   for a whole :ask-timeout-ms, so the chain is short."
  4)

(defn judges
  "The hiveminds a question goes to, in order: :judge-to as one id or a
   sequence of ids (the first is asked first; a silent one passes the
   question to the next), default the coordinator. Pure."
  [budget]
  (let [t (:judge-to budget)]
    (->> (cond (sequential? t) t (some? t) [t] :else [default-judge-to])
         (map str)
         (remove str/blank?)
         distinct
         vec)))

(defn- ask-one
  "Ask the hivemind `to` and normalize the answer. Nil on silence."
  [budget request to]
  (parse-answer (ask! (assoc budget :judge-to to) request)))

(defn consult
  "Walk the hivemind chain for `request`. Returns
   {:parsed decision-or-nil :by id-or-nil :visited [id ...]}.

   Hiveminds coordinate here: a silent one passes the question to the next
   in :judge-to, and `defer <id>` hands it to the named peer next, with the
   ids already asked carried as :deferred-by so the peer reads who sent it.
   A deferral back to a hivemind already asked is skipped, so two
   coordinators cannot bounce a question forever."
  ([budget request] (consult budget request ask-one))
  ([budget request ask-fn]
   (loop [queue (judges budget) visited []]
     (let [to (first queue)]
       (cond
         (or (nil? to) (>= (count visited) max-hops))
         {:parsed nil :by nil :visited visited}

         (some #{to} visited)
         (recur (rest queue) visited)

         :else
         (let [parsed  (ask-fn budget (cond-> request (seq visited) (assoc :deferred-by visited)) to)
               visited (conj visited to)]
           (cond
             (nil? parsed)                  (recur (rest queue) visited)
             (= :defer (:decision parsed))  (recur (cond->> (rest queue)
                                                     (not-empty (:to parsed)) (cons (:to parsed)))
                                                   visited)
             :else                          {:parsed parsed :by to :visited visited})))))))

(defn- settled-plea-verdict
  "The verdict of the plea open on `budget`, waited for while it lives
   (`tb/plea-wait-ms`), marked as recorded already. Nil when it lapsed or was
   taken back."
  [budget]
  (some-> (deref (:plea/settled (:plea budget))
                 (tb/plea-wait-ms (:time budget) (plea/life-left budget (tb/system-clock))
                                  (budget/now-ms budget))
                 nil)
          (assoc :verdict/settled? true)))

(defn consulted-verdict
  "The verdict of what `consult` returned for `request` on `budget`, naming
   the answering hivemind when it is not the one first asked. Nil on silence.
   Pure."
  [budget request {:keys [parsed by]}]
  (when-let [v (answer->verdict budget request parsed)]
    (cond-> v
      (and by (not= by (first (judges budget))))
      (update :rationale #(str by ": " %)))))

(defmethod budget/adjudicate :hivemind
  [budget request]
  ;; A run that ran out with a plea open has asked already: it waits for that
  ;; answer instead of putting a second question to the same supervisor.
  (if (plea/open? budget)
    (settled-plea-verdict budget)
    (let [answer (consult budget request)]
      ;; the answer counts from when it came, not from when it was asked for
      (consulted-verdict budget (assoc request :now (budget/now-ms budget)) answer))))
