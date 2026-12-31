;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.budget.llm-judge
  "The :llm judge: a SECOND agent decides whether a ling earns more turns.

   Registers `budget/adjudicate :llm`. The judge reads the request (reason,
   claimed progress), the budget so far (grants, extensions, hard cap) and a
   transcript tail when the run offers one (`:context-fn` on the budget), and
   answers with a JSON verdict. Anything that goes wrong (no provider, a
   malformed answer, an exception) is folded to the :policy rule chain by
   `budget/safe-adjudicate`, so a broken judge never kills a run.

   JVM only: needs an ILLMProvider. The provider is `:judge-provider` on the
   budget when the caller injected one, else the process LLMRouter.

   Stratification:
     L1  judge-messages, parse-verdict          pure
     L2  ask!                                    one provider call
     L3  adjudicate :llm                         compose"
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.budget :as budget]
            [hive-dsl.adt :as adt]
            [taoensso.timbre :as log]))

;; =============================================================================
;; L1: pure
;; =============================================================================

(def ^:private max-tail-chars 6000)

(defn- render-tail
  "The transcript tail as the judge reads it, bounded. Entries are either
   chat messages {:role :content} or bb-agentic's {:turn :response}."
  [tail]
  (let [line (fn [m]
               (let [label (or (:role m) (some->> (:turn m) (str "turn ")) "?")
                     body  (or (:content m)
                               (some-> (:response m) (select-keys [:content :tool_calls :error]) pr-str)
                               "")
                     body  (str body)]
                 (str "[" label "] " (subs body 0 (min 700 (count body))))))
        s (str/join "\n" (map line tail))]
    (if (> (count s) max-tail-chars)
      (str "..." (subs s (- (count s) max-tail-chars)))
      s)))

(defn judge-messages
  "The chat messages for one adjudication. Pure."
  [budget request]
  (let [summary (budget/summary budget)
        tail    (:transcript-tail request)]
    [{:role "system"
      :content (str "You are the turn-budget judge for an autonomous coding agent. "
                    "The agent's run has a lease of turns; it is asking for more, or it ran out. "
                    "Grant more turns ONLY when the transcript shows real progress toward the task "
                    "and a credible plan for the remaining work. Deny when the agent is looping, "
                    "sidetracked, repeating failed attempts, or done in all but name. "
                    "Answer with ONE JSON object and nothing else: "
                    "{\"grant\": true|false, \"turns\": <integer>, \"rationale\": \"<one sentence>\"}. "
                    "Never grant more than " (or (budget/headroom budget) "unbounded") " turns.")}
     {:role "user"
      :content (str "## Request\n"
                    "- source: " (name (or (:source request) :agent)) "\n"
                    "- turns asked: " (:turns request) "\n"
                    "- reason: " (or (not-empty (str (:reason request))) "(none given)") "\n"
                    "- progress claimed: " (or (not-empty (str (:progress request))) "(none given)") "\n"
                    "\n## Budget so far\n"
                    "- initial " (:initial summary) ", granted " (:granted summary)
                    ", used " (:used summary) ", hard cap " (or (:hard-cap summary) "none") "\n"
                    "- extensions: " (pr-str (:extensions summary)) "\n"
                    (when (seq tail)
                      (str "\n## Transcript tail\n" (render-tail tail) "\n"))
                    (when-let [lc (not-empty (str (:last-content request)))]
                      (str "\n## Last assistant text\n" (subs lc 0 (min 1500 (count lc))) "\n")))}]))

(defn- first-json-object
  "The first {...} object in `text`, or nil."
  [text]
  (when-let [s (some-> text str (str/index-of "{"))]
    (loop [i s depth 0]
      (when (< i (count text))
        (let [c (nth text i)
              depth (case c \{ (inc depth) \} (dec depth) depth)]
          (if (and (= c \}) (zero? depth))
            (subs text s (inc i))
            (recur (inc i) depth)))))))

(defn parse-verdict
  "Project the judge's text into a BudgetVerdict, or nil when it is not one.
   Pure. The grant is clamped to the hard cap by budget/record later."
  [budget text]
  (when-let [obj (some-> (first-json-object text)
                         (as-> s (try (json/read-str s :key-fn keyword)
                                      (catch Exception _ nil))))]
    (let [grant?    (true? (:grant obj))
          turns     (let [t (:turns obj)]
                      (cond (integer? t) (long t)
                            (number? t)  (long t)
                            (string? t)  (or (parse-long (str/trim t)) 0)
                            :else        0))
          rationale (str (or (not-empty (str (:rationale obj))) "no rationale given"))]
      (if (and grant? (pos? turns))
        (adt/make-variant :BudgetVerdict :verdict/granted
                          {:judge :llm :turns turns :rationale rationale})
        (adt/make-variant :BudgetVerdict :verdict/denied
                          {:judge :llm :rationale (if grant?
                                                    (str rationale " (granted zero turns)")
                                                    rationale)})))))

;; =============================================================================
;; L2: one provider call
;; =============================================================================

(defn- resolve-provider
  [budget]
  (or (:judge-provider budget)
      (when-let [start! (requiring-resolve 'hive-agent.init/start-llm-router!)]
        (start!))))

(defn ask!
  "One chat call to the judge's provider. Returns the answer text, or throws."
  [provider budget messages]
  (let [params (cond-> {:messages messages :max_tokens 300 :temperature 0}
                 (:judge-model budget) (assoc :model (:judge-model budget)))
        resp   (proto/chat-completion provider params)]
    (str (or (:content resp)
             (get-in resp [:choices 0 :message :content])
             ""))))

;; =============================================================================
;; L3: the judge
;; =============================================================================

(defmethod budget/adjudicate :llm
  [budget request]
  (let [provider (resolve-provider budget)]
    (when-not provider
      (throw (ex-info "llm judge: no provider (set :judge-provider or start the LLMRouter)" {})))
    (let [request  (cond-> request
                     (and (nil? (:transcript-tail request)) (fn? (:context-fn budget)))
                     (merge (try ((:context-fn budget)) (catch Throwable _ {}))))
          text     (ask! provider budget (judge-messages budget request))
          verdict  (parse-verdict budget text)]
      (log/info "[budget] llm judge answered" {:source (:source request)
                                                :verdict (:adt/variant verdict)
                                                :turns (:turns verdict)})
      (or verdict
          (throw (ex-info "llm judge answered without a JSON verdict"
                          {:text (subs text 0 (min 300 (count text)))}))))))
