;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.chat-point
  "A ling's conversation as a durable, branchable value.

   Before this namespace the history a ling sent to its model lived in one
   closure atom inside `bb-provider/provider->llm-fn`. A run that exhausted
   its lease took that history with it: the transcript store keeps a lossy
   projection (content capped at 10k chars, no `tool_call_id`), which is fine
   for reading and useless for continuing. So a budget, however flexible,
   was still a wall: past it the work could only be started over.

   Here a run's messages are recorded LOSSLESSLY, one entry per message, and
   a run may name a PARENT point. That is the whole model, and it is git's:

     Run       {:run/id str :run/parent ChatPoint|nil :run/task str :run/meta map}
     Message   {:seq long :turn long :message <provider message, verbatim>}
     ChatPoint {:run-id str :seq long :turn long}

   `:seq` is the message's position in the LINEAGE, not in its own run: a
   child's first message follows its parent's cut, so a ChatPoint names one
   position in one conversation however many branches lie beneath it.

     resume  = a child run cut at the parent's tip
     branch  = a child run cut at any earlier point, optionally with a new
               user message in place of what followed
     replay  = the recorded lineage fed back through the real kernel by a
               scripted provider, with the recorded tool results standing in
               for the tools, so no model and no tool runs

   Nothing is ever rewritten. A store appends; a branch is a new run. What
   does go away is WHOLE runs: a retention pass (`prunable-run-ids`) drops
   runs idle past a cutoff that no kept run descends from, so the store's
   size tracks recent work instead of every run ever made.

   bb-runtime clean: no host, no datahike here, and malli only for the
   JVM-only contracts at the end."
  (:require [clojure.string :as str]
            #?@(:bb [] :clj [[malli.core :as m]])))

;; =============================================================================
;; L0: the store port
;; =============================================================================

(defprotocol IChatPointStore
  "Append-only storage of runs and their messages."
  (put-run! [store run]
    "Record a Run. Idempotent per :run/id; a second put of the same id is
     ignored, because a run's parent must never move.")
  (get-run [store run-id]
    "The Run with this id, or nil.")
  (append-messages! [store run-id messages]
    "Append Message maps to a run. Idempotent per :seq.")
  (run-messages [store run-id]
    "The run's OWN messages, ordered by :seq. Excludes its ancestors'.")
  (list-runs [store]
    "Every Run in the store."))

;; =============================================================================
;; L1: pure calculations
;; =============================================================================

(defn new-run-id
  "A fresh run id."
  []
  (str (random-uuid)))

(defn prunable-run-ids
  "The ids of `runs` a retention pass may delete. Pure.

   A run is KEPT when it was active at or after `cutoff-ms`
   (`last-active-ms` maps run id -> epoch ms; a run absent from it counts as
   active now, so an unstamped run is never pruned on first sight), and so
   is every ANCESTOR of a kept run, because resuming or branching a kept run
   reads its whole lineage. Everything else is prunable."
  [runs last-active-ms cutoff-ms]
  (let [by-id  (into {} (map (juxt :run/id identity)) runs)
        fresh? (fn [id] (>= (long (get last-active-ms id cutoff-ms)) (long cutoff-ms)))
        keep   (loop [todo (filterv fresh? (keys by-id)), kept #{}]
                 (if-let [[id & more] (seq todo)]
                   (if (contains? kept id)
                     (recur (vec more) kept)
                     (let [parent (get-in by-id [id :run/parent :run-id])]
                       (recur (cond-> (vec more) parent (conj parent)) (conj kept id))))
                   kept))]
    (into #{} (remove keep) (keys by-id))))

(defn stamp
  "Number `messages` from `next-seq` on, stamping each with `turn`. Pure."
  [next-seq turn messages]
  (vec (map-indexed (fn [i m] {:seq (+ (long next-seq) i) :turn (long turn) :message m})
                    messages)))

(defn cut
  "The entries of `entries` at or before the point `at`: `{:seq n}` keeps
   seq <= n, `{:turn t}` keeps turn <= t, anything else keeps them all. Pure."
  [entries {:keys [seq turn]}]
  (cond
    (some? seq)  (filterv #(<= (long (:seq %)) (long seq)) entries)
    (some? turn) (filterv #(<= (long (:turn %)) (long turn)) entries)
    :else        (vec entries)))

(defn- tool-call-ids [message]
  (set (keep :id (:tool_calls message))))

(defn- answered?
  "Whether every tool call of the assistant message at index `i` is answered
   by a tool message after it. Falls back to counting when the tool messages
   carry no ids."
  [messages i]
  (let [asst    (nth messages i)
        ids     (tool-call-ids asst)
        results (take-while #(= "tool" (name (or (:role %) "")))
                            (drop (inc i) messages))
        got     (set (keep :tool_call_id results))]
    (if (seq got)
      (every? got ids)
      (>= (count results) (count (:tool_calls asst))))))

(defn consistent-prefix-length
  "How many leading `messages` form a conversation a provider will accept.

   A cut can land between an assistant's tool_calls and their results, and
   Anthropic rejects a tool_use that is not answered. So the prefix ends
   before the LAST unanswered tool-calling assistant message. Pure."
  [messages]
  (let [messages (vec messages)
        bad      (->> (range (count messages))
                      (filter #(seq (:tool_calls (nth messages %))))
                      (remove #(answered? messages %))
                      first)]
    (or bad (count messages))))

(defn consistent-prefix
  "The entries whose messages form an acceptable conversation. Pure."
  [entries]
  (let [entries (vec entries)]
    (subvec entries 0 (consistent-prefix-length (map :message entries)))))

(defn point
  "The ChatPoint of the last entry of `entries` in run `run-id`, nil when
   there are none. Pure."
  [run-id entries]
  (when-let [e (peek (vec entries))]
    {:run-id run-id :seq (:seq e) :turn (:turn e)}))

(defn resume-notice
  "The user message a resumed run starts its new lease with. Pure."
  [{:keys [turn]} {:keys [turns reason]}]
  (str "[RESUMED] This conversation was stopped at turn " turn
       (when-not (str/blank? (str reason)) (str " (" reason ")"))
       " and is now continuing"
       (when turns (str " with a new lease of " turns " turns"))
       ". Pick up where you left off: do not restart work already done,"
       " and post your findings before this lease runs out."))

(defn user-message [content] {:role "user" :content (str content)})

(defn with-prompt-tokens
  "Answer MESSAGE with what the provider counted for the request it answered, N
   tokens. Metadata: it is recorded with the message and never sent to a model.
   MESSAGE itself when nothing was counted. Pure."
  [message n]
  (if (and (number? n) (pos? n))
    (vary-meta message assoc ::prompt-tokens (long n))
    message))

(defn prompt-tokens
  "What the provider counted for the request MESSAGE answered, or nil. Pure."
  [message]
  (::prompt-tokens (meta message)))

(defn message->edn
  "MESSAGE as the EDN text a store keeps. Its counted prompt goes along as EDN
   metadata, so any EDN reader gives back the same message with the count. Pure."
  [message]
  (let [text (pr-str message)]
    (if-let [n (prompt-tokens message)]
      (str "^{" ::prompt-tokens " " n "} " text)
      text)))

;; =============================================================================
;; L2: lineage over a store
;; =============================================================================

(def ^:private max-lineage-depth
  "Guards against a cycle a hand-edited store could hold."
  1000)

(defn lineage
  "The entries of run `run-id`'s whole conversation, ancestors first, up to
   the point `at` (see `cut`; nil means the run's tip).

   A parent contributes exactly its messages up to the child's cut, so two
   branches of one parent share their prefix and differ after it."
  ([store run-id] (lineage store run-id nil))
  ([store run-id at]
   (loop [run-id run-id, at at, suffix [], depth 0]
     (when (> depth max-lineage-depth)
       (throw (ex-info "chat-point lineage too deep (a cycle?)" {:run-id run-id})))
     (let [run (get-run store run-id)]
       (when-not run
         (throw (ex-info "unknown chat-point run" {:run-id run-id})))
       (let [own (into (cut (run-messages store run-id) at) suffix)]
         (if-let [{parent-id :run-id parent-seq :seq} (:run/parent run)]
           (recur parent-id {:seq parent-seq} own (inc depth))
           own))))))

(defn ancestry
  "The Runs from `run-id` up its parent chain, `run-id`'s own run first,
   then its parent, and so on to the root. Stops at the first run the store
   does not hold (a pruned ancestor), so it never throws on a missing run;
   [] when `run-id` is nil or unknown. Guarded against a cycle."
  [store run-id]
  (loop [id run-id, acc [], seen #{}]
    (let [run (when (and id (not (contains? seen id))
                         (< (count acc) max-lineage-depth))
                (get-run store id))]
      (if-not run
        acc
        (recur (get-in run [:run/parent :run-id]) (conj acc run) (conj seen id))))))

(defn history
  "The provider message vector for run `run-id` up to `at`, trimmed to a
   prefix a provider accepts."
  ([store run-id] (history store run-id nil))
  ([store run-id at]
   (mapv :message (consistent-prefix (lineage store run-id at)))))

(defn tip
  "The ChatPoint at the end of run `run-id`'s lineage, nil when empty."
  [store run-id]
  (let [entries (lineage store run-id)]
    (when-let [e (peek entries)]
      {:run-id run-id :seq (:seq e) :turn (:turn e)})))

(defn run-summary
  "A Run flattened for readers: {:run-id :agent-id :project-id :model
   :created :parent-point}, absent fields nil. Pure."
  [run]
  (let [meta (:run/meta run)]
    {:run-id       (:run/id run)
     :agent-id     (:agent-id meta)
     :project-id   (:project-id meta)
     :model        (:model meta)
     :created      (:created meta)
     :parent-point (:run/parent run)}))

(defn ended-message?
  "True when `message` is an assistant reply with no tool call left to
   answer: the run stopped on its own final text. Pure."
  [message]
  (and (= "assistant" (some-> (:role message) name))
       (empty? (:tool_calls message))))

(defn run-summaries
  "Every run in `store` as a `run-summary`, newest :created first."
  [store]
  (->> (list-runs store)
       (map run-summary)
       (sort-by #(or (:created %) 0) >)
       vec))

(defn tip-summary
  "{:seq :turn :ended?} at the end of run `run-id`'s lineage; nil when the
   run is unknown or has no messages."
  [store run-id]
  (when (get-run store run-id)
    (when-let [e (peek (lineage store run-id))]
      {:seq (:seq e) :turn (:turn e) :ended? (ended-message? (:message e))})))

(defn resolve-point
  "The concrete ChatPoint `{:run-id :seq :turn}` that `at` names within run
   `run-id`, after trimming to a consistent prefix, so a branch never starts
   on a dangling tool call. Throws when the run is empty there."
  [store run-id at]
  (let [entries (consistent-prefix (lineage store run-id at))
        e       (peek entries)]
    (when-not e
      (throw (ex-info "no chat point there" {:run-id run-id :at at})))
    {:run-id run-id :seq (:seq e) :turn (:turn e)}))

(defn seed
  "Everything a child run needs to start from a point: the parent point, the
   history to hand the model, the next seq and the turn to continue from.

   opts:
     :run-id  the run to continue from (required)
     :at      {:seq n} | {:turn t} | nil (its tip)
     :prompt  a user message to append (a branch that asks something new)
     :notice? append the resume notice (default: true when no :prompt)
     :turns   the new lease, for the notice
     :reason  why the parent stopped, for the notice"
  [store {:keys [run-id at prompt notice? turns reason]}]
  (let [p        (resolve-point store run-id at)
        base     (history store run-id {:seq (:seq p)})
        notice?  (if (some? notice?) notice? (str/blank? (str prompt)))
        extra    (cond-> []
                   notice?                        (conj (user-message (resume-notice p {:turns turns :reason reason})))
                   (not (str/blank? (str prompt))) (conj (user-message prompt)))]
    {:parent   p
     :history  (into base extra)
     :next-seq (inc (long (:seq p)))
     :turn     (:turn p)
     ;; The appended messages are the child's own first entries.
     :pending  extra}))

;; =============================================================================
;; L3: recording, the writer a live run holds
;; =============================================================================

(defn recorder
  "A `(fn [history turn])` that appends the messages of `history` beyond
   those already recorded to run `run-id`. `history` is the full provider
   history the ling holds; `base` is how many of its leading messages belong
   to the ancestors (the seeded prefix), and `next-seq` the seq the first new
   message takes. Recording failures are returned, never thrown into the loop."
  [store run-id {:keys [base next-seq] :or {base 0 next-seq 0}}]
  (let [recorded* (atom {:count (long base) :seq (long next-seq)})]
    (fn record! [history turn]
      (let [{n :count s :seq} @recorded*
            fresh             (vec (drop n history))]
        (when (seq fresh)
          (try
            (append-messages! store run-id (stamp s turn fresh))
            (reset! recorded* {:count (+ n (count fresh)) :seq (+ s (count fresh))})
            nil
            (catch #?(:clj Throwable :cljs :default) t
              {:error :chat-point/record-failed :message (ex-message t)})))))))

;; =============================================================================
;; Replay
;; =============================================================================

(defn replay-script
  "Split a recorded history into what a scripted provider says and what a
   scripted tool executor returns, in order. Pure.

   {:responses    [assistant-message ...]
    :tool-batches [[tool-message ...] ...]}   ; one batch per tool-calling response"
  [messages]
  (loop [ms (seq messages), responses [], batches []]
    (if-not ms
      {:responses responses :tool-batches batches}
      (let [m (first ms)]
        (if (= "assistant" (name (or (:role m) "")))
          (let [tools (vec (take-while #(= "tool" (name (or (:role %) ""))) (rest ms)))
                more  (drop (inc (count tools)) ms)]
            (recur (seq more)
                   (conj responses (select-keys m [:role :content :tool_calls]))
                   (if (seq (:tool_calls m)) (conj batches tools) batches)))
          (recur (next ms) responses batches))))))

(defn replay-tool-executor
  "A tool executor that answers each call batch with the next recorded batch."
  [tool-batches]
  (let [q (atom (vec tool-batches))]
    (fn [_tool-calls]
      (let [[b] @q]
        (swap! q #(vec (rest %)))
        (vec b)))))

;; =============================================================================
;; In-memory store and the default registry
;; =============================================================================

(defrecord MemoryChatPointStore [state]
  IChatPointStore
  (put-run! [_ run]
    (swap! state update-in [:runs (:run/id run)] #(or % run))
    run)
  (get-run [_ run-id] (get-in @state [:runs run-id]))
  (append-messages! [_ run-id messages]
    (swap! state update-in [:msgs run-id]
           (fn [m] (reduce (fn [acc e] (if (contains? acc (:seq e)) acc (assoc acc (:seq e) e)))
                           (or m (sorted-map)) messages)))
    (count messages))
  (run-messages [_ run-id] (vec (vals (get-in @state [:msgs run-id]))))
  (list-runs [_] (vec (vals (:runs @state)))))

(defn memory-store [] (->MemoryChatPointStore (atom {:runs {} :msgs {}})))

(defonce ^:private default-store* (atom nil))

(defn set-default-store!
  "Install the store lings record to when their spawn names none."
  [store]
  (reset! default-store* store))

(defn default-store
  "The installed default store; an in-memory one when none was installed."
  []
  (or @default-store*
      (swap! default-store* #(or % (memory-store)))))

;; =============================================================================
;; Contracts (JVM only: the bb runtime loads this ns without malli)
;; =============================================================================

#?(:bb nil
   :clj
   (do
     (def Seq [:int {:min 0 :max 100000}])

     (def ToolCall [:map [:id {:optional true} :string]])

     (def Message
       "A provider message, verbatim: role and content, maybe tool traffic."
       [:map
        [:role [:or :string :keyword]]
        [:content {:optional true} [:maybe :string]]
        [:tool_calls {:optional true} [:maybe [:vector ToolCall]]]
        [:tool_call_id {:optional true} :string]])

     (def Entry [:map [:seq Seq] [:turn Seq] [:message Message]])

     (def ChatPoint [:map [:run-id :string] [:seq Seq] [:turn Seq]])

     (def At [:maybe [:map [:seq {:optional true} [:maybe Seq]] [:turn {:optional true} [:maybe Seq]]]])

     (def Run
       [:map
        [:run/id :string]
        ;; a parent point as stored: :turn may be absent on hand-built runs
        [:run/parent {:optional true} [:maybe [:map [:run-id :string] [:seq {:optional true} Seq]]]]
        [:run/task {:optional true} [:maybe :string]]
        [:run/meta {:optional true} [:maybe :map]]])

     (def Store
       "An IChatPointStore. Checked as present, not by satisfies?: a store
        built before a protocol reload still answers every call."
       [:fn {:gen/fmap (fn [_] (memory-store)) :gen/schema :int} some?])

     (def RunSummary
       [:map {:closed true}
        [:run-id :string] [:agent-id :any] [:project-id :any] [:model :any]
        [:created :any] [:parent-point [:maybe [:map [:run-id :string]]]]])

     (def Seed
       [:map {:closed true}
        [:parent ChatPoint] [:history [:vector Message]] [:next-seq :int]
        [:turn Seq] [:pending [:vector Message]]])

     (m/=> new-run-id [:=> [:cat] :string])
     (m/=> prunable-run-ids [:=> [:cat [:sequential Run] [:map-of :string :int] :int] [:set :string]])
     (m/=> stamp [:=> [:cat Seq Seq [:sequential Message]] [:vector Entry]])
     (m/=> cut [:=> [:cat [:sequential Entry] At] [:vector Entry]])
     (m/=> consistent-prefix-length [:=> [:cat [:sequential Message]] [:int {:min 0}]])
     (m/=> consistent-prefix [:=> [:cat [:sequential Entry]] [:vector Entry]])
     (m/=> point [:=> [:cat :string [:sequential Entry]] [:maybe ChatPoint]])
     (m/=> resume-notice [:=> [:cat [:map [:turn {:optional true} :any]]
                                [:map [:turns {:optional true} [:maybe :int]]
                                 [:reason {:optional true} [:maybe :string]]]]
                          [:string {:min 1}]])
     (m/=> user-message [:=> [:cat :any] [:map {:closed true} [:role [:= "user"]] [:content :string]]])
     (m/=> with-prompt-tokens [:=> [:cat :map [:maybe :int]] :map])
     (m/=> prompt-tokens [:=> [:cat [:maybe :map]] [:maybe pos-int?]])
     (m/=> message->edn [:=> [:cat :map] :string])
     (m/=> lineage [:function [:=> [:cat Store :string] [:vector Entry]]
                    [:=> [:cat Store :string At] [:vector Entry]]])
     (m/=> ancestry [:=> [:cat Store [:maybe :string]] [:vector Run]])
     (m/=> history [:function [:=> [:cat Store :string] [:vector Message]]
                    [:=> [:cat Store :string At] [:vector Message]]])
     (m/=> tip [:=> [:cat Store :string] [:maybe ChatPoint]])
     (m/=> run-summary [:=> [:cat Run] RunSummary])
     (m/=> ended-message? [:=> [:cat [:maybe Message]] :boolean])
     (m/=> run-summaries [:=> [:cat Store] [:vector RunSummary]])
     (m/=> tip-summary [:=> [:cat Store :string]
                        [:maybe [:map {:closed true} [:seq Seq] [:turn Seq] [:ended? :boolean]]]])
     (m/=> resolve-point [:=> [:cat Store :string At] ChatPoint])
     (m/=> seed [:=> [:cat Store [:map [:run-id :string] [:at {:optional true} At]
                                  [:prompt {:optional true} [:maybe :string]]
                                  [:notice? {:optional true} [:maybe :boolean]]
                                  [:turns {:optional true} [:maybe :int]]
                                  [:reason {:optional true} [:maybe :string]]]]
                 Seed])
     (m/=> recorder [:=> [:cat Store :string [:map [:base {:optional true} :int] [:next-seq {:optional true} :int]]]
                     fn?])
     (m/=> replay-script [:=> [:cat [:sequential Message]]
                          [:map {:closed true} [:responses [:vector :map]] [:tool-batches [:vector [:vector Message]]]]])
     (m/=> replay-tool-executor [:=> [:cat [:sequential [:sequential Message]]] fn?])
     (m/=> memory-store [:=> [:cat] Store])
     (m/=> set-default-store! [:=> [:cat [:maybe Store]] [:maybe Store]])
     (m/=> default-store [:=> [:cat] Store])))
