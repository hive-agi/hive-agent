(ns hive-agent.loop.context-strategy
  (:require [hive-agent.compression.fsm :as compression]
            [hive-agent.kg.store :as kg-store]
            [hive-agent.loop.io :as io :refer [assistant-message]]
            [hive-agent.llm.output-budget :as output-budget]
            [hive-agent.compress.mask :as mask]
            [malli.core :as m]
            [clojure.string :as str]
            [hive-agent.cost :as cost]))

(declare next-messages-raw next-messages-compressed)

(defn next-messages-raw
  "v0.2.0 strategy: append assistant + tool results to raw history.
   Context grows linearly with each turn."
  [messages response tool-results]
  (let [messages+assistant (conj messages (assistant-message response))]
    (into messages+assistant tool-results)))

(defn next-messages-compressed
  "v0.3.0 strategy: run KG-Compression FSM, return constant-size context.

   Instead of growing the message history, we:
   1. Extract findings from this turn into KG nodes
   2. Store them in the per-agent KG
   3. Reconstruct fresh context from KG (within token budget)

   Arguments:
     store        — atom from kg-store/create-store
     turn         — current turn number
     response     — LLM response map
     tool-results — vector of tool result messages
     raw-messages — current raw message history (for compression stats)
     opts         — {:task, :preset-content, :token-budget}

   Returns {:messages [...] :node-count N ...}"
  [store turn response tool-results raw-messages opts]
  (compression/compress-turn
   store turn response tool-results
   (assoc opts :raw-messages raw-messages)))

;; ===========================================================================
;; v0.4.0 strategy: EPOCH compression
;; ===========================================================================
;;
;; The per-turn strategy above rewrites the whole prompt on every call. Two
;; costs follow, and hive-ccbench measured both on 2026-09-14 against a raw
;; history baseline (acme-go, one planted bug, three replicates):
;;
;;   raw history          23.7k input tokens, 6 turns, 3/3 passed
;;   per-turn KG          77.3k input tokens, 25 turns (the lease), 0/3
;;   per-turn KG + win 5  25.9k input tokens, 7.7 turns, 0/3
;;
;; Compression cost 3.3x the tokens it was supposed to save, because a prompt
;; that is rewritten every turn shares no prefix with the last one: nothing is
;; cacheable, and the summary is not smaller than the six turns it replaced.
;;
;; Epoch compression keeps the accumulation APPEND-ONLY inside a window, so the
;; prefix is stable and cacheable, and pays for one reconstruction at the
;; boundary. Facts are still extracted every turn (that is pure and cheap); only
;; the REBUILD waits for the boundary.

(def default-epoch
  "Policy of the `:turns-or-tokens` trigger, which a run gets when its window is
   unknown: it closes after `:epoch-turns` turns or `:token-ceiling` tokens and
   keeps the last `:tail-keep` messages. The :acon strategy closes on it too."
  {:epoch-turns    8
   :token-ceiling  40000
   :tail-keep      6})

(def pressure-epoch
  "Policy of the `:window-pressure` trigger, which a run gets when its window is
   known or when it names the trigger. It closes when the prompt fills the
   `usable-window`; turns do not count. Shares are of the usable window and are
   starting points, not measured.

   :rebuild-share  most the KG rebuild may take (never above :token-budget)
   :tail-share     raw exchanges kept verbatim; the last one always is
   :carry-share    user messages and earlier notes carried as they are
   :note-share     the note written at this boundary
   :min-reclaim    a compaction that frees less is not worth a new prompt prefix
   :assume-window  the window when the run asks for this trigger but names none;
                   too large for a model with a smaller one, so never a silent
                   default"
  {:rebuild-share 0.25
   :tail-share    0.25
   :carry-share   0.15
   :note-share    0.1
   :min-reclaim   0.15
   :assume-window 128000})

(def epoch-triggers
  "Trigger name -> its default policy."
  {:window-pressure pressure-epoch
   :turns-or-tokens default-epoch})

(declare effective-window)

(defn- implied-trigger
  "The trigger of a run that names none. Naming a key of `default-epoch` selects
   `:turns-or-tokens`. Otherwise pressure needs a window to be measured against:
   one the run's `opts` know, or an `:assume-window` in its `:epoch` map. With
   neither the run stays on `:turns-or-tokens`, because a guessed window that is
   too large lets a small model overflow before the epoch closes."
  [epoch opts]
  (if (and (not-any? #(get epoch %) (keys default-epoch))
           (or (:assume-window epoch) (effective-window opts)))
    :window-pressure
    :turns-or-tokens))

(defn epoch-policy
  "The full policy for a run's `:epoch` map: its values over the defaults of its
   `:trigger`, or of the `implied-trigger` when it names none. `opts` holds the
   run's `:context-window` and `:model-window`. An unknown trigger throws, so a
   typo cannot run as another arm."
  [epoch opts]
  (let [trigger (keyword (or (:trigger epoch) (implied-trigger epoch opts)))]
    (if-let [defaults (epoch-triggers trigger)]
      (merge defaults epoch {:trigger trigger})
      (throw (ex-info (str "unknown epoch trigger: " trigger)
                      {:trigger trigger :known (vec (keys epoch-triggers))})))))

(defn estimate-tokens
  "Rough token count for a message vector. Four characters per token is wrong in
   the third digit and right in the first, which is all a boundary test needs."
  [messages]
  (long (/ (reduce + 0 (map #(count (str (:content %))) messages)) 4)))

(defn effective-window
  "The window a window-fraction trigger divides by, or nil when none is known.

   `:context-window` is the window the run's strategy believes in, `:model-window`
   the model's real one. A cap only narrows: with both set the smaller wins, and
   the model call itself never sees either."
  [{:keys [context-window model-window]}]
  (if (and context-window model-window)
    (min (long context-window) (long model-window))
    (some-> (or context-window model-window) long)))

(defn window-fraction
  "Share of the effective window that `messages` fill, by `estimate-tokens`.
   Nil when no window is known."
  [opts messages]
  (when-let [w (effective-window opts)]
    (/ (double (estimate-tokens messages)) (double w))))

(defn window-pressure?
  "Whether `messages` fill at least `fraction` of the effective window. False when
   no window is known, so a run that declares none never fires a fraction trigger."
  [opts fraction messages]
  (boolean (some-> (window-fraction opts messages) (>= (double fraction)))))

(defn usable-window
  "Tokens a prompt may fill before the reply and a reserve no longer fit: the
   `effective-window` minus `:max-output` minus `:reserve`. Nil when no window is
   known.

   Unset, `:max-output` is what a call asks for by default, at most a fifth of
   the window, and `:reserve` a twentieth. The two together never take more than
   half, so a small artificial window stays usable."
  [{:keys [max-output reserve] :as opts}]
  (when-let [w (effective-window opts)]
    (let [out  (long (or max-output (min output-budget/default-base (quot w 5))))
          kept (long (or reserve (quot w 20)))]
      (- w (min (+ out kept) (quot w 2))))))

(defn window-pressure
  "How full the window is with `used` prompt tokens, or nil when no window is
   known (an unknown window has no state; it is never guessed here). Pure.

   `opts`: `:context-window` / `:model-window` (see `effective-window`), and
   optionally `:max-output` and `:reserve` (see `usable-window`).

   Answers {:used n :window n :usable n :fraction d :fill d :pressed? bool}:
   `:fraction` is used over the whole window, `:fill` used over the usable part,
   and `:pressed?` says the prompt has reached the usable part's end.
   `used-tokens` gives the `used` of a running loop."
  [opts used]
  (when-let [usable (usable-window opts)]
    (let [window (effective-window opts)]
      {:used     used
       :window   window
       :usable   usable
       :fraction (/ (double used) window)
       :fill     (/ (double used) usable)
       :pressed? (>= (long used) (long usable))})))

(defn used-tokens
  "Prompt tokens the NEXT call will carry. Pure.

   The provider counted the last prompt and reply (`:usage` of `response`), tool
   schemas included; only `tool-results` came after it and are estimated. The
   estimate of all `messages` is the floor, and the whole answer when the
   provider gave no usage.

   Cached tokens fill the window like any other and are in the count once: the
   Anthropic adapter adds cache reads and writes to `prompt_tokens`, the
   OpenAI-shaped wires report `cached_tokens` as a part of it, and DeepSeek's
   hit and miss counts are summed by `cost/usage-prompt-tokens` when it stands
   alone. Adding a cache field here would count it twice."
  [messages response tool-results]
  (let [usage   (:usage response)
        prompt  (cost/usage-prompt-tokens usage)
        counted (if (pos? prompt)
                  (+ prompt (long (or (:completion_tokens usage) 0))
                     (mask/messages-tokens tool-results))
                  0)]
    (max counted (mask/messages-tokens messages))))

(def WindowOpts
  "The keys the window functions read; open, since compress-opts carries more."
  [:map
   [:context-window {:optional true} [:maybe [:int {:min 1 :max 100000000}]]]
   [:model-window {:optional true} [:maybe [:int {:min 1 :max 100000000}]]]
   [:max-output {:optional true} [:maybe [:int {:min 0 :max 100000000}]]]
   [:reserve {:optional true} [:maybe [:int {:min 0 :max 100000000}]]]])

(def WindowPressure
  "What `window-pressure` answers when the window is known."
  [:map {:closed true}
   [:used [:int {:min 0}]]
   [:window [:int {:min 1}]]
   [:usable [:int {:min 1}]]
   [:fraction :double]
   [:fill :double]
   [:pressed? :boolean]])

(m/=> usable-window [:=> [:cat WindowOpts] [:maybe [:int {:min 1}]]])

(m/=> window-pressure
  [:=> [:cat WindowOpts [:int {:min 0 :max 1000000000}]] [:maybe WindowPressure]])

(defn pair-safe-tail
  "The last `k` messages, advanced forward past any leading tool results.

   A tool result whose tool_use is no longer in the context is rejected outright
   by the Anthropic and OpenAI wire formats, so a tail that opens with one turns
   the whole run into a 400. Cutting forward to the next non-tool message is the
   cheap way to land on a pair boundary."
  [messages k]
  (->> (take-last k messages)
       (drop-while #(= "tool" (some-> (:role %) name)))
       vec))

(defn boundary?
  "Whether this turn closes an epoch under the `:turns-or-tokens` trigger."
  [{:keys [epoch-turns token-ceiling]} last-boundary turn messages]
  (or (>= (- (long turn) (long (or last-boundary 0))) (long epoch-turns))
      (>= (estimate-tokens messages) (long token-ceiling))))

(defn accumulate!
  "Extract this turn's facts into the KG without rebuilding anything. Pure
   except for the store write, and deliberately run on EVERY turn: a boundary
   that only knew about its own turn would summarise one turn and forget seven."
  [store turn response tool-results]
  (->> {:response response :tool-results tool-results :turn turn}
       (compression/extract-handler nil)
       (compression/store-handler {:kg-store store})))

(defn- rebuild
  "The context reconstructed from the KG for `step`; `overrides` win over the
   run's own options."
  [{:keys [store turn opts]} overrides]
  (-> (select-keys opts [:task :preset-content :token-budget :transcript-store :agent-id
                         :sliding-window-size :todos :todo-store])
      (merge overrides {:kg-store store})
      (compression/reconstruct-handler {:turn turn})
      :reconstructed
      vec))

(defn- close-on-turns
  "The `:turns-or-tokens` trigger: a rebuild and the last `:tail-keep` messages."
  [{:keys [turn messages opts policy] :as step}]
  (if (boundary? policy (some-> (:epoch-state opts) deref :last-boundary) turn messages)
    (let [tail (pair-safe-tail messages (:tail-keep policy))]
      {:messages (into (rebuild step {}) tail) :boundary? true :tail (count tail)})
    {:messages messages :boundary? false :tail 0}))

(defn- step-pressure
  "`window-pressure` of the prompt `step` would send next. A run that names no
   window gets the policy's `:assume-window`, and `:assumed-window? true`."
  [{:keys [messages response tool-results opts policy]}]
  (let [window   (merge (select-keys opts [:context-window :model-window])
                        (select-keys policy [:max-output :reserve]))
        assumed? (nil? (effective-window window))]
    (cond-> (window-pressure (cond-> window assumed? (assoc :model-window (:assume-window policy)))
                             (used-tokens messages response tool-results))
      assumed? (assoc :assumed-window? true))))

(defn- say-assumed-window!
  "Print once per run that its pressure is measured against an assumed window."
  [{:keys [turn opts]} {:keys [assumed-window? window usable]}]
  (when-let [state (and assumed-window? (:epoch-state opts))]
    (let [[before _] (swap-vals! state assoc :assumed-window-said? true)]
      (when-not (:assumed-window-said? before)
        (println (format "[loop] Turn %d | epoch: no window given, assuming %d tokens (closes at %d)"
                         turn window usable))))))

(defn split-at-tail
  "`messages` as {:dropped [...] :tail [...]}, cut between whole exchanges. The
   tail is the newest exchanges within `max-tokens`, and always the last one.

   System messages and the first user message (the task, or the reminder an
   earlier rebuild put in its place) are in neither: a rebuild states them anew."
  [messages max-tokens]
  (let [body    (remove #(= "system" (compression/message-role %)) messages)
        opening (first body)
        groups  (compression/exchanges (if (= "user" (compression/message-role opening))
                                         (rest body)
                                         body))
        sizes   (reductions + (map mask/messages-tokens (rseq groups)))
        n       (max 1 (count (take-while #(<= % max-tokens) sizes)))
        cut     (max 0 (- (count groups) n))]
    {:dropped (into [] cat (subvec groups 0 cut))
     :tail    (into [] cat (subvec groups cut))}))

(defn carried
  "The messages of `dropped` that cross a boundary as they are, in their order:
   what the user said, then earlier compaction notes, the newest first while they
   fit in `max-tokens`."
  [dropped max-tokens]
  (let [said   (filter #(= "user" (compression/message-role (second %)))
                       (map-indexed vector dropped))
        note?  (comp compression/compaction-note? second)
        ranked (concat (reverse (remove note? said)) (reverse (filter note? said)))
        pick   (fn [{:keys [left] :as acc} [_ message :as entry]]
                 (let [size (mask/messages-tokens [message])]
                   (if (<= size left)
                     (-> acc (assoc :left (- left size)) (update :picked conj entry))
                     acc)))]
    (mapv second (sort-by first (:picked (reduce pick {:left max-tokens :picked []} ranked))))))

(defn- written-note
  "The note the policy's `:note-writer` gives for `dropped`, or nil when there is
   no writer, it fails, or its text is blank or over `max-tokens`."
  [writer turn dropped max-tokens]
  (when writer
    (let [text (try (writer {:prompt     compression/checklist-prompt
                             :messages   dropped
                             :max-tokens max-tokens})
                    (catch Exception _ nil))]
      (when-not (str/blank? text)
        (let [note (compression/note-message turn text)]
          (when (compression/fits? note max-tokens) note))))))

(defn- boundary-note
  "The note for `dropped`. Earlier notes in it are never handed to a writer or
   read again: they are carried, not summarised."
  [{:keys [turn policy]} dropped max-tokens]
  (let [notes   (filter compression/compaction-note? dropped)
        history (vec (remove compression/compaction-note? dropped))]
    (or (written-note (:note-writer policy) turn history max-tokens)
        (compression/checklist-note turn history notes max-tokens))))

(defn- close-on-pressure
  "The `:window-pressure` trigger. At the boundary the context becomes the KG
   rebuild, the user messages and notes carried as they are, a note for what is
   dropped, and the newest exchanges verbatim.

   When that would free less than `:min-reclaim` (the pressure comes from tool
   schemas or from the last exchange) the history stays as it is: a rebuild every
   turn would lose the cached prefix and gain nothing. `:note-writer`, a function
   of {:prompt :messages :max-tokens} to text, replaces the extracted checklist."
  [{:keys [messages opts policy] :as step}]
  (let [{:keys [usable pressed?] :as pressure} (step-pressure step)
        open {:messages messages :boundary? false :tail 0 :pressure pressure}]
    (say-assumed-window! step pressure)
    (if-not pressed?
      open
      (let [share (fn [k] (long (* (double (policy k)) usable)))
            {:keys [dropped tail]} (split-at-tail messages (share :tail-share))
            front (into (rebuild step {:token-budget        (min (or (:token-budget opts) 6000)
                                                                 (share :rebuild-share))
                                       ;; the tail already is the raw window
                                       :sliding-window-size 0})
                        (carried dropped (share :carry-share)))
            freed (- (mask/messages-tokens messages)
                     (mask/messages-tokens front) (mask/messages-tokens tail))]
        (if (< freed (share :min-reclaim))
          open
          (let [note (boundary-note step dropped (share :note-share))]
            (assoc open
                   :messages  (-> front (into (when note [note])) (into tail))
                   :boundary? true
                   :tail      (count tail))))))))

(defn next-messages-epoch
  "Epoch strategy: append raw inside the window, reconstruct once at the
   boundary and carry a raw tail across it.

   `opts` carries the usual compression options plus `:epoch-state`, an atom
   holding `{:last-boundary turn}`, and an optional `:epoch` policy map whose
   `:trigger` says when an epoch closes: `:window-pressure` (see
   `close-on-pressure`) or `:turns-or-tokens`. A run that names no trigger gets
   `:window-pressure` when it knows its window (`:context-window` or
   `:model-window`), else `:turns-or-tokens` (see `epoch-policy`).
   `:todos` / `:todo-store` name the TODO list the rebuilt context carries
   verbatim as its [TODO state] block (EPOCH-T5): at the boundary it is read
   from the store for `:agent-id` and injected untouched, so the narrative can
   be as lossy as the budget demands while the list survives byte for byte.

   Returns {:messages [...] :boundary? bool :stored-ids [...] :tail n}, and under
   `:window-pressure` also :pressure (see `window-pressure`)."
  [store turn response tool-results raw-messages {:keys [epoch-state epoch] :as opts}]
  (let [step   {:store store :turn turn :response response :tool-results tool-results
                :messages raw-messages :opts opts :policy (epoch-policy epoch opts)}
        stored (accumulate! store turn response tool-results)
        closed (case (get-in step [:policy :trigger])
                 :window-pressure (close-on-pressure step)
                 :turns-or-tokens (close-on-turns step))]
    (when (and epoch-state (:boundary? closed))
      (swap! epoch-state assoc :last-boundary turn))
    (assoc closed :stored-ids (:stored-ids stored))))
