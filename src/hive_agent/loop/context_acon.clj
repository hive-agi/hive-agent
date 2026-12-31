(ns hive-agent.loop.context-acon
  "ACON-style epoch arm: at an epoch boundary a cheap model rewrites the
   compressible middle of the history as one carried-state message, under a
   guideline held as data so it can be refined from failing runs.

   Layout after a boundary: head (system + first user task, verbatim) ++
   [carried state] ++ pair-safe raw tail. Inside the window the history is
   append-only, exactly like the :epoch arm, so the cached prefix holds.

   The summariser is a port (`ISummariser`); this namespace never calls a
   model itself."
  (:require [clojure.string :as str]
            [hive-agent.loop.context-strategy :as cs]))

;; ---------------------------------------------------------------------------
;; Value objects
;; ---------------------------------------------------------------------------

(def default-guideline
  "Guideline v0 for the carried state. Each rule is one line the summariser is
   told to obey; `:id` names the version a run used so results can be joined
   to the guideline that produced them."
  {:id    "acon-v0"
   :rules ["Keep the working set: every file path still in play, with the exact lines or snippets the next step needs, quoted verbatim."
           "Keep what was ruled out and why, so it is not re-read or re-tried."
           "Keep open hypotheses and the single next action."
           "Keep any TODO list verbatim."
           "Drop tool output that led nowhere, repeated listings and narration."
           "Never invent a fact, path or result that is not in the history."]})

(def carried-state-tag "[Carried state]")

(defn guideline-text
  "The guideline as the numbered instruction block a summariser receives."
  [{:keys [rules]}]
  (str/join "\n" (map-indexed (fn [i r] (str (inc i) ". " r)) rules)))

;; ---------------------------------------------------------------------------
;; Port
;; ---------------------------------------------------------------------------

(defprotocol ISummariser
  (summarise [this request]
    "`request` is a `summary-request` map. Returns {:text s} on success or
     {:error kw :message s} on failure; never throws across the port."))

(defn fn-summariser
  "Adapter: a one-argument fn (request -> {:text} | {:error}) as an ISummariser.
   An exception from `f` becomes {:error :acon/summariser-threw}."
  [f]
  (reify ISummariser
    (summarise [_ request]
      (try
        (f request)
        (catch Throwable t
          {:error :acon/summariser-threw :message (ex-message t)})))))

;; ---------------------------------------------------------------------------
;; Promote: pure
;; ---------------------------------------------------------------------------

(defn- role [m] (some-> (:role m) name))

(defn split-history
  "Split `messages` into {:head :middle :tail}.

   head: leading system messages plus the first user message (the task), kept
   verbatim. tail: the pair-safe last `tail-keep` messages, never overlapping
   the head. middle: everything between, the part that gets compressed."
  [messages tail-keep]
  (let [v        (vec messages)
        n-sys    (count (take-while #(= "system" (role %)) v))
        head-n   (min (count v) (if (= "user" (role (get v n-sys))) (inc n-sys) n-sys))
        head     (subvec v 0 head-n)
        rest*    (subvec v head-n)
        tail     (cs/pair-safe-tail rest* tail-keep)
        middle-n (- (count rest*) (count tail))]
    {:head head :middle (subvec rest* 0 middle-n) :tail tail}))

(defn summary-request
  "What the summariser is asked: the guideline, the task, and the middle of
   the history it replaces."
  [guideline task middle]
  {:guideline-id (:id guideline)
   :instruction  (guideline-text guideline)
   :task         task
   :messages     middle})

(defn carried-state-message
  "The one message that stands in for the compressed middle."
  [guideline text]
  {:role    "user"
   :content (str carried-state-tag " (guideline " (:id guideline) ")\n" (str/trim text))})

(defn compose
  "Head ++ carried state ++ tail, or nil when the summary does not make the
   context smaller (a summary larger than what it replaces is a loss)."
  [{:keys [head middle tail]} carried]
  (when (< (cs/estimate-tokens [carried]) (cs/estimate-tokens middle))
    (-> head (into [carried]) (into tail))))

;; ---------------------------------------------------------------------------
;; Strategy step
;; ---------------------------------------------------------------------------

(defn next-messages-acon
  "One turn of the ACON arm.

   `opts`: :summariser (ISummariser, required for a rebuild), :guideline
   (default `default-guideline`), :task, :epoch (policy, merged over
   `cs/default-epoch`), :epoch-state (atom {:last-boundary turn}).

   Returns {:messages [...] :boundary? bool :fallback kw-or-nil
            :guideline-id s :tail n}. On any fallback the raw history is
   returned unchanged, so a broken summariser costs tokens, never context."
  [turn raw-messages {:keys [summariser guideline task epoch epoch-state]}]
  (let [policy    (merge cs/default-epoch epoch)
        state     (or epoch-state (atom {}))
        guideline (or guideline default-guideline)
        raw       {:messages raw-messages :boundary? false :fallback nil
                   :guideline-id (:id guideline) :tail 0}]
    (if-not (cs/boundary? policy (:last-boundary @state) turn raw-messages)
      raw
      (let [parts (split-history raw-messages (:tail-keep policy))]
        (swap! state assoc :last-boundary turn)
        (cond
          (nil? summariser)
          (assoc raw :boundary? true :fallback :acon/no-summariser)

          (empty? (:middle parts))
          (assoc raw :boundary? true :fallback :acon/nothing-to-compress)

          :else
          (let [res (summarise summariser (summary-request guideline task (:middle parts)))]
            (if-let [text (when-not (:error res) (not-empty (some-> (:text res) str/trim)))]
              (if-let [msgs (compose parts (carried-state-message guideline text))]
                (assoc raw :messages msgs :boundary? true :tail (count (:tail parts)))
                (assoc raw :boundary? true :fallback :acon/summary-not-smaller))
              (assoc raw :boundary? true :fallback (or (:error res) :acon/empty-summary)))))))))
