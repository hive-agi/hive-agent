(ns hive-agent.compress.mask
  "Observation masking: the :mask context strategy.

   When the request crosses `:trigger` of the window, the OLDEST tool results
   outside a protected tail are replaced by a stub that names a handle, a few
   preview lines and the `context_retrieve` call that brings the original back,
   until the request is under `:target`. Assistant messages, tool calls, the
   task and every tool_use/tool_result pair stay where they are, so nothing the
   model reasoned with is paraphrased and no pair is ever split.

   Why this and not a summary: the 2026-09-24 grid saw every REBUILD strategy (per-turn KG,
   epoch-tight) fail doc-sweep on GPT by dropping the working set, while the
   append-only arms passed. Masking keeps the record of what was done verbatim
   and only drops bytes that can be fetched again exactly. Firing between
   `:trigger` and `:target` (hysteresis) keeps the prefix stable for many turns
   after each firing, which is what makes it cheap on caching wires.

   Pure: the caller supplies `put!`, which stores an original under a handle."
  (:require [clojure.string :as str]
            [hive-agent.compress.schema :as schema]
            [malli.core :as m]))

(def default-params
  "First sweep point, not evidence. `:window` is used only when the run declares
   no context window."
  {:trigger       0.6
   :target        0.35
   :protect-tail  6
   :min-tokens    200
   :preview-lines 3
   :window        32000})

(defn estimate-tokens [s] (quot (count (str s)) 4))

(defn messages-tokens
  "Estimated request size: every message's content plus its tool-call
   arguments, since a large write_file call weighs as much as its result."
  [messages]
  (reduce + 0 (map (fn [m]
                     (+ (estimate-tokens (:content m))
                        (reduce + 0 (map #(estimate-tokens (get-in % [:function :arguments]))
                                         (:tool_calls m)))))
                   messages)))

(def stub-prefix "[§")

(defn masked? [content]
  (str/starts-with? (str content) stub-prefix))

(defn- calls-by-id
  "tool_call_id -> {:name :args} from every assistant message's tool calls."
  [messages]
  (into {}
        (for [m messages
              tc (:tool_calls m)]
          [(:id tc) {:name (get-in tc [:function :name])
                     :args (str (get-in tc [:function :arguments]))}])))

(defn- clip [s n]
  (let [s (-> (str s) (str/replace "\n" " ") (str/replace "\t" " ") (str/replace "\r" " "))]
    (if (> (count s) n) (str (subs s 0 n) "...") s)))

(defn stub
  "The text that stands in for an evicted tool result."
  [h {:keys [name args]} content preview-lines]
  (let [lines (str/split-lines (str content))]
    (str stub-prefix h " " (or name "tool") "(" (clip args 100) "): "
         (count lines) " lines / ~" (estimate-tokens content) " tokens evicted from context]\n"
         (str/join "\n" (map #(clip % 160) (take preview-lines lines)))
         "\n[full text: context_retrieve {\"handle\":\"" h "\"}, optional start_line, end_line, pattern]")))

(defn plan
  "Indices of the tool messages to evict, oldest first, so that the request
   falls to `:target` of `window`. Empty unless it is at or above `:trigger`.

   Only STRING tool results are eligible: a vector of typed blocks would be
   flattened irreversibly. A firing that would reclaim less than `:min-reclaim`
   of the window is skipped, so when unevictable context dominates, the history
   is not rewritten (and the cache busted) one aged result per turn."
  [messages {:keys [trigger target protect-tail min-tokens min-reclaim]} window]
  (let [total   (messages-tokens messages)
        n       (count messages)
        fire-at (* (double trigger) window)
        goal    (* (double target) window)
        floor   (* (double (or min-reclaim 0.1)) window)]
    (if (< total fire-at)
      []
      (loop [cands (->> (range (max 0 (- n (long protect-tail))))
                        (filter (fn [i]
                                  (let [m (nth messages i)]
                                    (and (= "tool" (some-> (:role m) name))
                                         (string? (:content m))
                                         (not (masked? (:content m)))
                                         (>= (estimate-tokens (:content m)) (long min-tokens)))))))
             left  total
             out   []]
        (if (or (empty? cands) (<= left goal))
          (if (< (- total left) floor) [] out)
          (let [i (first cands)]
            (recur (rest cands)
                   ;; a stub costs ~60 tokens; count it so the plan does not stop short
                   (- left (- (estimate-tokens (:content (nth messages i))) 60))
                   (conj out i))))))))

(defn apply-mask
  "Messages with the planned tool results replaced by stubs. `handle-of` maps a
   tool_call_id to a handle and `put!` stores (handle, original), answering the
   handle the original is actually kept under, which is the one the stub names.
   Answers {:messages [...] :masked n :before n :after n}."
  [messages params window {:keys [handle-of put!]}]
  (let [params (merge default-params params)
        idx    (plan messages params window)]
    (if (empty? idx)
      {:messages messages :masked 0}
      (let [calls (calls-by-id messages)
            v     (reduce (fn [v i]
                            (let [m (nth v i)
                                  h (put! (handle-of (:tool_call_id m)) (:content m))]
                              (assoc v i (assoc m :content (stub h (get calls (:tool_call_id m))
                                                                 (:content m)
                                                                 (:preview-lines params))))))
                          (vec messages) idx)]
        {:messages v
         :masked   (count idx)
         :before   (messages-tokens messages)
         :after    (messages-tokens v)}))))

(m/=> estimate-tokens [:=> [:cat :any] schema/Tokens])

(m/=> messages-tokens [:=> [:cat schema/Messages] schema/Tokens])

(m/=> masked? [:=> [:cat :any] :boolean])

(m/=> stub [:=> [:cat :string
                 [:maybe [:map [:name {:optional true} [:maybe :string]]
                               [:args {:optional true} :string]]]
                 :any [:int {:min 0}]]
            :string])

(m/=> plan [:=> [:cat schema/Messages schema/MaskParams number?] [:vector :int]])

(m/=> apply-mask [:=> [:cat schema/Messages [:maybe [:map]] number? schema/MaskDeps]
                  schema/MaskResult])
