(ns hive-agent.compress.prune
  "Window-pressure pruning of OLD tool results, as a projection over an
   append-only history. History is never rewritten: the request is computed from
   the raw messages plus a set of pruned indices, and a pruned index stays pruned,
   so the prefix changes only on the call where pruning fires.

   Pure. Every threshold is a parameter (see `Params`)."
  (:require [malli.core :as m]
            [clojure.data.json :as json]
            [hive-agent.compress.schema :as schema]))

(def Params
  "`:window` is the context window the strategy believes in, which may be smaller
   than the model's real one. Pruning fires when a request would exceed
   `:trigger` x window, and then stubs unprotected tool results until the request
   fits under `:prune-to` x window. The newest `:protect-tail-tokens` of history
   are never pruned. With `:supersede-first?`, a file read whose path is read
   again later goes before any other result, oldest first within each group.
   A firing that would reclaim fewer than `:min-reclaim-tokens` is skipped,
   unless the request already exceeds the window.

   `:supersede-first?`, `:read-tools` and `:min-reclaim-tokens` are optional:
   `step` reads an absent one as off / empty / 0 (the tests pass only the
   first four keys)."
  [:map {:closed true}
   [:window :int]
   [:trigger :double]
   [:prune-to :double]
   [:protect-tail-tokens :int]
   [:supersede-first? {:optional true} [:maybe :boolean]]
   [:read-tools {:optional true} [:maybe [:set :string]]]
   [:min-reclaim-tokens {:optional true} [:maybe :int]]])

(def starting-levels
  {:window 200000 :trigger 0.9 :prune-to 0.5 :protect-tail-tokens 40000
   :supersede-first? false :read-tools #{"read_file" "Read"}
   :min-reclaim-tokens 0})

(defn message-tokens
  "Chars/4 over everything a message sends: its content and its tool-call
   arguments."
  [msg]
  (quot (+ (count (str (:content msg)))
           (reduce + 0 (map #(count (str (get-in % [:function :arguments])))
                            (:tool_calls msg))))
        4))

(defn stub
  "What a pruned tool result is replaced with. Keeps the pairing fields."
  [msg]
  (assoc msg :content (str "[tool result pruned: " (message-tokens msg) " tokens]")))

(defn superseded-reads
  "Indices of file-read results whose path is read again later in `messages`.
   The path comes from the calling assistant message's arguments."
  [read-tools messages]
  (let [calls (into {}
                    (for [m messages
                          c (:tool_calls m)
                          :when (contains? read-tools (get-in c [:function :name]))]
                      [(:id c) (let [args (get-in c [:function :arguments])
                                     parsed (try (json/read-str (str args)) (catch Exception _ nil))]
                                 (when (map? parsed)
                                   (or (get parsed "file_path") (get parsed "path"))))]))
        reads (keep-indexed (fn [i m]
                              (when (= "tool" (some-> (:role m) name))
                                (when-let [p (get calls (:tool_call_id m))] [i p])))
                            messages)
        last-read (reduce (fn [acc [i p]] (assoc acc p i)) {} reads)]
    (into #{} (keep (fn [[i p]] (when (< i (get last-read p)) i))) reads)))

(defn project
  "Messages as sent, given the raw history and the set of pruned indices."
  [messages pruned]
  (into [] (map-indexed (fn [i msg] (if (contains? pruned i) (stub msg) msg))) messages))

(defn- protected-from
  "Index from which history is protected: the smallest i such that messages
   i..end hold at most `budget` tokens."
  [messages budget]
  (loop [i (count messages) acc 0]
    (if (zero? i)
      0
      (let [acc' (+ acc (message-tokens (nth messages (dec i))))]
        (if (> acc' budget) i (recur (dec i) acc'))))))

(defn step
  "One call's projection. Answers {:messages request :pruned set :fired? bool
   :pruned-now n}. `pruned` is the set carried from the previous call."
  [params messages pruned]
  (let [{:keys [window trigger prune-to protect-tail-tokens supersede-first? read-tools
                min-reclaim-tokens]} params
        request (project messages pruned)
        total   (reduce + 0 (map message-tokens request))]
    (if (<= total (* trigger window))
      {:messages request :pruned pruned :fired? false :pruned-now 0}
      (let [target (* prune-to window)
            limit  (protected-from messages protect-tail-tokens)
            order  (if supersede-first?
                     (let [sup (superseded-reads (or read-tools #{}) messages)]
                       (concat (filter sup (range limit)) (remove sup (range limit))))
                     (range limit))
            [pruned' total' n]
            (reduce (fn [[ps tot n :as acc] i]
                      (let [msg (nth messages i)]
                        (cond
                          (<= tot target) (reduced acc)
                          (or (contains? ps i) (not= "tool" (some-> (:role msg) name))) acc
                          :else [(conj ps i)
                                 (- tot (- (message-tokens msg) (message-tokens (stub msg))))
                                 (inc n)])))
                    [pruned total 0]
                    order)]
        (if (and (< (- total total') (or min-reclaim-tokens 0)) (<= total window))
          {:messages request :pruned pruned :fired? false :pruned-now 0}
          {:messages (project messages pruned') :pruned pruned' :fired? true :pruned-now n})))))

(m/=> message-tokens [:=> [:cat schema/Message] schema/Tokens])

(m/=> stub [:=> [:cat schema/Message] schema/Message])

(m/=> superseded-reads [:=> [:cat [:set :string] schema/Messages] [:set :int]])

(m/=> project [:=> [:cat schema/Messages [:set :int]] [:vector schema/Message]])

(m/=> step [:=> [:cat Params [:vector :map] [:set :int]]
            [:map [:messages [:vector :map]] [:pruned [:set :int]]
             [:fired? :boolean] [:pruned-now :int]]])
