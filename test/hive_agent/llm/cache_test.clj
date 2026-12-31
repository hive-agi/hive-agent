(ns hive-agent.llm.cache-test
  "Prompt-cache policy: where markers land, how many, and the invariant that
   makes a cached prefix worth anything, marking never rewrites history."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.llm.cache :as cache]
            [hive-agent.llm.codec.anthropic-body :as codec]
            [hive-agent.llm.format :as fmt]
            [hive-agent.llm.provider.model :as pmodel]))

(defn- turn-history
  "OpenRouter-format history with n assistant tool-call turns."
  [n]
  (into [{:role "system" :content "sys"}
         {:role "user" :content "task"}]
        (mapcat (fn [i]
                  [{:role "assistant" :content ""
                    :tool_calls [{:id (str "t" i)
                                  :function {:name "bash" :arguments "{}"}}]}
                   {:role "tool" :tool_call_id (str "t" i) :content (str "r" i)}])
                (range n))))

(defn- wire [n]
  (:messages (fmt/openrouter->anthropic-messages (turn-history n))))

(defn- strip
  "Every cache_control marker removed, from messages or blocks."
  [xs]
  (mapv (fn [x]
          (cond-> (dissoc x :cache_control)
            (sequential? (:content x))
            (update :content #(mapv (fn [b] (dissoc b :cache_control)) %))))
        xs))

;; =============================================================================
;; Policy
;; =============================================================================

(deftest policy-folds-over-the-default
  (is (= cache/default-policy (cache/policy nil)))
  (is (false? (:enabled? (cache/policy false))))
  (is (= :1h (:ttl (cache/policy {:ttl :1h}))))
  (testing "an unknown shape is the default, never a half-built policy"
    (is (= cache/default-policy (cache/policy "nonsense")))))

(deftest extended-ttl-is-opt-in
  (is (false? (cache/extended-ttl? nil)))
  (is (true? (cache/extended-ttl? {:ttl :1h})))
  (testing "caching off means no 1h marker, so no beta header"
    (is (false? (cache/extended-ttl? {:ttl :1h :enabled? false})))))

(deftest ttl-rides-the-stable-prefix-only
  (testing "system and tools carry the policy TTL"
    (is (= "1h" (get-in (cache/mark-system [{:type "text" :text "s"}] {:ttl :1h})
                        [0 :cache_control :ttl])))
    (is (= "1h" (get-in (cache/mark-tools [{:name "bash"}] {:ttl :1h})
                        [0 :cache_control :ttl]))))
  (testing "a rolling breakpoint stays 5m, it is superseded next turn, so the
            2x write premium of a 1h entry could never be earned back"
    (let [marked (cache/mark-messages (wire 2) {:ttl :1h} 2)
          ttls   (for [m marked, b (:content m) :when (:cache_control b)]
                   (get-in b [:cache_control :ttl]))]
      (is (seq ttls))
      (is (every? nil? ttls)))))

(deftest disabled-policy-marks-nothing
  (let [msgs (wire 3)]
    (is (= msgs (cache/mark-messages msgs {:enabled? false} 4)))
    (is (= [{:type "text" :text "s"}]
           (cache/mark-system [{:type "text" :text "s"}] {:enabled? false})))
    (is (zero? (codec/cache-block-count
                (codec/build-request-body {:messages (turn-history 3)
                                           :model "claude-opus-4-7"
                                           :tools [{:type "function"
                                                    :function {:name "bash" :parameters {}}}]
                                           :enable-cache false}))))))

;; =============================================================================
;; Budget
;; =============================================================================

(deftest message-budget-is-what-the-stable-prefix-left
  (is (= 2 (cache/message-budget nil {:system? true :tools? true})))
  (is (= 3 (cache/message-budget nil {:system? true :tools? false})))
  (is (= 4 (cache/message-budget nil {:system? false :tools? false})))
  (is (= 0 (cache/message-budget {:max-breakpoints 1} {:system? true :tools? true}))))

(deftest a-split-system-prompt-takes-a-breakpoint-at-each-end
  (let [blocks [{:type "text" :text "preset + task"}
                {:type "text" :text "KG sections, rewritten every epoch"}]]
    (testing "without a stable index only the last block is marked, as before"
      (is (= [nil {:type "ephemeral"}]
             (mapv :cache_control (cache/mark-system blocks nil)))))
    (testing "with one, the head keeps a breakpoint of its own"
      (is (= [{:type "ephemeral"} {:type "ephemeral"}]
             (mapv :cache_control (cache/mark-system blocks nil 0)))))
    (testing "an index that IS the last block is not marked twice"
      (is (= 1 (cache/marker-count (cache/mark-system blocks nil 1)))))
    (testing "an out-of-range index is ignored rather than throwing"
      (is (= 1 (cache/marker-count (cache/mark-system blocks nil 7))))
      (is (= 1 (cache/marker-count (cache/mark-system blocks nil -1)))))))

(deftest the-message-budget-shrinks-when-the-system-splits
  (testing "what the system array ACTUALLY carries outranks the boolean"
    (is (= 1 (cache/message-budget nil {:system? true :tools? true
                                        :system-markers 2})))
    (is (= 2 (cache/message-budget nil {:system? true :tools? false
                                        :system-markers 2}))))
  (testing "absent, it falls back to the one-marker assumption"
    (is (= 2 (cache/message-budget nil {:system? true :tools? true})))))

(deftest a-zero-budget-marks-nothing
  (let [msgs (wire 3)]
    (is (= msgs (cache/mark-messages msgs nil 0)))))

;; =============================================================================
;; The tail breakpoint, why this exists
;; =============================================================================

(deftest the-newest-turn-is-written-to-cache
  (testing "without a tail marker the newest turn, where tool output lands
            is re-read at full price on every later call"
    (let [marked (cache/mark-messages (wire 3) nil 2)
          last-blocks (:content (last marked))]
      (is (some :cache_control last-blocks)
          "the last message carries a breakpoint"))))

(deftest tail-plus-one-history-fits-the-budget
  (let [marked (cache/mark-messages (wire 4) nil 2)]
    (is (= 2 (cache/marker-count marked)))))

(deftest legacy-policy-reproduces-history-only-marking
  (testing "tail? false is the pre-2026-09 behaviour: two completed exchanges"
    (let [marked (cache/mark-messages (wire 4) {:tail? false :history-breakpoints 2} 2)]
      (is (= 2 (cache/marker-count marked)))
      (is (not-any? :cache_control (:content (last marked)))))))

;; =============================================================================
;; OpenAI-compatible wire
;; =============================================================================

(deftest openrouter-marks-anthropic-models-only
  (let [entry (:openrouter pmodel/seed-registry)]
    (is (= :anthropic-style (pmodel/cache-control-style entry "anthropic/claude-opus-4-7")))
    (is (= :anthropic-style (pmodel/cache-control-style entry "claude-sonnet-4")))
    (is (nil? (pmodel/cache-control-style entry "deepseek/deepseek-chat"))))
  (testing "a provider that declares nothing is never marked"
    (is (nil? (pmodel/cache-control-style (:deepseek pmodel/seed-registry)
                                          "anthropic/claude-opus-4-7")))))

(deftest openai-system-prompt-becomes-a-cached-block
  (let [msgs   [{:role "system" :content "a long preset"}
                {:role "user" :content "task"}
                {:role "assistant" :content "ok"}]
        marked (cache/mark-openai-messages msgs nil)]
    (testing "string content is lifted to a block array so the marker has
              somewhere to sit"
      (is (= [{:type "text" :text "a long preset"
               :cache_control {:type "ephemeral"}}]
             (:content (first marked)))))
    (testing "a completed exchange is the second breakpoint"
      (is (= [{:type "text" :text "task"
               :cache_control {:type "ephemeral"}}]
             (:content (nth marked 1)))))
    (testing "the tail is the TAIL whatever its role, so an assistant turn last
              in the array carries the rolling breakpoint too"
      (is (= [{:type "text" :text "ok"
               :cache_control {:type "ephemeral"}}]
             (:content (nth marked 2)))))))

(deftest openai-marking-covers-both-ends-of-a-split-system
  (let [msgs   [{:role "system" :content "preset + task" :cache/stable true}
                {:role "system" :content "KG sections"}
                {:role "user" :content "task"}
                {:role "assistant" :content "ok"}
                {:role "user" :content "next"}]
        marked (cache/mark-openai-messages msgs nil)]
    (testing "the head of the system run is marked, so a rewritten tail cannot
              evict it"
      (is (= {:type "ephemeral"} (:cache_control (first (:content (nth marked 0)))))))
    (testing "and so is the end of the run, which is what an epoch reads"
      (is (= {:type "ephemeral"} (:cache_control (first (:content (nth marked 1)))))))
    (testing "the two stable markers come out of the conversation's budget"
      (is (= 4 (cache/marker-count marked)))
      (is (= "ok" (:content (nth marked 3))) "no budget left for that exchange"))))

(deftest a-split-system-reaches-the-anthropic-body-as-two-marked-blocks
  (let [body (codec/build-request-body
              {:model "claude-opus-4-7"
               :messages [{:role "system" :content "preset + task" :cache/stable true}
                          {:role "system" :content "KG sections"}
                          {:role "user" :content "task"}]
               :tools [{:type "function" :function {:name "bash" :parameters {}}}]})]
    (is (= 2 (count (:system body))) "the seam survives the hoist")
    (is (= [{:type "ephemeral"} {:type "ephemeral"}]
           (mapv :cache_control (:system body))))
    (is (<= (codec/cache-block-count body) 4)
        "the ceiling holds by construction, not by luck")))

(deftest openai-marking-marks-the-tail-even-when-it-is-a-tool-result
  (testing "measured 2026-09-15 against an Anthropic model through OpenRouter:
            the marker DOES survive the gateway's tool_result rewrite. Two arms
            byte-identical but for this one marker read back 11024 against 6172
            cached tokens of an 11041-token prompt, so the old exclusion left
            the whole newest turn re-read at full price on every turn."
    (let [msgs   [{:role "system" :content "sys"}
                  {:role "user" :content "task"}
                  {:role "assistant" :content "" :tool_calls [{:id "t0"}]}
                  {:role "tool" :tool_call_id "t0" :content "big output"}]
          marked (cache/mark-openai-messages msgs nil)]
      (testing "the tail, a role:tool message, carries the rolling breakpoint"
        (is (= [{:type "text" :text "big output"
                 :cache_control {:type "ephemeral"}}]
               (:content (last marked)))))
      (testing "only the TAIL tool result, not every one of them: an interior
                tool message is already inside a cached prefix and a marker
                there buys nothing while spending budget"
        (is (= 0 (count (filter #(and (= "tool" (:role %))
                                      (string? (:content %)))
                                marked))))))))

(deftest openai-marking-respects-the-ceiling
  (let [msgs (into [{:role "system" :content "sys"}]
                   (mapcat (fn [i] [{:role "user" :content (str "u" i)}
                                    {:role "assistant" :content (str "a" i)}])
                           (range 8)))]
    (is (<= (cache/marker-count (cache/mark-openai-messages msgs nil)) 4))))

;; =============================================================================
;; Invariants
;; =============================================================================

(defspec marking-never-rewrites-history 60
  (testing "a marker is an annotation, not an edit: strip them and the array is
            the one that went in. A prefix that changed would be a cache MISS,
            which is the whole failure this policy exists to avoid."
    (prop/for-all [n (gen/choose 0 12)
                   budget (gen/choose 0 4)]
      (let [msgs (wire n)]
        (= (strip msgs) (strip (cache/mark-messages msgs nil budget)))))))

(defspec message-markers-never-exceed-the-budget 60
  (prop/for-all [n (gen/choose 0 20)
                 budget (gen/choose 0 4)]
    (<= (cache/marker-count (cache/mark-messages (wire n) nil budget)) budget)))

(defspec built-body-never-exceeds-four-markers 60
  (prop/for-all [n (gen/choose 0 25)
                 with-tools? gen/boolean
                 ttl (gen/elements [:5m :1h])]
    (let [body (codec/build-request-body
                (cond-> {:messages (turn-history n)
                         :model "claude-opus-4-7"
                         :cache-policy {:ttl ttl}}
                  with-tools?
                  (assoc :tools [{:type "function"
                                  :function {:name "bash" :parameters {}}}])))]
      (<= (codec/cache-block-count body) 4))))

(defn- texts
  "What each message actually SAYS, whatever shape it says it in. A marker
   lifts string content into a one-block array on the OpenAI wire; the gateway
   translates both spellings into the same Anthropic text block, so this is the
   projection the upstream cache key is computed over."
  [messages]
  (mapv (fn [m]
          [(:role m)
           (let [c (:content m)]
             (if (sequential? c) (mapv :text c) [c]))])
        messages))

(defspec openai-marking-never-changes-what-a-message-says 60
  (testing "on this wire a marker may lift string content to a block array, but
            it never edits, drops or reorders what the message says"
    (prop/for-all [n (gen/choose 0 12)]
      (let [msgs (turn-history n)]
        (= (texts msgs) (texts (cache/mark-openai-messages msgs nil)))))))

(deftest openai-marking-reaches-index-zero-without-a-system-message
  (testing "a history that opens on the user's task would otherwise leave its
            most stable span outside every cached prefix"
    (let [marked (cache/mark-openai-messages [{:role "user" :content "the task"}
                                              {:role "assistant" :content "ok"}]
                                             nil)]
      (is (= 2 (cache/marker-count marked))
          "the tail, plus the user turn behind it")
      (is (= [{:type "text" :text "the task"
               :cache_control {:type "ephemeral"}}]
             (:content (first marked)))))))

(deftest openai-marking-handles-a-user-tail
  (testing "when the last message IS a user message it gets the breakpoint,
            which is what makes the next call a hit on everything before it"
    (let [marked (cache/mark-openai-messages [{:role "system" :content "sys"}
                                              {:role "assistant" :content "a"}
                                              {:role "user" :content "follow-up"}]
                                             nil)]
      (is (some :cache_control (:content (last marked)))))))
