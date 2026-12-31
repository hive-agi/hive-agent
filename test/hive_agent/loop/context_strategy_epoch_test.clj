(ns hive-agent.loop.context-strategy-epoch-test
  "Epoch compression: append-only inside the window, one rebuild at the
   boundary, a pair-safe raw tail carried across it."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.kg.store :as store]
            [hive-agent.loop.context-strategy :as cs]
            [hive-agent.config]
            [hive-agent.llm.codec.anthropic-body :as codec]))

(defn- msg [role content] {:role role :content content})

(def ^:private response {:role "assistant" :content "looking" :tool_calls []})

(defn- history [n]
  (vec (mapcat (fn [i] [(msg "assistant" (str "turn " i))
                        (msg "tool" (str "result " i))])
               (range n))))

;; ---------------------------------------------------------------------------
;; The boundary test
;; ---------------------------------------------------------------------------

(deftest boundary-fires-on-turns-or-on-tokens
  (let [policy {:epoch-turns 8 :token-ceiling 1000}]
    (testing "turn count"
      (is (not (cs/boundary? policy 0 7 [])))
      (is (cs/boundary? policy 0 8 []))
      (is (not (cs/boundary? policy 8 9 []))  "the count restarts at the last boundary"))
    (testing "token ceiling, whichever comes first"
      (is (cs/boundary? policy 0 2 [(msg "user" (apply str (repeat 4001 "x")))])
          "a short epoch of huge tool output must still close")
      (is (not (cs/boundary? policy 0 2 [(msg "user" "small")]))))))

(deftest estimate-tokens-counts-content
  (is (= 0 (cs/estimate-tokens [])))
  (is (= 25 (cs/estimate-tokens [(msg "user" (apply str (repeat 100 "x")))]))))

;; ---------------------------------------------------------------------------
;; The wire-format hazard
;; ---------------------------------------------------------------------------

(deftest tail-never-opens-with-an-orphaned-tool-result
  (let [h (history 5)]                       ; assistant, tool, assistant, tool, ...
    (testing "an odd last-k lands on a tool result, which the wire format rejects"
      (is (= "tool" (:role (first (take-last 3 h))))))
    (let [tail (cs/pair-safe-tail h 3)]
      (is (not= "tool" (:role (first tail))))
      (is (= 2 (count tail)) "it cuts forward to the pair boundary, it does not reorder")
      (is (= (take-last 2 h) (seq tail))))
    (testing "an even last-k already starts on an assistant message and is kept whole"
      (is (= (take-last 4 h) (seq (cs/pair-safe-tail h 4)))))))

(deftest tail-of-an-empty-or-short-history-is-safe
  (is (= [] (cs/pair-safe-tail [] 6)))
  (is (= [(msg "assistant" "only")] (cs/pair-safe-tail [(msg "assistant" "only")] 6))))

;; ---------------------------------------------------------------------------
;; The strategy itself
;; ---------------------------------------------------------------------------

(deftest inside-the-window-the-context-is-appended-not-rewritten
  (let [kg    (store/create-store)
        state (atom {:last-boundary 0})
        raw   (history 3)
        res   (cs/next-messages-epoch kg 2 response [] raw
                                      {:epoch-state state :task "t"
                                       :epoch {:epoch-turns 8 :token-ceiling 1000000}})]
    (is (false? (:boundary? res)))
    (is (= raw (:messages res)) "identical prefix, so the provider can cache it")
    (is (= 0 (:last-boundary @state)))
    (testing "facts are still extracted every turn, only the rebuild waits"
      (is (pos? (:total-nodes (store/store-stats kg)))))))

(deftest at-the-boundary-the-context-is-rebuilt-with-a-raw-tail
  (let [kg    (store/create-store)
        state (atom {:last-boundary 0})
        raw   (history 6)
        res   (cs/next-messages-epoch kg 8 response [] raw
                                      {:epoch-state state :task "fix the bug"
                                       :token-budget 6000
                                       :epoch {:epoch-turns 8 :token-ceiling 1000000 :tail-keep 4}})]
    (is (true? (:boundary? res)))
    (is (= 8 (:last-boundary @state)) "the window restarts here")
    (is (< (count (:messages res)) (count raw)) "the point of the boundary")
    (is (pos? (:tail res)))
    (is (not= "tool" (:role (first (:messages res))))
        "the rebuilt context opens on a synthetic pair, never on an orphan")))

(deftest across-two-boundaries-the-cached-prefix-holds
  (testing "what a provider keys its cache on, driven 20 turns through 2 rebuilds"
    (let [kg     (store/create-store)
          state  (atom {:last-boundary 0})
          policy {:epoch-turns 8 :token-ceiling 1000000 :tail-keep 4}
          run    (fn [turn]
                   (let [res  (cs/next-messages-epoch
                               kg turn response [] (history turn)
                               {:epoch-state    state
                                :task           "fix the bug"
                                :preset-content "a preset that does not move"
                                :token-budget   6000
                                :epoch          policy})
                         body (codec/build-request-body
                               {:model "claude-opus-4-7" :messages (:messages res)})]
                     {:boundary? (:boundary? res)
                      :system    (:system body)
                      :markers   (codec/cache-block-count body)}))
          runs   (mapv run (range 1 21))
          rebuilt (filterv :boundary? runs)]
      (is (= 2 (count rebuilt)) "20 turns at 8 per epoch closes the window twice")
      (testing "no request exceeds the 4-marker ceiling"
        (is (every? #(<= (:markers %) 4) runs)))
      (testing "each rebuild ships a two-block system, both blocks marked"
        (is (every? #(= 2 (count (:system %))) rebuilt))
        (is (every? #(every? :cache_control (:system %)) rebuilt)))
      (testing "the stable head is ONE string across both rebuilds — the whole
                point of the split, and what the cache reads instead of writes"
        (is (= 1 (count (set (map #(:text (first (:system %))) rebuilt))))))
      (testing "the volatile block is not, which is why it needs its own marker"
        (is (= 2 (count (set (map #(:text (second (:system %))) rebuilt)))))))))

;; ---------------------------------------------------------------------------
;; Which strategy a run gets, and who outranks whom
;; ---------------------------------------------------------------------------

(deftest strategy-precedence-keeps-an-explicit-caller-above-config
  (let [resolve @(resolve 'hive-agent.loop.init/resolve-context-strategy)]
    (testing "an explicit strategy wins over everything"
      (is (= :epoch (resolve {:strategy :epoch :kg-compress? true
                              :config-strategy "raw" :config-kg-compress true})))
      (is (= :raw (resolve {:strategy "raw" :kg-compress? true :config-kg-compress true}))))
    (testing "an explicit :kg-compress? outranks CONFIG's strategy"
      ;; The hazard the 2026-09-14 default flip introduced: config now says
      ;; "raw", so a caller asking for compression would have been silently
      ;; handed raw history, and would have reported a measurement of it.
      (is (= :kg (resolve {:kg-compress? true :config-strategy "raw" :config-kg-compress false})))
      (is (= :raw (resolve {:kg-compress? false :config-strategy "kg" :config-kg-compress true}))))
    (testing "config decides when the run says nothing"
      (is (= :epoch (resolve {:config-strategy "epoch" :config-kg-compress false})))
      (is (= :kg (resolve {:config-kg-compress true})))
      (is (= :raw (resolve {:config-kg-compress false}))))
    (testing "an unknown name is not a strategy and falls through"
      (is (= :raw (resolve {:strategy :turbo :config-kg-compress false})))
      (is (= :kg (resolve {:strategy "turbo" :config-kg-compress true}))))))

(deftest the-shipped-default-is-raw-history
  (let [cfg (:ok (hive-agent.config/resolve-AgentLoopConfig {} {:env-fn (constantly nil)}))
        resolve @(resolve 'hive-agent.loop.init/resolve-context-strategy)]
    (is (= :raw (resolve {:config-strategy (:context-strategy cfg)
                          :config-kg-compress (:kg-compress cfg)}))
        "measured 2026-09-14: per-turn KG compression passed 0 of 20 against raw's 6 of 20, at 2.4x the input tokens")))
