(ns hive-agent.loop.epoch-pressure-test
  "The epoch strategy gated on window pressure: when it closes, and what it
   carries across."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.compress.mask :as mask]
            [hive-agent.compression.fsm :as fsm]
            [hive-agent.kg.store :as store]
            [hive-agent.llm.message-integrity :as mi]
            [hive-agent.loop.context-strategy :as cs]))

(defn- text [n] (apply str (repeat n \x)))

(defn- exchange
  "Turn I: one read of /w/I.go whose result weighs about TOKENS."
  [i tokens]
  (let [id (str "c" i)]
    [{:role "assistant" :content (str "Reading file " i)
      :tool_calls [{:id id :type "function"
                    :function {:name "read_file"
                               :arguments (json/write-str {:path (str "/w/" i ".go")})}}]}
     {:role "tool" :tool_call_id id :content (text (* 4 tokens))}]))

(def ^:private head
  [{:role "system" :content "sys"} {:role "user" :content "fix the bug"}])

(defn- history [n tokens]
  (into head (mapcat #(exchange % tokens)) (range n)))

(defn- step
  "One turn of the strategy over MESSAGES in a 32k window (usable: 24000)."
  [messages turn & [opts]]
  (cs/next-messages-epoch (store/create-store) turn
                          (or (:response opts) (nth messages (- (count messages) 2)))
                          [(peek messages)] messages
                          (merge {:epoch-state (atom {:last-boundary 0}) :task "fix the bug"
                                  :context-window 32000}
                                 (dissoc opts :response))))

(defn- notes [messages] (filter fsm/compaction-note? messages))

;; ---------------------------------------------------------------------------
;; the trigger
;; ---------------------------------------------------------------------------

(deftest turns-never-close-an-epoch
  (let [h (history 60 10)]
    (is (false? (:boundary? (step h 500))))
    (is (= h (:messages (step h 500))))))

(deftest a-full-window-closes-it-whatever-the-turn
  (is (false? (:boundary? (step (history 11 2000) 1))) "22k of 24k")
  (is (true? (:boundary? (step (history 13 2000) 1))) "26k of 24k"))

(deftest the-same-history-is-no-pressure-in-a-large-window
  (is (false? (:boundary? (step (history 13 2000) 40 {:context-window 200000})))))

(deftest the-providers-count-closes-it-when-the-estimate-is-low
  (let [h (history 8 2000)]
    (is (false? (:boundary? (step h 8))))
    (is (true? (:boundary? (step h 8 {:response {:content "x" :usage {:prompt_tokens 23000}}}))))))

(deftest pressure-by-name-without-a-window-assumes-one-and-says-so
  (let [run (fn [n & [opts]]
              (step (history n 2000) 3 (merge {:context-window nil :epoch {:trigger :window-pressure}} opts)))]
    (is (false? (:boundary? (run 13))))
    (is (true? (get-in (run 13) [:pressure :assumed-window?])))
    (is (= 128000 (get-in (run 13) [:pressure :window])))
    (is (true? (:boundary? (run 60))) "120k of an assumed 128k")
    (testing "one line per run names the assumed window"
      (let [state (atom {:last-boundary 0})
            line  #(with-out-str (run 13 {:epoch-state state}))]
        (is (str/includes? (line) "assuming 128000"))
        (is (= "" (line)))))
    (testing "a known window is not announced as assumed"
      (is (= "" (with-out-str (run 13 {:context-window 32000}))))
      (is (nil? (get-in (run 13 {:context-window 32000}) [:pressure :assumed-window?]))))))

(deftest which-trigger-a-run-gets
  (let [trigger (fn [epoch opts] (:trigger (cs/epoch-policy epoch opts)))]
    (testing "no window and nothing named: the trigger every run had before"
      (is (= :turns-or-tokens (trigger nil {})))
      (is (= :turns-or-tokens (trigger {} {:context-window nil :model-window nil})))
      (is (= :turns-or-tokens (trigger {:tail-share 0.3} {})))
      (is (= (assoc cs/default-epoch :trigger :turns-or-tokens) (cs/epoch-policy nil {}))))
    (testing "a known window, from either key"
      (is (= :window-pressure (trigger nil {:context-window 32000})))
      (is (= :window-pressure (trigger nil {:model-window 64000}))))
    (testing "by name"
      (is (= :window-pressure (trigger {:trigger :window-pressure} {})))
      (is (= :window-pressure (trigger {:assume-window 64000} {})))
      (is (= :turns-or-tokens (trigger {:trigger :turns-or-tokens} {:model-window 64000})))
      (is (= :turns-or-tokens (trigger {:epoch-turns 3} {:model-window 64000}))))))

(deftest without-a-window-a-64k-model-is-still-closed-at-40k
  (is (true? (:boundary? (step (history 21 2000) 1 {:context-window nil}))) "42k tokens")
  (is (false? (:boundary? (step (history 18 2000) 1 {:context-window nil}))) "36k tokens"))

;; ---------------------------------------------------------------------------
;; the old trigger, by name
;; ---------------------------------------------------------------------------

(deftest the-old-trigger-is-a-named-setting
  (let [h (history 9 10)]
    (is (true? (:boundary? (step h 8 {:epoch {:trigger :turns-or-tokens}}))))
    (is (true? (:boundary? (step h 8 {:epoch {:trigger "turns-or-tokens"}}))) "as JSON spells it")
    (is (false? (:boundary? (step h 7 {:epoch {:trigger :turns-or-tokens}}))))
    (testing "naming one of its bounds selects it, so an existing arm keeps its meaning"
      (is (true? (:boundary? (step h 3 {:epoch {:epoch-turns 3 :token-ceiling 12000}})))))
    (testing "it writes no note"
      (is (empty? (notes (:messages (step h 8 {:epoch {:trigger :turns-or-tokens}}))))))
    (testing "a typo is not silently another arm"
      (is (thrown? clojure.lang.ExceptionInfo (step h 8 {:epoch {:trigger :turnz}}))))))

;; ---------------------------------------------------------------------------
;; what crosses
;; ---------------------------------------------------------------------------

(deftest the-tail-is-verbatim-and-the-pairs-stay-whole
  (let [h    (history 13 2000)
        res  (step h 13)
        msgs (:messages res)]
    (is (pos? (:tail res)))
    (is (= (take-last (:tail res) h) (take-last (:tail res) msgs)))
    (is (mi/valid? msgs))
    (is (= 1 (count (notes msgs))))
    (testing "a dropped file is named in the note"
      (is (str/includes? (:content (first (notes msgs))) "/w/0.go (read)")))))

(deftest the-last-exchange-stays-even-when-it-alone-is-too-large
  (let [h   (into (history 5 1000) (exchange 99 30000))
        res (step h 6)]
    (is (= (take-last 2 h) (take-last 2 (:messages res))))))

(deftest a-compaction-leaves-room
  (doseq [window [16000 32000 200000]
          :let [usable (cs/usable-window {:context-window window})
                res    (step (history 40 (quot usable 30)) 40 {:context-window window})]]
    (is (true? (:boundary? res)))
    (is (< (mask/messages-tokens (:messages res)) (* 0.8 usable)) (str window))))

(deftest a-user-instruction-in-the-middle-is-kept
  (let [told {:role "user" :content "Do not touch the public API."}
        h    (-> (history 2 2000) (conj told) (into (mapcat #(exchange % 2000)) (range 2 14)))
        msgs (:messages (step h 14))]
    (is (= 1 (count (filter #{told} msgs))))
    (testing "the task is stated once, by the rebuild"
      (is (not-any? #{(second head)} msgs)))))

(deftest a-note-is-carried-as-it-is-and-never-summarised
  (let [seen (atom [])
        opts {:epoch {:note-writer (fn [req] (swap! seen conj req) (str "note " (count @seen)))}}
        one  (:messages (step (history 13 2000) 13 opts))
        note (first (notes one))
        two  (:messages (step (into one (mapcat #(exchange % 2000)) (range 20 33)) 26 opts))]
    (is (= 2 (count @seen)))
    (is (= note (first (notes two))) "byte for byte")
    (is (= 2 (count (notes two))))
    (is (not-any? fsm/compaction-note? (:messages (second @seen))) "the writer never sees a note")
    (is (= fsm/checklist-prompt (:prompt (first @seen))))
    (testing "the reminder of the first rebuild does not pile up"
      (is (= 1 (count (filter #(str/starts-with? (str (:content %)) "Continue working") two)))))))

(deftest notes-do-not-pile-up-without-bound
  (let [msgs (reduce (fn [msgs i]
                       (:messages (step (into msgs (mapcat #(exchange (+ (* i 100) %) 2000)) (range 13)) i)))
                     head (range 1 31))]
    (is (seq (notes msgs)))
    (is (<= (mask/messages-tokens (notes msgs)) 6000) "a quarter of the usable window")))

(deftest a-failing-writer-falls-back-to-the-checklist
  (doseq [w [(fn [_] (throw (ex-info "down" {}))) (constantly nil) (constantly "  ")
             (constantly (text 1000000))]]
    (let [msgs (:messages (step (history 13 2000) 13 {:epoch {:note-writer w}}))]
      (is (str/includes? (:content (first (notes msgs))) "## Files")))))

(deftest pressure-that-compaction-cannot-relieve-does-not-rewrite-the-prompt
  (testing "the tool schemas alone fill the window: a rebuild only breaks the cache"
    (let [h   (history 3 100)
          res (step h 9 {:response {:content "x" :usage {:prompt_tokens 30000}}})]
      (is (false? (:boundary? res)))
      (is (= h (:messages res)))
      (is (true? (get-in res [:pressure :pressed?]))))))
