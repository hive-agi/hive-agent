(ns hive-agent.loop.context-acon-test
  "ACON arm: append-only inside the window; at the boundary the middle becomes
   one carried-state message from the summariser port, head and pair-safe tail
   kept verbatim; every summariser failure falls back to the raw history."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-agent.loop.context-acon :as acon]
            [hive-test.trifecta :refer [deftrifecta]]))

(def big (apply str (repeat 400 "x")))

(defn history
  "system, user task, then `n` assistant/tool pairs with large tool output."
  [n]
  (into [{:role "system" :content "sys"}
         {:role "user" :content "fix the bug"}]
        (mapcat (fn [i] [{:role "assistant" :content (str "call " i)}
                         {:role "tool" :content (str "out " i " " big)}])
                (range n))))

(defn recording-summariser
  "A stub ISummariser that records every request and answers `reply`."
  [reply]
  (let [seen (atom [])]
    {:seen seen
     :port (reify acon/ISummariser
             (summarise [_ req] (swap! seen conj req) reply))}))

(def policy {:epoch-turns 4 :token-ceiling 1000000 :tail-keep 3})

;; -- split ---------------------------------------------------------------------

(deftest split-keeps-head-and-a-pair-safe-tail
  (let [{:keys [head middle tail]} (acon/split-history (history 5) 3)]
    (is (= ["system" "user"] (mapv :role head)))
    (is (not= "tool" (:role (first tail))) "a tail never opens with an orphan tool result")
    (is (= (+ (count head) (count middle) (count tail)) (count (history 5))))
    (is (= (history 5) (vec (concat head middle tail))) "order is preserved, nothing invented")))

(deftest split-of-a-short-history-has-no-middle
  (let [{:keys [head middle]} (acon/split-history (history 0) 6)]
    (is (= 2 (count head)))
    (is (empty? middle))))

(deftrifecta split-history-partitions
  hive-agent.loop.context-acon/split-history
  {:golden-path "test/golden/hive_agent/loop/acon_split.edn"
   :apply?      true
   :cases       {:five-pairs [(history 5) 3]
                 :none       [(history 0) 6]
                 :one-pair   [(history 1) 1]}
   :gen         (gen/tuple (gen/fmap history (gen/choose 0 8)) (gen/choose 1 8))
   :pred        (fn [{:keys [head tail]}]
                  (and (<= (count (filter #(= "user" (:role %)) head)) 1)
                       (not= "tool" (:role (first tail)))))
   :num-tests   60
   :mutations   [["tail-not-pair-safe"
                  (fn [ms k] (let [v (vec ms)
                                   head (subvec v 0 (min 2 (count v)))
                                   r (subvec v (count head))
                                   tail (vec (take-last k r))]
                               {:head head :middle (subvec r 0 (- (count r) (count tail))) :tail tail}))]
                 ["no-head"
                  (fn [ms k] (let [v (vec ms) tail (vec (take-last k v))]
                               {:head [] :middle (subvec v 0 (- (count v) (count tail))) :tail tail}))]]})

;; -- the step --------------------------------------------------------------------

(deftest inside-the-window-the-history-is-untouched
  (let [{:keys [port seen]} (recording-summariser {:text "state"})
        r (acon/next-messages-acon 2 (history 2) {:summariser port :epoch policy
                                                  :epoch-state (atom {:last-boundary 0})})]
    (is (false? (:boundary? r)))
    (is (= (history 2) (:messages r)))
    (is (empty? @seen) "no model call inside the window")))

(deftest at-the-boundary-the-middle-becomes-carried-state
  (let [{:keys [port seen]} (recording-summariser {:text "files: a.go L10-20\nnext: patch"})
        state (atom {:last-boundary 0})
        msgs  (history 6)
        r     (acon/next-messages-acon 4 msgs {:summariser port :epoch policy :task "fix the bug"
                                               :epoch-state state})
        out   (:messages r)]
    (is (:boundary? r))
    (is (nil? (:fallback r)))
    (is (= 4 (:last-boundary @state)))
    (is (= (take 2 msgs) (take 2 out)) "head verbatim")
    (is (str/starts-with? (:content (nth out 2)) acon/carried-state-tag))
    (is (str/includes? (:content (nth out 2)) "a.go L10-20"))
    (is (= (take-last (:tail r) msgs) (drop 3 out)) "tail verbatim")
    (is (< (count out) (count msgs)))
    (testing "the summariser saw the guideline, the task and only the middle"
      (let [req (first @seen)]
        (is (= 1 (count @seen)))
        (is (= "acon-v0" (:guideline-id req)))
        (is (str/includes? (:instruction req) "working set"))
        (is (= "fix the bug" (:task req)))
        (is (= (:middle (acon/split-history msgs 3)) (:messages req)))))))

(deftest a-custom-guideline-is-what-the-summariser-is-told
  (let [{:keys [port seen]} (recording-summariser {:text "s"})
        g {:id "acon-v1" :rules ["Quote every failing assertion."]}
        r (acon/next-messages-acon 4 (history 6) {:summariser port :guideline g :epoch policy
                                                  :epoch-state (atom {:last-boundary 0})})]
    (is (= "acon-v1" (:guideline-id r)))
    (is (= "1. Quote every failing assertion." (:instruction (first @seen))))))

(deftest every-failure-falls-back-to-the-raw-history
  (let [msgs (history 6)
        run  (fn [opts] (acon/next-messages-acon 4 msgs (merge {:epoch policy
                                                                 :epoch-state (atom {:last-boundary 0})}
                                                                opts)))]
    (doseq [[label opts fallback]
            [["no summariser" {} :acon/no-summariser]
             ["port error" {:summariser (:port (recording-summariser {:error :llm/timeout}))} :llm/timeout]
             ["blank text" {:summariser (:port (recording-summariser {:text "  "}))} :acon/empty-summary]
             ["thrown" {:summariser (acon/fn-summariser (fn [_] (throw (ex-info "boom" {}))))}
              :acon/summariser-threw]
             ["not smaller" {:summariser (:port (recording-summariser {:text (apply str (repeat 20 big))}))}
              :acon/summary-not-smaller]]]
      (testing label
        (let [r (run opts)]
          (is (:boundary? r))
          (is (= fallback (:fallback r)))
          (is (= msgs (:messages r)) "a broken summariser costs tokens, never context"))))))

(deftest a-history-with-nothing-to-compress-is-left-alone
  (let [{:keys [port seen]} (recording-summariser {:text "s"})
        r (acon/next-messages-acon 4 (history 1) {:summariser port :epoch policy
                                                  :epoch-state (atom {:last-boundary 0})})]
    (is (= :acon/nothing-to-compress (:fallback r)))
    (is (empty? @seen))))
