(ns hive-agent.compress.prune-test
  "Window-pressure pruning: fires only above the trigger, never touches the
   protected tail or a non-tool message, and a pruned result STAYS pruned so the
   prefix is stable between firings."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.compress.prune :as prune]))

(def big (apply str (repeat 4000 "x")))

(defn- history [n]
  (vec (mapcat (fn [i] [{:role "assistant" :content "a"
                         :tool_calls [{:id (str i) :function {:name "bash" :arguments "{}"}}]}
                        {:role "tool" :tool_call_id (str i) :content big}])
               (range n))))

(def p {:window 10000 :trigger 0.7 :prune-to 0.4 :protect-tail-tokens 2500})

(defn- tokens [msgs] (reduce + (map prune/message-tokens msgs)))

(deftest below-the-trigger-nothing-happens
  (let [r (prune/step p (history 5) #{})]
    (is (false? (:fired? r)))
    (is (= (history 5) (:messages r)))))

(deftest above-the-trigger-it-prunes-down-to-the-target
  (let [r (prune/step p (history 10) #{})]
    (is (:fired? r))
    (is (pos? (:pruned-now r)))
    (is (<= (tokens (:messages r)) (* (:prune-to p) (:window p))))))

(deftest the-protected-tail-and-non-tool-messages-are-never-pruned
  (let [h (history 10)
        r (prune/step p h #{})]
    (is (every? #(= "tool" (:role (nth h %))) (:pruned r)))
    (is (= (take-last 4 h) (take-last 4 (:messages r))) "the newest 2500 tokens are intact")))

(deftest a-stub-keeps-the-pairing-fields
  (let [r   (prune/step p (history 10) #{})
        idx (first (:pruned r))
        s   (nth (:messages r) idx)]
    (is (= "tool" (:role s)))
    (is (= (:tool_call_id (nth (history 10) idx)) (:tool_call_id s)))
    (is (re-find #"pruned" (:content s)))))

(deftest pruned-stays-pruned-so-the-prefix-is-stable
  (let [h  (history 10)
        r1 (prune/step p h #{})
        h2 (conj h {:role "user" :content "next"})
        r2 (prune/step p h2 (:pruned r1))]
    (is (false? (:fired? r2)))
    (is (= (:messages r1) (subvec (:messages r2) 0 (count (:messages r1))))
        "the next request extends the previous one: a cache hit")))

(defn- read-history
  "Reads of a.clj, b.clj, a.clj again, then c.clj: the first a.clj is superseded."
  []
  (vec (mapcat (fn [[i path]]
                 [{:role "assistant" :content ""
                   :tool_calls [{:id (str "r" i)
                                 :function {:name "read_file"
                                            :arguments (str "{\"path\":\"" path "\"}")}}]}
                  {:role "tool" :tool_call_id (str "r" i) :content big}])
               (map-indexed vector ["a.clj" "b.clj" "a.clj" "c.clj"]))))

(deftest a-superseded-read-goes-first
  (let [h (read-history)]
    (is (= #{1} (prune/superseded-reads #{"read_file"} h)))
    (let [p* (assoc p :window 5000 :trigger 0.7 :prune-to 0.65 :protect-tail-tokens 0
                    :supersede-first? true :read-tools #{"read_file"})
          oldest (prune/step (assoc p* :supersede-first? false) h #{})
          sup    (prune/step p* h #{})]
      (is (= #{1} (:pruned oldest)) "oldest-first takes index 1 anyway here")
      (is (= #{1} (:pruned sup)))
      (let [h2 (vec (concat (subvec h 2 4) (subvec h 0 2) (subvec h 4)))]
        (is (= #{3} (prune/superseded-reads #{"read_file"} h2)) "order decides which read is stale")
        (is (= #{3} (:pruned (prune/step p* h2 #{}))) "and supersede-first stubs the stale one, not the oldest")))))

(deftest the-reclaim-guard-skips-a-firing-that-cannot-pay-for-itself
  (let [h (history 8)
        guarded (assoc p :protect-tail-tokens 7000 :min-reclaim-tokens 3000)]
    (is (:fired? (prune/step (assoc guarded :min-reclaim-tokens 0) h #{})) "unguarded, it fires for a small reclaim")
    (is (false? (:fired? (prune/step guarded h #{}))) "guarded, it waits")
    (testing "but never lets the request overflow the window"
      (is (:fired? (prune/step guarded (history 12) #{}))))))
