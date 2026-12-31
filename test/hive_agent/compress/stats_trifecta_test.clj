(ns hive-agent.compress.stats-trifecta-test
  "Trifecta for compression counters (hive-agent.compress.stats/add-mask), plus
   the witness that a :mask pass in the loop is counted and that clearing an
   agent's observations clears its counters."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.compress.mask :as mask]
            [hive-agent.compress.observations :as obs]
            [hive-agent.compress.stats :as stats]
            [hive-agent.loop.turn.tool-step :as tool-step]))

(def ^:private original-add stats/add-mask)

(defn- counts-empty-passes [s r]
  (original-add (update s :mask-firings (fnil inc 0)) (assoc r :masked 0)))

(defn- ignores-evicted [s r]
  (assoc (original-add s r) :mask-evicted (:mask-evicted (or s stats/empty-stats))))

(defn- negative-reclaim [s {:keys [before after] :as r}]
  (original-add s (assoc r :before after :after before)))

(def gen-pass
  (gen/let [masked (gen/choose 0 5)
            before (gen/choose 0 20000)
            drop   (gen/choose 0 20000)]
    {:masked masked :before before :after (max 0 (- before drop))}))

(deftrifecta add-mask
  hive-agent.compress.stats/add-mask
  {:golden-path "test/golden/compress/stats-add-mask.edn"
   :apply?      true
   :cases       {:first-firing [nil {:masked 2 :before 5000 :after 2000}]
                 :no-firing    [nil {:masked 0 :before 5000 :after 5000}]
                 :accumulates  [{:mask-firings 1 :mask-evicted 2 :mask-reclaimed-tokens 3000}
                                {:masked 1 :before 4000 :after 3500}]}
   :gen         (gen/tuple (gen/one-of [(gen/return nil) (gen/return stats/empty-stats)]) gen-pass)
   :pred        (fn [s] (every? nat-int? (vals s)))
   :num-tests   200
   :mutations   [["counts empty passes"   counts-empty-passes]
                 ["ignores evicted"       ignores-evicted]
                 ["negative reclaim"      negative-reclaim]]})

(defspec firings-count-only-passes-that-evict 200
  (prop/for-all [passes (gen/vector gen-pass 0 10)]
    (let [s (reduce stats/add-mask nil passes)]
      (and (= (count (filter (comp pos? :masked) passes)) (:mask-firings (or s stats/empty-stats)))
           (= (reduce + 0 (map :masked passes)) (:mask-evicted (or s stats/empty-stats)))))))

;; =============================================================================
;; Regression witness: the loop's mask pass is counted; clear! resets it
;; =============================================================================

(defn- turn [id content]
  [{:role "assistant" :content "" :tool_calls [{:id id :type "function"
                                                :function {:name "read_file" :arguments "{}"}}]}
   {:role "tool" :tool_call_id id :content content}])

(deftest a-mask-firing-in-the-loop-is-counted
  (obs/clear! "stats-agent")
  (let [big     (str/join "\n" (map #(str "settlement line " %) (range 400)))
        history (into [{:role "user" :content "task"}] (mapcat #(turn (str "c" %) big) (range 5)))
        opts    {:mask (assoc mask/default-params :protect-tail 2 :window 4000)}]
    (is (pos? (count (mask/plan history (:mask opts) 4000))) "the fixture is past the trigger")
    (#'tool-step/mask-messages "stats-agent" 3 history opts)
    (is (= 1 (:mask-firings (stats/of "stats-agent"))))
    (is (pos? (:mask-evicted (stats/of "stats-agent"))))
    (is (pos? (:mask-reclaimed-tokens (stats/of "stats-agent"))))
    (obs/clear! "stats-agent")
    (is (= stats/empty-stats (stats/of "stats-agent")))))
