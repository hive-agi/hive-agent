(ns hive-agent.swarm.wip-test
  "The admission decision: the limit by memory state, the order of the line, the
   starts over the limit, the refusals, and that everybody gets an answer."
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [hive-agent.swarm.wip :as wip]))

(def ^:private minute 60000)

(def ^:private defaults (wip/read-limits {:enabled? true}))

(defn- places
  ([ok tight low] (places ok tight low 2))
  ([ok tight low overshoot]
   (wip/read-limits {:places {:ok ok :tight tight :low low} :overshoot-places overshoot})))

(def ^:private limits
  "Three builder places at :ok, so that a full host stays readable."
  (places 3 2 1))

(def ^:private ok {:state :ok})
(def ^:private low {:state :low})

(defn- builder [id swarm & [more]]
  (merge {:id id :swarm swarm :kind :builder :priority :medium :ancestors #{} :at 0} more))

(defn- reader [id swarm & [more]] (assoc (builder id swarm more) :kind :reader))

(defn- host
  ([running waiting] (host running waiting 0))
  ([running waiting now] {:running running :waiting waiting :now now}))

(defn- answers
  "The look at `host` as ids: {:start [[id rule]] :refuse [[id rule]] :waiting [id]}."
  [limits snapshot host]
  (let [{:keys [start refuse waiting]} (wip/next-admitted limits snapshot host)
        named (juxt (comp :id :request) :rule)]
    {:start (mapv named start) :refuse (mapv named refuse) :waiting (mapv :id waiting)}))

(defn- started [limits snapshot host] (mapv first (:start (answers limits snapshot host))))

(def ^:private full [(builder "r1" "a") (builder "r2" "a") (builder "r3" "a")])

;; --- capacity ---------------------------------------------------------------

(deftest capacity-follows-the-host
  (are [snapshot total builders] (= [total builders]
                                    ((juxt :total :builders) (wip/capacity limits snapshot)))
    :no-reader                             6 6
    ok                                     6 6
    {:state :tight}                        4 4
    low                                    2 2
    {:state :crit}                         0 0
    {:state :ok :load-per-core 1.0}        6 6
    {:state :ok :load-per-core 1.4}        6 4
    {:state :ok :swap-used-pct 90.0}       6 6
    {:state :tight :swap-used-pct 95.0}    4 2
    {:state :low :load-per-core 4.0}       2 2
    {:state :crit :load-per-core 4.0}      0 0))

(deftest the-bounds-of-load-and-swap-come-from-the-limits
  (let [mine (wip/read-limits {:places {:ok 3 :tight 2 :low 1} :max-load-per-core 4 :max-swap-pct 50})]
    (is (= 6 (:builders (wip/capacity mine {:state :ok :load-per-core 3.0}))))
    (is (= 4 (:builders (wip/capacity mine {:state :ok :swap-used-pct 60.0}))))))

(deftest no-reading-counts-as-tight
  (doseq [snapshot [nil {} {:state nil} {:state :unknown}]]
    (is (= [:tight false 4] ((juxt :state :reading? :total) (wip/capacity limits snapshot))))
    (is (str/includes? (:reason (wip/decide limits snapshot (host (pop full) []) (builder "x" "b")))
                       "no reading")))
  (is (true? (:reading? (wip/capacity limits :no-reader)))))

;; --- the decision -----------------------------------------------------------

(deftest a-request-within-the-limit-starts
  (is (= {:decision :admit :rule :fits :used 4 :limit 6 :state :ok}
         (wip/decide limits ok (host (pop full) []) (builder "x" "b")))))

(deftest a-reader-costs-less-than-a-builder
  (let [running [(builder "r1" "a") (builder "r2" "a") (reader "r3" "a")]]
    (is (= ["x"] (started limits ok (host running [(reader "x" "b")]))))
    (is (= []    (started limits ok (host running [(builder "x" "b")]))))))

(deftest a-reason-names-the-rule-that-holds-the-request-back
  (let [reason (fn [limits snapshot host request]
                 (let [{:keys [decision place rule reason]} (wip/decide limits snapshot host request)]
                   [decision place rule reason]))]
    (are [expected actual] (= expected actual)
      [:queue 1 :limit "the lings at work hold 6 units; at host memory ok the limit is 6"]
      (reason limits ok (host full []) (builder "x" "b"))

      [:queue 2 :limit "the lings at work hold 6 units; at host memory ok the limit is 6; 1 ahead in the line"]
      (reason limits ok (host full [(builder "w" "b")]) (builder "x" "c" {:at 1}))

      [:queue 2 :line "it would fit, but nobody overtakes w, the head of the line; 1 ahead in the line"]
      (reason limits ok (host [(builder "r1" "a") (builder "r2" "a") (reader "r3" "a")] [(builder "w" "b")])
              (reader "x" "c" {:at 1}))

      [:queue 1 :crit "host memory is crit, so nothing starts"]
      (reason limits {:state :crit} (host [] []) (reader "x" "b"))

      [:queue 1 :load "builders may hold 4 units while load and swap are high"]
      (reason limits {:state :ok :load-per-core 2.0 :swap-used-pct 99.0} (host (pop full) []) (builder "x" "b"))

      [:queue 1 :limit "p, q, s start first; the lings at work hold 6 units; at host memory low the limit is 6"]
      (reason defaults low (host [] (mapv #(builder %1 "a" {:at %2}) ["p" "q" "s"] [1 2 3]))
              (builder "x" "a" {:at 4}))

      [:queue 2 :share "swarm a holds 4 units, its share is 3, so it waits behind the other swarms; 1 ahead in the line"]
      (reason limits ok (host [(builder "a1" "a") (builder "a2" "a") (builder "b1" "b")] [(builder "b2" "b" {:at 9})])
              (builder "a3" "a")))))

(deftest the-share-holds-nobody-back-without-another-swarm-ahead
  (let [rule #(:rule (wip/decide %1 ok (host %2 %3 1) (builder "x" "a" {:at 1})))
        ten  (mapv #(builder (str "r" %) "a") (range 10))]
    (testing "one swarm alone on a full host"
      (is (= :limit (rule limits full [(builder "w" "a")])))
      (is (= :limit (rule defaults ten [(builder "w" "a")]))))
    (testing "another swarm works, but everybody ahead is of the same swarm"
      (is (= :limit (rule limits [(builder "a1" "a") (builder "a2" "a") (builder "b1" "b")] [(builder "w" "a")]))))
    (testing "another swarm is ahead by its priority, not by the share it holds too"
      (is (= :limit (rule (places 4 2 1)
                          [(builder "a1" "a") (builder "a2" "a") (builder "b1" "b") (builder "b2" "b")]
                          [(builder "w" "b" {:priority :high})]))))))

(deftest load-does-not-hold-back-a-reader
  (is (= ["x"] (started limits {:state :ok :load-per-core 2.0} (host (pop full) [(reader "x" "b")])))))

(deftest an-id-that-waits-or-runs-is-refused-by-name
  (are [running waiting]
       (let [{:keys [decision rule reason]} (wip/decide limits ok (host running waiting) (builder "x" "a"))]
         (and (= [:refuse :twice] [decision rule]) (str/includes? reason "named x")))
    [] [(reader "x" "b")]
    [(builder "x" "b")] [])
  (testing "in the line the first one keeps its place"
    (is (= {:start [["x" :fits]] :refuse [["x" :twice] ["r1" :twice]] :waiting []}
           (answers limits ok (host [(builder "r1" "a")]
                                    [(builder "x" "a") (reader "x" "b" {:at 2}) (builder "r1" "c")]))))))

;; --- the line ---------------------------------------------------------------

(deftest priority-comes-first-then-age
  (is (= ["high" "old" "new" "low"]
         (started limits ok (host [] [(reader "new" "a" {:at 3})
                                      (reader "low" "a" {:priority :low})
                                      (reader "old" "a" {:at 1})
                                      (reader "high" "a" {:at 9 :priority :high})])))))

(deftest no-priority-reads-as-medium
  (is (= ["none" "medium" "low"]
         (started limits ok (host [] [(reader "low" "a" {:priority :low})
                                      (reader "medium" "a" {:at 2})
                                      (reader "none" "a" {:at 1 :priority nil})])))))

(deftest each-aging-time-raises-the-priority-one-level
  (let [first-at (fn [now] (first (started defaults low
                                           (host [(builder "r1" "a") (builder "r2" "b")]
                                                 [(builder "was-low" "c" {:priority :low})
                                                  (builder "high" "d" {:priority :high :at (- now minute)})
                                                  (builder "medium" "e" {:at (- now minute)})]
                                                 now))))]
    (is (= "high" (first-at (* 39 minute))))
    (is (= "was-low" (first-at (* 40 minute))))))

(deftest a-clock-that-runs-ahead-costs-no-priority
  (is (= ["high" "medium"]
         (started limits ok (host [] [(reader "medium" "a")
                                      (reader "high" "a" {:priority :high :at (* 60 minute)})])))))

(deftest who-asks-in-the-same-moment-starts-in-the-order-of-asking
  (let [waiting (reduce #(:waiting (wip/enqueue %1 %2)) [] [(builder "z-first" "a" {:at 5}) (builder "a-second" "a" {:at 5})])]
    (is (= ["z-first"] (started (places 1 1 1) ok (host [] waiting))))
    (is (= ["z-first"] (started (places 1 1 1) ok (host [] (vec (rseq waiting))))))))

(deftest a-swarm-with-its-share-waits-behind-another
  (let [waiting [(builder "a3" "a" {:priority :high}) (builder "b1" "b" {:at 9 :priority :low})]]
    (is (= ["b1"] (started limits ok (host (pop full) waiting))))
    (is (= ["a3"] (started limits ok (host (pop full) (pop waiting))))
        "alone on the host it may take every place"))
  (testing "at exactly its share"
    (is (= ["b2"] (started (places 4 2 1) ok
                           (host [(builder "a1" "a") (builder "a2" "a") (builder "b1" "b")]
                                 [(builder "a3" "a" {:priority :high}) (builder "b2" "b" {:at 2})]))))))

(deftest a-share-is-at-least-one-builder
  (is (= ["a2"] (started limits ok
                         (host [(reader "a1" "a") (builder "b1" "b")]
                               [(builder "a2" "a") (builder "c1" "c" {:at 5}) (builder "d1" "d" {:at 6})
                                (builder "e1" "e" {:at 7}) (builder "f1" "f" {:at 8}) (builder "g1" "g" {:at 9})])))
      "seven swarms at six units: a reader is less than a share"))

(deftest a-cheaper-request-never-overtakes-the-head
  (is (= [] (started limits ok (host [(builder "r1" "a") (builder "r2" "a") (reader "r3" "a")]
                                     [(builder "head" "b") (reader "cheap" "b" {:at 2})]))))
  (testing "nor when only load holds the head back"
    (is (= [] (started (places 4 2 1) {:state :ok :load-per-core 2.0}
                       (host (pop full) [(builder "head" "b") (reader "cheap" "b" {:at 2})]))))))

(deftest an-id-waits-once
  (let [x (builder "x" "a")
        q (:waiting (wip/enqueue [] x))]
    (is (= {:waiting [(assoc x :arrival 1)] :refuse []} (wip/enqueue [] x)))
    (testing "the second is refused by name, not dropped"
      (let [again (builder "x" "b" {:at 7})]
        (is (= {:waiting q
                :refuse  [{:request again :rule :twice
                           :reason  "a ling named x already waits or runs; use another name"}]}
               (wip/enqueue q again)))))
    (is (= [] (wip/cancel q "x")))
    (is (= q (wip/cancel q "y")))))
