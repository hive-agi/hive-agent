(ns hive-agent.swarm.wip-flow-test
  "The admission decision over time: leads that hold a place while they wait for
   helpers, swarms that never stop asking, and an answer for everybody."
  (:require [clojure.set :as set]
            [clojure.test :refer [are deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.wip :as wip]))

(def ^:private minute 60000)

(def ^:private defaults (wip/read-limits {:enabled? true}))

(defn- places [ok overshoot]
  (wip/read-limits {:places {:ok ok} :overshoot-places overshoot}))

(defn- builder [id swarm & [more]]
  (merge {:id id :swarm swarm :kind :builder :priority :medium :ancestors #{} :at 0} more))

(defn- reader [id swarm & [more]] (assoc (builder id swarm more) :kind :reader))

(defn- helper
  "A helper `id` that `lead` asks for, `more` on top."
  [id {:keys [swarm ancestors] lead :id} & [more]]
  (builder id swarm (merge {:ancestors (conj (set ancestors) lead)} more)))

(defn- line-up
  "`requests` put in the line behind `waiting`, in this order."
  [waiting requests]
  (reduce #(:waiting (wip/enqueue %1 %2)) waiting requests))

(defn- answers [limits snapshot host]
  (let [{:keys [start refuse waiting]} (wip/next-admitted limits snapshot host)
        named (juxt (comp :id :request) :rule)]
    {:start (mapv named start) :refuse (mapv named refuse) :waiting (mapv :id waiting)}))

;; --- one look ---------------------------------------------------------------

(def ^:private leads (mapv #(builder (str "L" %) "a") (range 3)))

(def ^:private low {:state :low})

(deftest the-overshoot-goes-to-a-helper-not-to-the-head
  (let [waiting (conj (mapv #(helper (str "h" %) (leads %) {:priority :high}) (range 3))
                      (builder "x" "b" {:priority :low :at 99}))]
    (is (= {:start [["h0" :deadlock]] :refuse [] :waiting ["x" "h1" "h2"]}
           (answers defaults low {:running leads :waiting waiting :now 99})))
    (is (= {:start [] :refuse [] :waiting ["x" "h0" "h1" "h2"]}
           (answers defaults {:state :crit} {:running leads :waiting waiting :now 99}))
        "never at crit")))

(deftest the-deepest-helper-of-the-swarm-is-the-one-that-starts
  (let [[l m n] [(builder "L" "a") (builder "M" "a" {:ancestors #{"L"}}) (builder "N" "a" {:ancestors #{"L" "M"}})]
        waiting [(helper "for-l" l {:priority :high}) (helper "for-m" m) (helper "for-n" n {:priority :low})]]
    (is (= [["for-n" :deadlock]]
           (:start (answers defaults low {:running [l m n] :waiting waiting :now 0}))))))

(deftest a-ling-that-works-is-waited-for
  (is (= {:start [] :refuse [] :waiting ["h0" "h1"]}
         (answers defaults low {:running leads :now 0
                                :waiting [(helper "h0" (leads 0)) (helper "h1" (leads 1))]}))
      "L2 asked for nobody")
  (testing "and a waiting request of another swarm says nothing about this one"
    (is (= [] (:start (answers defaults low {:running leads :now 0
                                             :waiting [(helper "h0" (leads 0))
                                                       (builder "x" "b" {:ancestors #{"L0" "L1" "L2"}})]}))))))

(deftest two-swarms-that-wait-for-each-other-go-on
  (let [la (builder "LA" "a")]
    (is (= [["h" :deadlock]]
           (:start (answers (places 2 2) {:state :ok}
                            {:running [la (builder "LB" "b")] :waiting [(helper "h" la)] :now 0}))))))

(deftest an-owed-helper-over-the-ceiling-is-refused-with-advice
  (let [host   {:running leads :waiting [] :now 0}
        h      (helper "h" (leads 0) {:ancestors #{"L0" "L1" "L2"}})
        decide #(wip/decide (places 3 %) {:state :ok} host h)]
    (is (= {:decision :admit :rule :deadlock :used 6 :limit 6 :state :ok} (decide 1)))
    (is (= {:decision :refuse :rule :ceiling :used 6 :limit 6 :state :ok
            :reason (str "the lings at work hold 6 units, and h would pass the most that may run now, 6. "
                         "Do the work in the ling that asked, and do not send this spawn again now")}
           (decide 0)))))

(deftest the-head-goes-first-when-the-owed-helper-still-fits-after-it
  (let [lead (builder "L" "a")
        host {:running [lead] :waiting [(builder "x" "c") (helper "h2" lead {:at 1})] :now 1}]
    (is (= [["x" :fits] ["h2" :deadlock]] (:start (answers (places 2 2) {:state :ok} host))))
    (testing "else the helper goes first while the head is young"
      (is (= [["h2" :deadlock]] (:start (answers (places 2 0) {:state :ok} host)))))
    (testing "and the head goes first when it is old"
      (is (= {:start [["x" :fits]] :refuse [["h2" :ceiling]] :waiting []}
             (answers (places 2 0) {:state :ok} (assoc host :now (inc (* 20 minute)))))))))

(deftest an-old-head-stops-the-starts-over-the-limit
  (let [la      (builder "La" "a")
        running [la (builder "Lb" "a") (builder "w" "b") (reader "r" "b")]
        h       (assoc (helper "h" la) :kind :reader :ancestors #{"La" "Lb"})
        look    (fn [now] (wip/next-admitted (places 2 2) {:state :ok}
                                             {:running running :now now
                                              :waiting [(builder "x" "c") (assoc h :at now)]}))
        old     (look (inc (* 20 minute)))]
    (is (= ["h"] (map (comp :id :request) (:start (look (* 20 minute)))))
        "a young head changes nothing")
    (is (= {:start [] :waiting ["x"]}
           {:start (:start old) :waiting (map :id (:waiting old))}))
    (is (= [[:head-waits (str "x is first in the line and has waited 20 min, so no helper starts before it. "
                              "Do the work in the ling that asked, and do not send this spawn again now")]]
           (map (juxt :rule :reason) (:refuse old))))))

(deftest an-old-head-may-use-the-overshoot-itself
  (let [running (mapv #(builder (str "L" %) "a") (range 6))
        host    #(hash-map :running running :waiting [(builder "x" "b")] :now %)]
    (doseq [snapshot [{:state :tight} nil]]
      (is (= [] (:start (answers defaults snapshot (host (* 20 minute))))))
      (is (= [["x" :old-head]] (:start (answers defaults snapshot (host (inc (* 20 minute))))))))))

(deftest under-strain-an-old-builder-at-the-head-keeps-to-the-limit
  (let [now  (* 21 minute)
        look (fn [snapshot waiting] (answers defaults snapshot {:running leads :waiting waiting :now now}))
        x    (builder "x" "b")]
    (doseq [strain [{:swap-used-pct 99.0} {:load-per-core 3.0} {:swap-used-pct 99.0 :load-per-core 3.0}]]
      (is (= {:start [] :refuse [] :waiting ["x"]} (look (merge {:state :tight} strain) [x])) (pr-str strain))
      (testing "an owed helper may still pass the limit"
        (is (= [["h" :deadlock]]
               (:start (look (merge {:state :tight} strain)
                             [(helper "h" (leads 0) {:ancestors #{"L0" "L1" "L2"} :at now})]))))))
    (is (= [["x" :fits]] (:start (look {:state :tight :swap-used-pct 10.0} [x]))))
    (testing "a reader starts no JVM, so the strain does not hold it back"
      (let [six (mapv #(reader (str "r" %) "a") (range 12))]
        (is (= [["q" :old-head]]
               (:start (answers defaults {:state :tight :swap-used-pct 99.0}
                                {:running six :waiting [(reader "q" "b")] :now now}))))))))

(deftest at-low-memory-only-an-owed-helper-passes-the-limit
  (let [now     (* 21 minute)
        h       (helper "h" (leads 0) {:ancestors #{"L0" "L1" "L2"} :at now})
        look    #(answers defaults low {:running leads :waiting % :now now})]
    (is (= {:start [] :refuse [] :waiting ["x"]} (look [(builder "x" "b")])))
    (is (= {:start [] :refuse [["h" :head-waits]] :waiting ["x"]} (look [(builder "x" "b") h]))
        "no helper passes the old head either")
    (is (= {:start [["h" :deadlock]] :refuse [] :waiting ["x"]} (look [(builder "x" "b" {:at now}) h])))))

(deftest of-the-owed-helpers-the-first-in-the-line-goes-first
  (let [[la lb :as both] [(builder "LA" "a") (builder "LB" "b")]
        waiting [(helper "ha" la {:priority :low :at 100}) (helper "hb" lb {:priority :high})]]
    (doseq [running [both (vec (rseq both))]]
      (is (= {:start [["hb" :deadlock]] :refuse [["ha" :ceiling]] :waiting []}
             (answers (places 2 1) {:state :ok} {:running running :waiting waiting :now 100})))))
  (testing "whichever of four swarms that is"
    (let [four (mapv #(builder (str "L" %) (str "s" %)) (range 4))]
      (doseq [oldest (range 4)]
        (is (= [(str "h" oldest) :deadlock]
               (first (:start (answers (places 4 1) {:state :ok}
                                       {:running four :now 9
                                        :waiting (mapv #(helper (str "h" %) (four %) {:at (if (= oldest %) 0 9)})
                                                       (range 4))})))))))))

(deftest a-refusal-names-the-bound-that-holds
  (is (= ["the lings at work hold 4 units, and h would pass the most that may run now, 4 for builders. Do the work in the ling that asked, and do not send this spawn again now"]
         (map :reason (:refuse (wip/next-admitted (wip/read-limits {:places {:ok 3 :tight 2} :overshoot-places 0})
                                                  {:state :ok :load-per-core 2.0}
                                                  {:running (pop leads) :now 0
                                                   :waiting [(helper "h" (leads 0) {:ancestors #{"L0" "L1"}})]}))))
      "six units would fit, but load leaves four to builders"))

(deftest the-head-is-not-held-back-by-who-names-it-as-ancestor
  (testing "x ended, its helper k still waits, and x is asked for again"
    (is (= {:start [["x" :fits]] :refuse [["k" :ceiling]] :waiting []}
           (answers (places 1 0) {:state :ok}
                    {:running [] :now 1
                     :waiting [(builder "x" "a" {:at 1}) (builder "k" "a" {:ancestors #{"x"} :priority :low})]})))
    (is (= [["x" :fits]]
           (:start (answers defaults {:state :ok :load-per-core 2.0}
                            {:running (mapv #(builder (str "b" %) "b") (range 8)) :now 1
                             :waiting [(reader "x" "a") (builder "k" "a" {:ancestors #{"x"} :at 1})]}))))))

(deftest an-owed-head-counts-once
  (let [lead (builder "L" "a")]
    (is (= [["h" :fits]]
           (:start (answers (places 2 0) {:state :ok} {:running [lead] :waiting [(helper "h" lead)] :now 0}))))))

(deftest a-refusal-says-when-the-host-gives-no-reading
  (let [eight   (mapv #(builder (str "L" %) "a") (range 8))
        ids     (into #{} (map :id) eight)
        reasons (fn [waiting now]
                  (->> (wip/next-admitted defaults nil {:running eight :waiting waiting :now now})
                       :refuse (map (juxt :rule :reason))))
        unread  "the host gives no reading, which counts as tight; "
        advice  ". Do the work in the ling that asked, and do not send this spawn again now"]
    (is (= [[:ceiling (str unread "the lings at work hold 16 units, and h would pass the most that may run now, 16" advice)]]
           (reasons [(helper "h" (eight 0) {:ancestors ids})] 0)))
    (is (= [[:head-waits (str unread "x is first in the line and has waited 21 min, so no helper starts before it" advice)]]
           (reasons [(builder "x" "b") (helper "h" (eight 0) {:ancestors ids :at (* 21 minute)})] (* 21 minute))))
    (is (= [[:waited (str unread "h has waited 11 min for a place while the ling that asked holds one" advice)]]
           (reasons [(helper "h" (eight 0))] (* 11 minute))))
    (is (= [[:twice "a ling named L0 already waits or runs; use another name"]]
           (reasons [(builder "L0" "b")] 0)))))

(deftest an-old-helper-at-the-head-is-not-told-to-wait-for-itself
  (is (= {:start [] :refuse [["h" :ceiling]] :waiting []}
         (answers (places 3 0) {:state :ok}
                  {:running leads :now (* 21 minute)
                   :waiting [(helper "h" (leads 0) {:ancestors #{"L0" "L1" "L2"}})]}))))

(deftest a-helper-that-waits-too-long-is-refused
  (doseq [snapshot [low {:state :crit}]]
    (let [look #(wip/next-admitted defaults snapshot
                                   {:running leads :now %
                                    :waiting [(helper "h" (leads 0)) (builder "x" "b" {:at %})]})]
      (is (= [] (:refuse (look (* 10 minute)))))
      (is (= [["h" :waited (str "h has waited 10 min for a place while the ling that asked holds one. "
                                "Do the work in the ling that asked, and do not send this spawn again now")]]
             (map (juxt (comp :id :request) :rule :reason) (:refuse (look (inc (* 10 minute)))))))
      (is (= ["x"] (map :id (:waiting (look (inc (* 10 minute))))))
          "x is nobody's helper"))))

;; --- over time --------------------------------------------------------------

(defn- needed
  "The ids of the lings that wait for a descendant."
  [{:keys [running waiting]}]
  (into #{} (mapcat :ancestors) (concat running waiting)))

(defn- run-rounds
  "One look a minute. After each look `ask` answers the new requests that follow
   from the host and those who just started, then the first ling that nobody of
   its own descendants keeps, and that is not in `stay`, ends.
   {:asked {id round} :answered {id [round answer]} :peak units}."
  [{:keys [limits snapshot running waiting ask stay rounds] :or {stay #{} ask (constantly nil)}}]
  (loop [n 0, running (vec running), waiting (line-up [] waiting)
         seen {:asked (zipmap (map :id waiting) (repeat 0)) :answered {} :peak 0}]
    (if (= n rounds)
      seen
      (let [now    (* n minute)
            {:keys [start refuse] left :waiting}
            (wip/next-admitted limits snapshot {:running running :waiting waiting :now now})
            begun  (mapv :request start)
            busy   (into running begun)
            answer (fn [kind] (fn [{:keys [request]}] [(:id request) [n kind]]))
            seen   (-> seen
                       (update :peak max (wip/units limits busy))
                       (update :answered into (map (answer :start)) start)
                       (update :answered into (map (answer :refuse)) refuse))
            new    (ask {:n n :now now :running busy :waiting left :begun begun})
            line   (line-up left new)
            keeps  (into stay (needed {:running busy :waiting line}))
            gone   (first (remove (comp keeps :id) busy))]
        (recur (inc n) (filterv #(not= (:id gone) (:id %)) busy) line
               (update seen :asked into (map #(vector (:id %) n)) new))))))

(defn- refill
  "`swarm` asks for `more` like builders whenever fewer than two of it wait."
  [swarm more]
  (fn [{:keys [n now waiting]}]
    (when (< (count (filter #(= swarm (:swarm %)) waiting)) 2)
      [(builder (str swarm "-" n) swarm (assoc more :at now))])))

(defn- children
  "Every ling above `depth` that starts asks for `fan` helpers at once."
  [fan depth]
  (fn [{:keys [begun now]}]
    (for [lead begun, i (range fan)
          :when (and (= "a" (:swarm lead)) (< (inc (count (:ancestors lead))) depth))]
      (helper (str (:id lead) "." i) lead {:at now}))))

(defn- ask-again
  "Each of `leads` asks for its next helper as soon as it has none."
  [leads]
  (fn [{:keys [n now] :as host}]
    (for [{:keys [id] :as lead} leads :when (not ((needed host) id))]
      (helper (str id "." n) lead {:at now}))))

(defn beside-a-working-swarm
  "B1: L and M wait for h while swarm b never stops."
  [rounds]
  (let [l (builder "L" "a") m (helper "M" l)]
    (run-rounds {:limits defaults :snapshot low :rounds rounds
                 :running [l m (builder "b0" "b")]
                 :waiting [(helper "h" m {:priority :high}) (builder "bq" "b" {:priority :low :at 1})]
                 :ask (refill "b" {:priority :low})})))

(defn five-leads-beside-a-working-swarm
  "B1 at :ok: five leads of a, each with one helper, and an endless swarm b."
  [rounds]
  (let [ls (mapv #(builder (str "L" %) "a") (range 5))]
    (run-rounds {:limits defaults :snapshot {:state :ok} :rounds rounds
                 :running (into ls (map #(builder (str "b" %) "b")) (range 5))
                 :waiting (conj (mapv #(helper (str "h" %) (ls %) {:priority :high}) (range 5))
                                (builder "bq" "b" {:priority :low :at 1}))
                 :ask (refill "b" {:priority :low})})))

(defn three-leads-and-a-stranger
  "B2: three leads with a helper each, and an endless swarm b."
  [rounds]
  (run-rounds {:limits defaults :snapshot low :rounds rounds :running leads
               :waiting (conj (mapv #(helper (str "h" %) (leads %) {:priority :high}) (range 3))
                              (builder "x" "b" {:priority :low :at 99}))
               :ask (refill "b" {:priority :low})}))

(defn chain
  "B3: every helper asks for a helper."
  [rounds]
  (let [c0 (builder "c0" "a") c1 (helper "c1" c0) c2 (helper "c2" c1)]
    (run-rounds {:limits defaults :snapshot low :rounds rounds
                 :running [c0 c1 c2] :waiting [(helper "k" c2)]
                 :ask (children 1 100)})))

(defn tree
  "B3: `roots` leads, and every ling above depth 3 asks for `fan` helpers."
  [state roots fan rounds]
  (run-rounds {:limits defaults :snapshot {:state state} :rounds rounds :running []
               :waiting (mapv #(builder (str "L" %) "a") (range roots))
               :ask (children fan 3)}))

(defn low-priority-stranger
  "N1: three swarms refill with high priority, z waits with medium."
  [rounds]
  (run-rounds {:limits defaults :snapshot low :rounds rounds
               :running (mapv #(builder (str % 0) %) ["c" "d" "e"])
               :waiting [(builder "z" "z")]
               :ask #(mapcat (fn [swarm] ((refill swarm {:priority :high}) %)) ["c" "d" "e"])}))

(defn leads-that-never-stop-asking
  "R9: La and Lb each ask for the next helper when one ends; x waits."
  [overshoot rounds]
  (let [[la lb :as both] [(builder "La" "a") (builder "Lb" "a")]]
    (run-rounds {:limits (places 2 overshoot) :snapshot {:state :ok} :rounds rounds
                 :stay #{"La" "Lb"} :running [la lb (helper "ha" la) (helper "hb" lb)]
                 :waiting [(builder "x" "c")]
                 :ask (ask-again both)})))

(defn siblings-that-wait-for-a-message
  "R10: L0 asks for h; L1 and L2 stay and ask for nobody."
  [rounds]
  (run-rounds {:limits defaults :snapshot low :rounds rounds :stay #{"L1" "L2"}
               :running leads :waiting [(helper "h" (leads 0))]}))

(deftest nobody-in-a-counterexample-waits-for-ever
  (are [id answer flow] (= answer (get-in flow [:answered id]))
    "h"  [0 :start]    (beside-a-working-swarm 5)
    "h0" [0 :start]    (five-leads-beside-a-working-swarm 5)
    "h0" [0 :start]    (three-leads-and-a-stranger 5)
    "x"  [21 :start]   (leads-that-never-stop-asking 2 30)
    "h"  [11 :refuse]  (siblings-that-wait-for-a-message 20))
  (testing "every helper of the leads gets its answer"
    (are [ids flow] (set/subset? ids (set (keys (:answered flow))))
      #{"h0" "h1" "h2" "h3" "h4"} (five-leads-beside-a-working-swarm 60)
      #{"h0" "h1" "h2" "x"}       (three-leads-and-a-stranger 60)
      #{"z"}                      (low-priority-stranger 40))))

(deftest helpers-of-helpers-never-pass-the-ceiling
  (are [peak flow] (= peak (:peak flow))
    10 (chain 200)
    10 (tree :low 6 6 600)
    10 (tree :low 3 2 200)
    22 (tree :ok 6 6 600))
  (is (= [2 :refuse] (get-in (chain 5) [:answered "k.0.0"]))
      "the first helper over the ceiling is refused"))

(defn three-busy-swarms
  "Each of three swarms asks every minute, so the line grows older than 20 min."
  [state rounds]
  (run-rounds {:limits defaults :snapshot {:state state} :rounds rounds :running [] :waiting []
               :ask (fn [{:keys [n now]}] (map #(builder (str % n) % {:at now}) ["a" "b" "c"]))}))

(deftest a-long-line-does-not-pass-the-limit-at-low-memory
  (is (= 6 (:peak (three-busy-swarms :low 90))))
  (is (= 16 (:peak (three-busy-swarms :tight 90)))
      "a better state gives the old head the overshoot"))

(defn a-share-that-never-comes-free
  "a1 and a2 hold more than the share of swarm a and stay; x of a is no helper."
  [stay rounds]
  (run-rounds {:limits defaults :snapshot low :rounds rounds :stay stay
               :running [(builder "a1" "a") (builder "a2" "a") (builder "b0" "b")]
               :waiting [(builder "x" "a") (builder "bq" "b")]
               :ask (refill "b" {})}))

(deftest lings-that-never-end-are-what-is-left
  (testing "as the docstring says"
    (is (nil? (get-in (leads-that-never-stop-asking 0 100) [:answered "x"])))
    (is (nil? (get-in (a-share-that-never-comes-free #{"a1" "a2"} 100) [:answered "x"]))))
  (testing "and nothing is left once they end"
    (is (= :start (second (get-in (a-share-that-never-comes-free #{} 100) [:answered "x"]))))))

;; --- properties: one look ---------------------------------------------------

(def ^:private gen-limits
  (gen/let [[ok tight low] (gen/elements [[3 2 1] [4 2 1] [6 4 2]])
            overshoot      (gen/choose 0 2)]
    (wip/read-limits {:places {:ok ok :tight tight :low low} :overshoot-places overshoot
                      :aging-ms (* 4 minute) :helper-wait-ms (* 3 minute)})))

(def ^:private gen-snapshot
  (gen/one-of [(gen/elements [nil :no-reader])
               (gen/hash-map :state (gen/elements [:ok :tight :low :crit])
                             :load-per-core (gen/elements [nil 0.5 3.0])
                             :swap-used-pct (gen/elements [nil 10.0 99.0]))]))

(def ^:private gen-ling
  (gen/hash-map :swarm (gen/elements ["a" "b" "c"]) :kind (gen/elements [:builder :reader])))

(defn- numbered [prefix lings] (vec (map-indexed #(assoc %2 :id (str prefix %1)) lings)))

(def ^:private gen-host
  (gen/let [running (gen/fmap (partial numbered "r") (gen/vector gen-ling 0 6))
            waiting (gen/vector
                     (gen/let [ling gen-ling
                               more (gen/hash-map
                                     :priority (gen/elements [:high :medium :low nil])
                                     :ancestors (gen/set (gen/elements ["r0" "r1" "r2" "r3" "w0" "w1"]))
                                     :at (gen/fmap #(* minute %) (gen/choose 0 9)))]
                       (merge ling more))
                     0 8)]
    {:running running :waiting (line-up [] (numbered "w" waiting)) :now (* 9 minute)}))

(defn- builders [lings] (filterv #(= :builder (:kind %)) lings))

(defspec everybody-who-asked-is-answered-once 300
  (prop/for-all [limits gen-limits, snapshot gen-snapshot, host gen-host, twin? gen/boolean]
    (let [asked (cond-> (:waiting host) twin? (into (take 2 (:waiting host))))
          {:keys [start refuse waiting]} (wip/next-admitted limits snapshot (assoc host :waiting asked))]
      (= (sort (map :id asked))
         (sort (concat (map (comp :id :request) (concat start refuse)) (map :id waiting)))))))

(defspec no-start-passes-the-ceiling-whatever-its-rule 500
  (prop/for-all [limits gen-limits, snapshot gen-snapshot, host gen-host]
    (let [{:keys [state total] :as capacity} (wip/capacity limits snapshot)
          over   (* 2 (:overshoot-places limits))
          within (fn [bound lings] (<= (wip/units limits lings) bound))]
      (loop [running (:running host), [{:keys [request rule]} & more] (:start (wip/next-admitted limits snapshot host))]
        (or (nil? request)
            (let [after (conj running request)]
              (and (not= :crit state)
                   (not= [:low :old-head] [state rule])
                   (not (and (= :old-head rule) (= :builder (:kind request)) (seq (:strained capacity))))
                   (within (+ total (if (= :fits rule) 0 over)) after)
                   (or (= :reader (:kind request))
                       (within (+ (:builders capacity) over) (builders after)))
                   (recur after more))))))))

(defspec a-look-leaves-nobody-who-could-go-on 500
  (prop/for-all [limits gen-limits, snapshot gen-snapshot, host gen-host]
    (let [{:keys [start waiting]}        (wip/next-admitted limits snapshot host)
          {:keys [state total] :as room} (wip/capacity limits snapshot)
          running  (into (:running host) (map :request) start)
          head     (first waiting)
          stuck?   (fn [[swarm lings]]
                     (let [awaited (into #{} (comp (filter #(= swarm (:swarm %))) (mapcat :ancestors)) waiting)]
                       (every? (comp awaited :id) lings)))]
      (or (= :crit state)
          (nil? head)
          (and (not-any? stuck? (group-by :swarm running))
               (or (> (wip/units limits (conj running head)) total)
                   (and (= :builder (:kind head))
                        (> (wip/units limits (builders (conj running head))) (:builders room)))))))))

(defspec the-decision-agrees-with-the-look 300
  (prop/for-all [limits gen-limits, snapshot gen-snapshot, host gen-host]
    (or (empty? (:waiting host))
        (let [{:keys [id] :as mine} (peek (:waiting host))
              {:keys [decision place rule]} (wip/decide limits snapshot (update host :waiting pop) mine)
              {:keys [start refuse waiting]} (answers limits snapshot host)]
          (case decision
            :admit  (= rule (get (into {} start) id))
            :refuse (= rule (get (into {} refuse) id))
            :queue  (= id (nth waiting (dec place))))))))

(defspec the-order-of-the-running-lings-changes-no-answer 500
  (prop/for-all [limits gen-limits, snapshot gen-snapshot
                 [host shuffled] (gen/let [host gen-host, running (gen/shuffle (:running host))]
                                   [host (assoc host :running running)])]
    (and (= (wip/next-admitted limits snapshot host) (wip/next-admitted limits snapshot shuffled))
         (or (empty? (:waiting host))
             (let [mine (peek (:waiting host))]
               (apply = (map #(wip/decide limits snapshot (update % :waiting pop) mine) [host shuffled])))))))

(defspec a-reason-names-only-what-holds-the-request-back 500
  (prop/for-all [limits gen-limits, snapshot gen-snapshot, host gen-host]
    (or (empty? (:waiting host))
        (let [{:keys [swarm kind] :as mine} (peek (:waiting host))
              {:keys [rule place reason]} (wip/decide limits snapshot (update host :waiting pop) mine)
              ahead (when place (take (dec place) (:waiting (wip/next-admitted limits snapshot host))))]
          (case rule
            :share (boolean (some #(not= swarm (:swarm %)) ahead))
            :load  (and (= :builder kind) (boolean (re-find #"while (load|swap)" reason)))
            :line  (boolean (seq ahead))
            true)))))

;; --- properties: over time --------------------------------------------------

(def ^:private patience
  "Rounds within which every request must have its answer."
  90)

(defspec every-request-is-started-or-refused-in-time 60
  (prop/for-all [limits  gen-limits
                 snapshot (gen/elements [nil :no-reader low {:state :ok :load-per-core 3.0}])
                 roots   (gen/choose 1 4)
                 fan     (gen/choose 0 3)
                 rivals  (gen/elements [["b"] ["b" "c"]])
                 other   (gen/elements [:high :medium :low])
                 mine    (gen/elements [:high :medium :low])]
    (let [rounds 200
          more   (children fan 3)
          {:keys [asked answered peak]}
          (run-rounds {:limits limits :snapshot snapshot :rounds rounds
                       :running (mapv #(builder (str % "0") %) rivals)
                       :waiting (conj (mapv #(builder (str "L" %) "a" {:priority mine}) (range roots))
                                      (builder "z" "z" {:priority :low}))
                       :ask (fn [host] (into (vec (more host))
                                             (mapcat #((refill % {:priority other}) host)) rivals))})
          in-time? (fn [[id asked-at]]
                     (or (> (+ asked-at patience) rounds)
                         (some-> (first (answered id)) (- asked-at) (<= patience))))]
      (and (every? in-time? asked)
           (<= peak (max (* 2 (count rivals))
                         (:total (wip/ceiling limits (wip/capacity limits snapshot)))))))))
