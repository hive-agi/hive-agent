(ns hive-agent.resume.budget-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.resume.budget :as b]))

(defn- orphan [i]
  {:agent (str "rs-w" i "-ling") :run (str "cp-" i "a1c") :turn (* 3 i)
   :termination :runtime-restart
   :worktree (str "/home/alice/PP/hive/.worktrees/hive-knowledge/wm-" i)
   :branch (str "spike/wm-" i) :head "3c9e1f0" :dirty 2 :unpushed 3
   :repl [{:name (str "wm" i) :port (+ 7930 i) :alive? true}]
   :resume (str "swarm agent spawn type=ling name=rs-w" i "-ling cwd=/home/alice/PP/hive/.worktrees/hive-knowledge/wm-" i
                " spawn_mode=headless resume={run_id cp-" i "a1c, prompt <restart note>}")})

(def fixture
  "7 orphaned lings, 2 running, 10 ended, 12 cards, 5 worktrees, 6 waiting
   rows and a 3000-character residue."
  {:resume/parent "coordinator:ac1e1fda" :plan "20261203193048-5199aec9"
   :at "2026-12-03T21:52:10-03:00"
   :receptor {:set? false :note "lost at restart; run: swarm ss tune parent=coordinator:ac1e1fda"}
   :sense-log {:epoch "e1f0" :cursor 4411 :restart-detected? true}
   :orphaned (mapv orphan (range 1 8))
   :running (vec (for [i (range 2)] {:agent (str "rs-run-" i) :state "working" :idle-ms 42000
                                     :run (str "cp-r" i) :card "20261203193105-324ec81a"}))
   :ended (vec (for [i (range 10)] {:agent (str "rs-end-" i) :class "completed" :run (str "cp-e" i)
                                    :line (str "memory 20261203.. written by ling " i)}))
   :cards {:doing (vec (for [i (range 6)] [(str "20261203193104-56dc65d" i) (str "RUN-SPINE-WM-" i " a card title") "since 20:02"]))
           :review (vec (for [i (range 6)] [(str "20261203193105-1cde6ed" i) (str "RUN-SPINE-S" i " another title") "since 19:40"]))
           :next-wave (vec (for [i (range 5)] (str "20261203193105-324ec8" i)))}
   :branches (vec (for [i (range 5)] {:repo "hive-knowledge" :branch (str "spike/wm-" i) :sha "3c9e1f0"
                                      :pushed? (even? i) :ahead i :merged? (< i 2)}))
   :worktrees-unnamed [{:path "/home/alice/PP/hive/.worktrees/hive-mcp/kanban-claim" :owner "rs-w4-claim" :dirty 0}]
   :waiting {:asks (vec (for [i (range 3)] {:ask-id (str "ask-5" i) :agent "rs-w3-kview" :q "merge to staging or wait?"}))
             :cards (vec (for [i (range 3)] [(str "20261203193105-3ab627e" i) "PEDRO DECISION: run-spine choices"]))}
   :residue {:id "20261203213001-aa" :text (apply str (repeat 300 "Alice: no "))}
   :unavailable [{:section :inbox :reason "no non-consuming mail history"}]})

(defn- never-dropped-present? [result text]
  (and (every? #(str/includes? text (str "agent=" (:agent %))) (:orphaned fixture))
       (every? #(str/includes? text (:resume %)) (:orphaned fixture))
       (= (:waiting fixture) (:waiting result))
       (= (:receptor fixture) (:receptor result))
       (= (:unavailable fixture) (:unavailable result))))

(deftest fixture-renders-under-9000
  (let [r    (b/trim fixture 9000)
        text (b/render r)]
    (is (< (count text) 9000))
    (is (= (count text) (:chars r)) "chars is the count of the rendered text")
    (is (not (:over-budget? r)))
    (is (never-dropped-present? r text))
    (testing "the residue beyond its 1200 cap is cut and counted"
      (is (= 1800 (get-in r [:dropped :residue-chars])))
      (is (= "memory get" (get-in r [:rest :residue-chars]))))
    (testing "edn format: :chars is the length of the printed map (decision point 4)"
      (let [e (b/render r :edn)]
        (is (= (count (pr-str e)) (:chars e)))))))

(defn- order-holds?
  "Each later drop step only ran once the earlier ones had nothing left."
  [r]
  (let [d (:dropped r {})]
    (and (or (zero? (:ended d 0)) (empty? (get-in r [:cards :next-wave])))
         (or (zero? (:branches d 0)) (empty? (:ended r)))
         (or (zero? (:card-titles d 0))
             (and (empty? (:ended r)) (not-any? :merged? (:branches r))))
         (or (<= (:residue-chars d 0) 1800)
             (every? #(nil? (second %)) (mapcat val (dissoc (:cards r) :next-wave)))))))

(deftest drops-in-the-stated-order
  (doseq [budget (range 1500 9001 250)]
    (let [r (b/trim fixture budget)]
      (is (order-holds? r) (str "budget " budget " " (:dropped r)))
      (is (or (:over-budget? r) (<= (:chars r) budget)) (str "budget " budget))
      (is (never-dropped-present? r (b/render r)) (str "budget " budget))))
  (testing "a tight budget walks the whole order, each cut counted"
    (let [r (b/trim fixture 4000)]
      (is (= 5 (get-in r [:dropped :next-wave])))
      (is (= 10 (get-in r [:dropped :ended])))
      (is (pos? (get-in r [:dropped :branches] 0)))
      (is (= "swarm ss recent" (get-in r [:rest :ended]))))))

(deftest over-budget-still-lists-never-dropped
  (let [r    (b/trim fixture 500)
        text (b/render r)]
    (is (:over-budget? r))
    (is (> (:chars r) 500))
    (is (str/includes? text "over-budget"))
    (is (never-dropped-present? r text))
    (is (empty? (:ended r)))
    (is (empty? (:running r)))
    (is (nil? (:residue r)))))

(defn- ms-of [f]
  (let [t0 (System/nanoTime) v (f)] [v (/ (- (System/nanoTime) t0) 1e6)]))

(deftest trim-is-linear-in-rows
  (let [rows   (vec (for [i (range 2000)] {:line (apply str (repeat 95 (char (+ 97 (mod i 26)))))}))
        [r ms] (ms-of #(b/trim (assoc fixture :extra rows) 9000))]
    (is (< ms 1000) (str "2000 rows of 100 characters trimmed in " ms " ms"))
    (is (<= (:chars r) 9000))
    (is (= (count (b/render r)) (:chars r)))
    (is (pos? (get-in r [:dropped :extra])))))

(deftest budget-is-clamped-and-reported
  (let [r (b/trim fixture 10000000)]
    (is (= 50000 (:budget r)))
    (is (= 10000000 (:budget-clamped r))))
  (let [r (b/trim fixture 1)]
    (is (= 300 (:budget r)))
    (is (= 1 (:budget-clamped r))))
  (is (nil? (:budget-clamped (b/trim fixture 9000)))))

(deftest edn-format-is-measured-as-edn
  (doseq [budget [300 4000 9000]]
    (let [r (b/trim fixture budget :edn)
          s (pr-str (b/render r :edn))]
      (is (= (count s) (:chars (b/render r :edn))) (str "budget " budget))
      (is (or (<= (count s) budget) (:over-budget? r)) (str "budget " budget " edn " (count s))))))

(deftest more-than-50-orphans-give-one-line-and-the-call
  (let [orph (vec (for [i (range 80)]
                    {:agent (str "a" i) :note (apply str (repeat 300 "n"))
                     :resume (str "swarm agent spawn type=ling name=a" i " resume={run_id cp-" i "}")}))
        r    (b/trim (assoc fixture :orphaned orph) 9000)
        text (b/render r)]
    (is (= 50 (count (:orphaned r))))
    (is (= 30 (get-in r [:dropped :orphaned])))
    (is (every? #(str/includes? text (str "  resume: " (:resume %))) (take 50 orph))
        "every kept resume call whole")
    (is (= 1 (count (re-seq #"30 more orphaned; complete list: project transcript list parent=coordinator:ac1e1fda" text))))))

(deftest a-clipped-row-is-counted
  (let [r (b/trim (assoc-in fixture [:waiting :asks 0 :q] (apply str (repeat 200 "q"))) 9000)]
    (is (= 1 (get-in r [:dropped :clipped])))
    (is (str/includes? (b/render r) "clipped=1"))))

(deftest a-render-that-throws-gives-the-generic-line
  (let [r    (b/trim (b/with-specs (assoc fixture :extra [{:a 1} {:a 2}])
                                   {:extra {:render (fn [row] (if (= 2 (:a row)) (throw (ex-info "x" {})) "ok"))}})
                     9000)
        text (b/render r)]
    (is (str/includes? text "- ok"))
    (is (str/includes? text "- a=2"))
    (is (some #{{:section :extra :reason "render failed: :extra"}} (:unavailable r)))
    (is (= (count text) (:chars r)))))

;; ---------------------------------------------------------------------------
;; Property: never over the budget unless the never-dropped rows alone are
;; ---------------------------------------------------------------------------

(def ^:private gen-text (gen/fmap str/join (gen/vector gen/char-alphanumeric 0 60)))

(def ^:private gen-report
  (gen/let [orphans (gen/vector (gen/hash-map :agent gen-text :run gen-text :resume gen-text :note gen-text) 0 6)
            running (gen/vector (gen/hash-map :agent gen-text :state gen-text) 0 12)
            ended   (gen/vector (gen/hash-map :agent gen-text :line gen-text) 0 15)
            doing   (gen/vector (gen/tuple gen-text gen-text gen-text) 0 15)
            nw      (gen/vector gen-text 0 9)
            brs     (gen/vector (gen/hash-map :branch gen-text :merged? gen/boolean) 0 20)
            asks    (gen/vector (gen/hash-map :ask-id gen-text :q gen-text) 0 4)
            unavail (gen/vector (gen/hash-map :section gen/keyword :reason gen-text) 0 3)
            residue gen-text
            budget  (gen/choose 200 4000)]
    {:report {:resume/parent "c:1" :at "t" :receptor {:set? :unknown}
              :orphaned orphans :running running :ended ended
              :cards {:doing doing :next-wave nw} :branches brs
              :waiting {:asks asks :cards []} :unavailable unavail
              :residue {:id "r" :text (apply str (repeat 20 residue))}}
     :budget budget}))

(defspec render-never-exceeds-budget-unless-said 200
  (prop/for-all [{:keys [report budget]} gen-report]
    (let [r    (b/trim report budget)
          text (b/render r)]
      (and (= (count text) (:chars r))
           (if (:over-budget? r)
             (and (str/includes? text "over-budget")
                  (empty? (:ended r)) (empty? (:running r)) (nil? (:residue r)))
             (<= (count text) (:budget r)))
           (= (:budget r) (max b/min-budget budget))
           (every? #(str/includes? text (str "agent=" (str/replace (str (:agent %)) #"[\r\n]+" " "))) (:orphaned report))
           (= (:waiting report) (:waiting r))
           (= (:unavailable report) (:unavailable r))
           (= (:receptor report) (:receptor r))))))

(def ^:private gen-sections
  "A report plus random extra sections, a budget and a format."
  (gen/let [{:keys [report budget]} gen-report
            extras (gen/map (gen/elements [:alpha :beta :gamma :delta])
                            (gen/vector (gen/hash-map :x gen-text :y gen/large-integer) 0 40)
                            {:max-elements 3})
            fmt    (gen/elements [:text :edn])]
    {:report (merge report extras) :budget budget :fmt fmt}))

(defspec returned-string-fits-or-says-over-budget-in-both-formats 100
  (prop/for-all [{:keys [report budget fmt]} gen-sections]
    (let [r (b/trim report budget fmt)
          s (if (= :edn fmt) (pr-str (b/render r :edn)) (b/render r))
          c (if (= :edn fmt) (:chars (b/render r :edn)) (:chars r))]
      (and (= (count s) c)
           (or (<= (count s) (:budget r)) (true? (:over-budget? r)))))))
