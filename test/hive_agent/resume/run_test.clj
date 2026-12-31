(ns hive-agent.resume.run-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-agent.resume.budget :as budget]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.resume.run :as run]
            [hive-agent.resume.sections :as sections]
            [hive-agent.resume.tool :as tool]))

(def ^:private prefix "resume-run-test-")

(defn- live-threads []
  (->> (keys (Thread/getAllStackTraces))
       (filter #(and (.isAlive ^Thread %)
                     (.startsWith (.getName ^Thread %) prefix)))))

(defn- wait-no-threads
  "True once no test thread is alive, polling up to MS."
  [ms]
  (let [until (+ (System/currentTimeMillis) ms)]
    (loop []
      (cond (empty? (live-threads)) true
            (> (System/currentTimeMillis) until) false
            :else (do (Thread/sleep 20) (recur))))))

(use-fixtures :each (fn [t]
                      (sections/clear!) (run/clear-in-flight!)
                      (t)
                      (sections/clear!) (run/clear-in-flight!)))

(defn- fake-clock
  "A clock that reads ms from an atom, advanced by the sleeping read."
  []
  (let [now (atom 1000000)]
    {:now now :clock (fn [] @now)}))

(defn- sec
  "A section spec providing the one key ID (schema :any unless SCHEMA)."
  ([id timeout-ms read] (sec id timeout-ms read :any))
  ([id timeout-ms read schema]
   (cond-> {:id id :read read :provides {id {:schema schema}}}
     timeout-ms (assoc :timeout-ms timeout-ms))))

(deftest throwing-and-sleeping-sections-are-unavailable
  (let [{:keys [now clock]} (fake-clock)
        sections [(sec :ok 4000 (fn [ctx] {:ok {:parent (:parent ctx)}}))
                  (sec :boom 4000 (fn [_] (throw (ex-info "reader exploded" {}))))
                  (sec :slow 4000
                       (fn [_]
                         ;; the injected clock jumps past the bound; the real
                         ;; wait is the short sleep below
                         (swap! now + 5000)
                         (Thread/sleep 30000) :never))]
        t0  (System/currentTimeMillis)
        ;; one thread: :ok and :boom are finished futures before :slow
        ;; moves the shared clock, so the jump cannot expire their deadlines
        res (run/run-sections sections {:parent "c:1"}
                              {:clock clock :thread-prefix prefix :call-timeout-ms 12000
                               :threads 1})
        dt  (- (System/currentTimeMillis) t0)]
    (is (= {:ok {:parent "c:1"}} (:sections res)))
    (is (= #{{:section :boom :reason "ExceptionInfo: reader exploded"}
             {:section :slow :reason "timeout 4000 ms"}}
           (set (:unavailable res))))
    (testing "the call returns under its bound: injected clock and real time"
      (is (<= (:elapsed-ms res) 12000))
      (is (< dt 2000) (str "real elapsed " dt " ms")))
    (testing "no executor thread survives the call"
      (is (wait-no-threads 1000)))))

(deftest real-timeout-is-short-and-cancels
  (let [t0  (System/currentTimeMillis)
        res (run/run-sections [(sec :slow 150 (fn [_] (Thread/sleep 20000)))
                               (sec :fast nil (fn [_] {:fast 1}))]
                              {} {:thread-prefix prefix})
        dt  (- (System/currentTimeMillis) t0)]
    (is (= {:fast 1} (:sections res)))
    (is (= [{:section :slow :reason "timeout 150 ms"}] (:unavailable res)))
    (is (< dt 2000))
    (is (wait-no-threads 1000))))

(deftest whole-call-bound-wins-over-section-timeouts
  (let [res (run/run-sections [(sec :a 5000 (fn [_] (Thread/sleep 20000)))
                               (sec :b 5000 (fn [_] (Thread/sleep 20000)))]
                              {} {:thread-prefix prefix :call-timeout-ms 200})]
    (is (= #{:a :b} (set (map :section (:unavailable res)))))
    (is (every? #(re-find #"whole-call bound 200 ms" (:reason %)) (:unavailable res)))
    (is (< (:elapsed-ms res) 2000))))

(deftest a-queued-section-says-queued
  (let [release (java.util.concurrent.CountDownLatch. 1)
        res     (run/run-sections [(sec :busy 5000 (fn [_] (.await release 5 java.util.concurrent.TimeUnit/SECONDS) {:busy 1}))
                                   (sec :waits 5000 (fn [_] {:waits 1}))]
                                  {} {:thread-prefix prefix :threads 1 :call-timeout-ms 200})]
    (.countDown release)
    (is (= {:section :waits :reason "queued, whole-call bound 200 ms"}
           (second (:unavailable res))))
    (is (wait-no-threads 1000))))

(defn- default-prefix-threads []
  (->> (keys (Thread/getAllStackTraces))
       (filter #(and (.isAlive ^Thread %)
                     (.startsWith (.getName ^Thread %) run/thread-prefix)))))

(deftest a-read-that-ignores-the-interrupt-holds-one-thread-across-calls
  (let [stop  (java.util.concurrent.CountDownLatch. 1)
        until (+ (System/currentTimeMillis) 20000)
        read  (fn [_]
                ;; ignores the interrupt; ends on the latch, or after 20 s
                (loop []
                  (when-not (or (try (.await stop 10 java.util.concurrent.TimeUnit/MILLISECONDS)
                                     (catch InterruptedException _ false))
                                (> (System/currentTimeMillis) until))
                    (recur)))
                {:stubborn []})
        good  (sec :good nil (fn [_] {:good [1]}))
        before (count (default-prefix-threads))
        t0    (System/currentTimeMillis)
        runs  (vec (for [_ (range 50)]
                     (run/run-sections [(sec :stubborn 100 read) good] {})))
        dt    (- (System/currentTimeMillis) t0)]
    (try
      (is (= [{:section :stubborn :reason "timeout 100 ms"}] (:unavailable (first runs))))
      (is (every? #(= [{:section :stubborn :reason "previous read still running"}] (:unavailable %))
                  (rest runs))
          "the 2nd to 50th calls do not resubmit the section")
      (is (every? #(= {:good [1]} (:sections %)) runs))
      (is (< dt 5000) (str "50 calls in " dt " ms"))
      ;; idle pool workers of the 50 calls exit asynchronously after
      ;; shutdownNow; wait for them, then count what is left
      (let [deadline (+ (System/currentTimeMillis) 2000)]
        (while (and (> (- (count (default-prefix-threads)) before) 1)
                    (< (System/currentTimeMillis) deadline))
          (Thread/sleep 10)))
      (is (<= (- (count (default-prefix-threads)) before) 1)
          "at most one hive-resume-section-* thread alive")
      (is (= #{:stubborn} (run/in-flight-ids)))
      (finally
        (.countDown stop)
        (let [deadline (+ (System/currentTimeMillis) 2000)]
          (while (and (seq (run/in-flight-ids)) (< (System/currentTimeMillis) deadline))
            (Thread/sleep 10)))
        (is (empty? (run/in-flight-ids)) "the read releases its guard when it returns")))))

(deftest no-section-runs-nothing
  (is (= {:sections {} :unavailable [] :elapsed-ms 0} (run/run-sections [] {}))))

(def ^:private good-section
  (sec :good nil (fn [ctx] {:good [{:agent (:parent ctx) :n 1}]})))

(defn- report-of
  "The trimmed edn report of GOOD-SECTION plus BAD for parent c:1."
  [bad opts]
  (tool/report {:parent "c:1" :budget 9000 :format :edn}
               [good-section bad]
               (merge {:thread-prefix prefix} opts)))

(deftest a-lazy-read-is-forced-inside-the-bound
  (testing "5 s per item: the call answers within its bound, the section is unavailable"
    (let [t0 (System/currentTimeMillis)
          r  (report-of (sec :lazy 1000 (fn [_] {:lazy (map #(do (Thread/sleep 5000) {:i %}) (range 10))}))
                        {:call-timeout-ms 2000})
          dt (- (System/currentTimeMillis) t0)]
      (is (< dt 2500) (str "answered in " dt " ms"))
      (is (= [{:section :lazy :reason "timeout 1000 ms"}] (:unavailable r)))
      (is (= [{:agent "c:1" :n 1}] (:good r)))
      (is (not (contains? r :lazy)))
      (is (wait-no-threads 1000))))
  (testing "a lazy seq that throws at item 3 keeps the good section's keys"
    (let [r (report-of (sec :late 1000 (fn [_] {:late (map #(if (= 3 %) (throw (ex-info "late boom" {})) {:i %})
                                                           (range 10))}))
                       {})]
      (is (= [{:section :late :reason "ExceptionInfo: late boom"}] (:unavailable r)))
      (is (= [{:agent "c:1" :n 1}] (:good r)))
      (is (not (contains? r :late))))))

(deftest a-bad-shape-names-the-section-and-leaves-the-rest-whole
  (let [cases [["a vector of vectors for a row key" {:running {}} {:running [["a" "b"]]} "bad shape: :running"]
               ["a vector of vectors for :cards" {:cards {}} {:cards [["a" "b"]]} "bad shape: :cards"]
               ["a map where rows are expected" {:orphaned {}} {:orphaned {:agent "x"}} "bad shape: :orphaned"]
               ["a key outside :provides" {:x {}} {:x [] :y [1]} "bad shape: :y"]
               ["not a map" {:x {}} [1 2] "bad shape: result"]
               [":unavailable" {:x {}} {:unavailable "oops"} "bad shape: :unavailable"]
               [":unavailable rows" {:x {}} {:unavailable [{:section :fake :reason "x"}]} "bad shape: :unavailable"]
               [":dropped" {:x {}} {:dropped [1]} "bad shape: :dropped"]
               [":resume/parent" {:x {}} {:resume/parent "other"} "bad shape: :resume/parent"]
               [":receptor without :header?" {:x {}} {:receptor nil} "bad shape: :receptor"]]]
    (doseq [[label provides data reason] cases]
      (testing label
        (let [r (report-of {:id :bad :provides provides :read (fn [_] data)} {})]
          (is (= "c:1" (:resume/parent r)))
          (is (= {:set? :unknown} (:receptor r)))
          (is (= [{:agent "c:1" :n 1}] (:good r)))
          (is (= 1 (count (:unavailable r))))
          (is (= :bad (:section (first (:unavailable r)))))
          (is (str/starts-with? (:reason (first (:unavailable r))) reason)
              (pr-str (:unavailable r)))
          (is (nil? (:dropped r)) "nothing of the bad section counted"))))))

(deftest a-cap-takes-at-most-200-rows-and-counts-the-rest-boundedly
  (let [res (run/run-sections [(sec :many nil (fn [_] {:many (range)}))
                               {:id :few :provides {:few {:cap {:rows 3}}}
                                :read (fn [_] {:few (vec (range 10))})}]
                              {} {:thread-prefix prefix})]
    (is (= 200 (count (get-in res [:sections :many]))))
    (is (vector? (get-in res [:sections :many])))
    (is (= run/max-rest-count (get-in res [:cut :many])) "an infinite seq is counted up to the bound")
    (is (= [0 1 2] (get-in res [:sections :few])))
    (is (= 7 (get-in res [:cut :few])))))

(defrecord Pt [x y])

(deftest only-plain-data-leaves-the-task
  (testing "an atom holding a slow lazy seq is refused at once, not printed later (B6 a)"
    (let [t0 (System/currentTimeMillis)
          r  (report-of (sec :extra 1500 (fn [_] {:extra [{:agent "x" :d (atom (map #(do (Thread/sleep 1000) %) (range 15)))}]}))
                        {:call-timeout-ms 2000})
          s  (pr-str r)
          dt (- (System/currentTimeMillis) t0)]
      (is (< dt 2000) (str "answered in " dt " ms"))
      (is (= [{:section :extra :reason "bad shape: :extra (not plain data)"}] (:unavailable r)))
      (is (= [{:agent "c:1" :n 1}] (:good r)))
      (is (not (str/includes? s "atom")))))
  (testing "an object whose toString throws costs its section, not the call (B6 b)"
    (let [bad (reify Object (toString [_] (throw (ex-info "toString boom" {}))))
          r   (report-of (sec :extra nil (fn [_] {:extra [{:agent "x" :o bad}]})) {})]
      (is (= [{:section :extra :reason "bad shape: :extra (not plain data)"}] (:unavailable r)))
      (is (= [{:agent "c:1" :n 1}] (:good r)))))
  (testing "functions, delays, futures and plain objects are refused; records pass as maps"
    (doseq [v [inc (delay 1) (future 1) (Object.) (ref 1) (java.util.ArrayList. [1])]]
      (let [r (report-of (sec :extra nil (fn [_] {:extra [{:v v}]})) {})]
        (is (= "bad shape: :extra (not plain data)" (:reason (first (:unavailable r)))) (str (class v)))))
    (let [r (report-of (sec :extra nil (fn [_] {:extra [(->Pt 1 2)]})) {})]
      (is (empty? (:unavailable r)))
      (is (= [{:x 1 :y 2}] (:extra r)))
      (is (not (record? (first (:extra r)))))))
  (testing "every allowed leaf passes as itself"
    (let [row {:n 1 :f 1.5 :r 1/2 :d 1.5M :b true :z nil :s "s" :c \c :k :k :y 'y
               :u #uuid "e5e01f0a-2915-4e17-b4a4-bf2403796037" :i #inst "2020-01-01"
               :v [1] :l '(1 2) :set #{1} :m {:a 1}}
          r   (report-of (sec :extra nil (fn [_] {:extra [row]})) {})]
      (is (empty? (:unavailable r)))
      (is (= [row] (:extra r))))))

(deftest the-walk-is-bounded
  (testing "seven rows with a 6,000,000-element vector each: too large, refused within the bound (B6 c)"
    (let [big (vec (range 6000000))
          t0  (System/currentTimeMillis)
          r   (report-of (sec :running nil (fn [_] {:running (vec (for [i (range 7)] {:agent (str "a" i) :v big}))}))
                         {:call-timeout-ms 2000})
          dt  (- (System/currentTimeMillis) t0)]
      (is (< dt 2000) (str "answered in " dt " ms"))
      (is (= [{:section :running :reason "bad shape: :running (too large)"}] (:unavailable r)))
      (is (= [{:agent "c:1" :n 1}] (:good r)))))
  (testing "the walk never visits the node past the bound"
    (let [seen (atom 0)
          xs   (map (fn [i] (swap! seen inc) i) (iterate inc 0))]
      (is (= {::run/reason "bad shape: :k (too large)"}
             (try (run/plain-data :k xs) (catch clojure.lang.ExceptionInfo e (ex-data e)))))
      (is (<= @seen run/max-nodes) (str @seen " items realised"))))
  (testing "exactly the bound passes"
    (is (= (dec run/max-nodes) (count (run/plain-data :k (vec (range (dec run/max-nodes))))))))
  (testing "a string over 100000 characters is too large; 100000 passes"
    (is (= 100000 (count (run/plain-data :k (apply str (repeat 100000 "x"))))))
    (let [r (report-of (sec :extra nil (fn [_] {:extra [{:t (apply str (repeat 100001 "x"))}]})) {})]
      (is (= [{:section :extra :reason "bad shape: :extra (too large)"}] (:unavailable r)))
      (is (= [{:agent "c:1" :n 1}] (:good r))))))

(defn- answer
  "The string the verb answers for GOOD-SECTION plus SECS in format FMT."
  [secs fmt opts]
  (budget/render-string (tool/report {:parent "c:1" :budget 9000 :format fmt}
                                     (into [good-section] secs)
                                     (merge {:thread-prefix prefix} opts))
                        fmt))

(deftest rows-are-printed-inside-the-task
  (testing "the edn answer reads back with clojure.edn and holds the same rows"
    (let [rows [{:a 1 :i #inst "2020-01-01" :s "é😀 \"q\"" :k :x/y :u #uuid "e5e01f0a-2915-4e17-b4a4-bf2403796037"}
                {:b [1 2 #{3}] :c \c :y 'sym :r 1/2}]
          s    (answer [(sec :x nil (fn [_] {:x rows}))] :edn {})
          r    (edn/read-string s)]
      (is (= rows (:x r)))
      (is (= [{:agent "c:1" :n 1}] (:good r)))
      (is (= (count s) (:chars r)))))
  (testing "a :render runs on the section's thread, never the caller's"
    (let [seen  (atom #{})
          probe {:id :p :provides {:p {:render (fn [row] (swap! seen conj (.getName (Thread/currentThread))) (str (:n row)))}}
                 :read (fn [_] {:p [{:n 1} {:n 2}]})}]
      (answer [probe] :text {})
      (answer [probe] :edn {})
      (is (seq @seen))
      (is (every? #(str/starts-with? % prefix) @seen) (pr-str @seen))))
  (testing "seven rows of 6,000,000 elements answer under the call bound in both formats (B6 c)"
    (let [big (vec (range 6000000))
          s   (sec :running nil (fn [_] {:running (vec (for [i (range 7)] {:agent (str "a" i) :v big}))}))]
      (doseq [fmt [:text :edn]]
        (let [t0  (System/currentTimeMillis)
              out (answer [s] fmt {:call-timeout-ms 2000})
              dt  (- (System/currentTimeMillis) t0)]
          (is (< dt 2000) (str fmt " answered in " dt " ms"))
          (is (str/includes? out "bad shape: :running (too large)"))))))
  (testing "a row that fails to print costs that row only"
    (let [bad   {:id :p :provides {:p {:render (fn [row] (if (= 2 (:n row)) (throw (ex-info "x" {})) (str (:n row))))}}
                 :read (fn [_] {:p [{:n 1} {:n 2} {:n 3}]})}
          r     (tool/report {:parent "c:1" :budget 9000 :format :edn} [good-section bad] {:thread-prefix prefix})]
      (is (= [{:agent "c:1" :n 1}] (:good r)))
      (is (some #{{:section :p :reason "render failed: :p"}} (:unavailable r)) (pr-str (:unavailable r))))))
