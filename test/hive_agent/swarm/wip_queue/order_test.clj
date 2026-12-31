(ns hive-agent.swarm.wip-queue.order-test
  "The line of waiting spawns under every order of its events. The threads of a
   test move one step at a time, a step being one access to the state of the
   line or one call of the host, and the test decides who moves next. Only which
   of several threads that wait for the lock gets it is left to the JVM, so a
   play that fails may need a few runs to fail again."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.wip-queue :as queue]
            [hive-agent.swarm.wip-queue.stub :as stub :refer [ask ends! full-host told waiting]]
            [clojure.string :as str]
            [hive-agent.swarm.wip-queue.places :as places])
  (:import [clojure.lang IAtom2 IDeref]
           [java.util.concurrent Semaphore]))

(defn- whole?
  "Can the line read this place? Written here and not taken from the code."
  [{:keys [id until ling]}]
  (and (string? id) (int? until) (map? ling)))

;; --- the race of the review, in one fixed order -----------------------------

(defn- refused-during-cancel
  "x starts on its own thread. Its spawner cancels it, and the host refuses the
   start after the cancel has begun and before it answers. Answers the port."
  []
  (let [{:keys [world state*] :as port} (full-host)
        begun   (promise)
        refuse  (promise)
        starter (atom nil)
        port    (assoc port
                       :async! (fn [^Runnable thunk] (reset! starter (doto (Thread. thunk) .start)))
                       :start! (fn [_] (deliver begun true) @refuse {:error "card is claimed"}))]
    (queue/admit! port [(ask "x")])
    (ends! port "r1")
    (queue/pump! port)
    (deref begun 10000 nil)
    (queue/cancel! (assoc port :rows (fn []
                                       (deliver refuse true)
                                       (stub/spin-until #(or (not (.isAlive ^Thread @starter))
                                                             (stub/waits-for? @starter state*)))
                                       (:rows @world)))
                   "coordinator:c" "x")
    (.join ^Thread @starter 10000)
    (assoc port :async! (fn [thunk] (thunk)))))

(deftest a-cancel-that-meets-a-failing-start-breaks-nothing
  (let [port (refused-during-cancel)]
    (is (= {} (:reserved @(:state* port))) "the refused start gave its place back")
    (testing "every later call answers"
      (is (nil? (queue/admit! port [(ask "y")])))
      (is (= 2 (:running (queue/pulse-entry port))))
      (is (= [] (waiting port)))
      (is (= [] (queue/pump! port))))
    (is (= [["x" :error]] (told port)))))

(deftest a-cancel-holds-while-another-spawn-goes-back-to-the-line
  (let [{:keys [world state*] :as port} (full-host)
        sent-back (atom false)
        canceller (atom nil)
        cancel-y  (fn []
                    (reset! canceller (doto (Thread. #(queue/cancel! port "coordinator:c" "y")) .start))
                    (stub/spin-until #(or (not (.isAlive ^Thread @canceller))
                                          (stub/waits-for? @canceller state*))))
        port*     (assoc port
                         :start! (fn [_] (reset! sent-back true) {:error "heap" :retry-ms 1000 :hold :heap})
                         ;; the line reads the clock while it puts x back
                         :now-ms (fn []
                                   (when (first (reset-vals! sent-back false)) (cancel-y))
                                   (:now @world)))]
    (queue/admit! port [(ask "x") (ask "y")])
    (ends! port "r1")
    (queue/pump! port*)
    (.join ^Thread @canceller 10000)
    (is (= ["x"] (waiting port)) "y was cancelled and does not come back")))

(deftest a-broken-place-is-dropped-and-told-and-stops-nobody
  (doseq [place [{:cancelled? true} {} nil {:id "z" :spawner "coordinator:c"} {:id "z" :until nil :starting? true}]]
    (let [{:keys [world state*] :as port} (full-host)]
      (swap! state* assoc-in [:reserved "t"] place)
      (testing (pr-str place)
        (is (= 2 (:running (queue/pulse-entry port))))
        (is (= [[] []] [(waiting port) (queue/asked-children port)]))
        (is (:error (queue/cancel! port "coordinator:c" "z")))
        (is (some? (queue/admit! port [(ask "x")])))
        (ends! port "r1")
        (is (= ["x"] (queue/pump! port)))
        (is (not (contains? (:reserved @state*) "t")))
        (is (= 1 (count (filter #(str/includes? (:message %) "dropped a broken place") (:shouts @world)))))))))

;; --- threads that move one step at a time ------------------------------------

(def ^:private ^:dynamic *step* (fn []))

(defn- stepping
  "The atom `a`, whose every use is a step of the thread that uses it."
  [a]
  (reify
    IDeref (deref [_] (*step*) @a)
    IAtom2
    (swap [_ f] (*step*) (swap! a f))
    (swap [_ f x] (*step*) (swap! a f x))
    (swap [_ f x y] (*step*) (swap! a f x y))
    (swap [_ f x y more] (*step*) (apply swap! a f x y more))
    (swapVals [_ f] (*step*) (swap-vals! a f))
    (swapVals [_ f x] (*step*) (swap-vals! a f x))
    (swapVals [_ f x y] (*step*) (swap-vals! a f x y))
    (swapVals [_ f x y more] (*step*) (apply swap-vals! a f x y more))
    (reset [_ v] (*step*) (reset! a v))
    (resetVals [_ v] (*step*) (reset-vals! a v))
    (compareAndSet [_ old v] (*step*) (compare-and-set! a old v))))

(defn- actor!
  "Start `thunk` on a thread that waits for leave before each step."
  [actors failures thunk]
  (let [leave   (Semaphore. 0)
        at-step (atom false)
        step    (fn [] (reset! at-step true) (.acquire leave))
        thread  (Thread. ^Runnable (fn []
                                     (binding [*step* step]
                                       (try (step) (thunk)
                                            (catch Throwable t (swap! failures conj t))))))]
    (swap! actors conj {:thread thread :leave leave :at-step at-step})
    (.start thread)))

(defn- play!
  "Let the `actors` move, one step at a time, in the order `choices` gives, and
   call `check` between the steps."
  [actors lock choices check]
  (loop [choices choices]
    (stub/spin-until (fn [] (every? (fn [{:keys [^Thread thread at-step]}]
                                      (or @at-step (not (.isAlive thread)) (stub/waits-for? thread lock)))
                                    @actors)))
    (check)
    (let [ready (filterv (comp deref :at-step) @actors)]
      (cond
        (seq ready)
        (let [{:keys [at-step ^Semaphore leave]} (nth ready (mod (or (first choices) 0) (count ready)))]
          (reset! at-step false)
          (.release leave)
          (recur (rest choices)))

        (some #(.isAlive ^Thread (:thread %)) @actors)
        (recur choices)))))

;; --- every order -------------------------------------------------------------

(def ^:private answers
  "What the host may say to a start."
  {:ok      {:ok? true}
   :refused {:error "card is claimed"}
   :later   {:error "heap" :retry-ms 1000 :hold :heap}
   :throws  nil})

(defn- do!
  "One event of the life of the line. Notes who left it by a cancel, and whose
   start a cancel met."
  [{:keys [world] :as port} [event id]]
  (case event
    :ask    (when (nil? (queue/admit! port [(ask id)]))
              (swap! world #(-> % (update :rows conj (stub/row id "coordinator:c")) (update :passed conj id))))
    :pump   (queue/pump! port)
    :cancel (let [{:keys [cancelled error]} (queue/cancel! port "coordinator:c" id)]
              (cond cancelled                                  (swap! world update :cancelled conj id)
                    (str/includes? error "starts right now") (swap! world update :met conj id)))
    :finish (ends! port id)
    :tick   (swap! world update :now + 1000)
    :stall  (swap! world update :now + places/start-ms)
    :pulse  (do (queue/pulse-entry port) (queue/waiting-rows port) (queue/asked-children port))))

(defn- run-all!
  "Play `scripts`, one thread each, against a full host where w1 and w2 wait.
   Every start runs on its own thread too, and asks the gate for its place once
   more, as the host does. {:port :failures :broken}."
  [{:keys [scripts choices outcomes]}]
  (let [{:keys [world state*] :as plain} (full-host)
        actors   (atom [])
        failures (atom [])
        broken   (atom #{})
        lock     (stepping state*)
        outcome  (fn [id] (let [a (or (first (get-in @world [:outcomes id])) :ok)]
                            (swap! world #(-> % (update-in [:outcomes id] rest) (assoc-in [:last-answer id] a)))
                            a))
        port     (assoc plain
                        :state* lock
                        :rows   (fn [] (*step*) (:rows @world))
                        :async! #(actor! actors failures %))
        start!   (fn [{:keys [id ticket]}]
                   (*step*)
                   (if-let [text (queue/admit! (assoc port :ticket (constantly ticket)) [(ask id)])]
                     {:error text}
                     (let [a (outcome id)]
                       (when (= :ok a)
                         (swap! world #(-> % (update :rows conj (stub/row id "coordinator:c"))
                                           (update :started conj id))))
                       (or (answers a) (throw (ex-info "the host broke" {}))))))
        port     (assoc port :start! start!)]
    (swap! world assoc :outcomes outcomes :passed [] :cancelled [] :met #{} :last-answer {})
    (queue/admit! plain [(ask "w1") (ask "w2")])
    (doseq [script scripts] (actor! actors failures #(run! (partial do! port) script)))
    (play! actors lock choices
           #(swap! broken into (remove whole?) (vals (:reserved @state*))))
    {:port plain :failures @failures :broken @broken}))

(defn- settle!
  "Everybody who works ends, the host refuses nothing more, and time passes."
  [{:keys [world] :as port}]
  (let [port  (assoc port :start! (fn [{:keys [id]}]
                                    (swap! world update :started conj id)
                                    {:ok? true}))
        later #(swap! world (fn [w] (-> w (assoc :rows []) (update :now + queue/reservation-ms))))]
    (dotimes [_ 6] (later) (queue/pump! port))
    (later)
    (queue/pulse-entry port)
    port))

(defn- fates
  "How often each of `ids` came to an end: started, passed by the gate,
   cancelled, dropped and told, or sent back by the host after a cancel that met
   its start, which is what that cancel answered. A start the line gave up on
   may still succeed, as its shout says, and then that is its end."
  [{:keys [world]} ids]
  (let [{:keys [started passed cancelled shouts met last-answer]} @world
        begun   (set started)
        gave-up (fn [{:keys [agent-id message]}]
                  (and (begun agent-id) (str/includes? message "Should it start after all")))
        dropped (keep #(when (and (= :error (:event-type %)) (not (gave-up %))) (:agent-id %)) shouts)
        ends    (frequencies (concat started passed cancelled dropped))
        ends-of (fn [id] (or (ends id) (if (and (met id) (= :later (last-answer id))) 1 0)))]
    (into {} (map (juxt identity ends-of)) ids)))

(def ^:private gen-event
  (gen/frequency
   [[4 (gen/return [:pump])]
    [4 (gen/fmap #(vector :cancel %) (gen/elements ["w1" "w2"]))]
    [3 (gen/fmap #(vector :finish %) (gen/elements ["r1" "r2" "w1" "w2"]))]
    [2 (gen/return [:tick])]
    [2 (gen/return [:stall])]
    [1 (gen/return [:pulse])]]))

(def ^:private gen-play
  "Three threads. The first two also ask for a spawn of their own, a1 and a2."
  (gen/let [[one two three] (gen/vector (gen/vector gen-event 1 5) 3)
            choices         (gen/vector gen/nat 0 120)
            outcomes        (gen/vector (gen/vector (gen/elements [:ok :refused :refused :later :throws]) 0 3) 4)]
    {:scripts  [(-> [[:finish "r1"] [:pump]] (into one) (conj [:ask "a1"]))
                (into [[:ask "a2"]] two)
                three]
     :choices  choices
     :outcomes (zipmap ["w1" "w2" "a1" "a2"] outcomes)}))

(defn- faults
  "What is wrong after `play`, {} when nothing is."
  [play]
  (let [ids  ["w1" "w2" "a1" "a2"]
        {:keys [port failures broken]} (run-all! play)
        left (try (settle! port) ((juxt :waiting :reserved) @(:state* port))
                  (catch Throwable t (str t)))
        next (try (queue/admit! port [(ask "next")])
                  (catch Throwable t (str t)))
        ends (fates port ids)]
    (cond-> {}
      (seq failures)                   (assoc :a-call-throws (mapv str failures))
      (seq broken)                     (assoc :a-place-is-broken broken)
      (not= [[] {}] left)              (assoc :somebody-is-left-behind left)
      (not= (zipmap ids (repeat 1)) ends) (assoc :not-one-end-each ends)
      (some? next)                     (assoc :the-next-spawn-cannot-start next))))

(defspec whatever-ends-first-the-next-spawn-can-start 60
  (prop/for-all [play gen-play]
    (= {} (faults play))))
