(ns hive-agent.swarm.wip-queue-test
  "The line of waiting spawns: who gets a place, who waits, that a waiting
   spawn starts once and under its own caller, and that a refused start is
   told to the parent. The host is a stub; nothing is spawned."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.swarm.wip :as wip]
            [hive-agent.swarm.wip-queue :as queue]
            [hive-agent.swarm.wip-queue.host :as host]
            [hive-agent.swarm.wip-queue.rows :as rows]
            [hive-agent.tools.caller :as caller]
            [hive-dsl.resolve :as resolve]
            [hive-agent.swarm.wip-queue.stub
 :refer
 [ask ends! full-host on row started stub told waiting]]))

;; --- off --------------------------------------------------------------------

(deftest off-admits-everyone-and-keeps-nothing
  (doseq [config [nil {} (dissoc on :enabled?) (assoc on :enabled? "true")]]
    (let [port (stub config)]
      (dotimes [i 5] (is (nil? (queue/admit! port [(ask (str "l" i))]))))
      (is (= [] (waiting port)))
      (is (= {} (:reserved @(:state* port))))
      (is (nil? (queue/pulse-entry port))))))

;; --- places -----------------------------------------------------------------

(deftest a-place-is-held-before-the-registry-shows-the-ling
  (let [port (stub)]
    (is (nil? (queue/admit! port [(ask "a")])))
    (is (nil? (queue/admit! port [(ask "b")])))
    (let [text (queue/admit! port [(ask "c")])]
      (is (str/starts-with? text "QUEUED"))
      (doseq [part ["c is at place 1" "4 of 4 units" "do NOT send this spawn again" "spawn-queue cancel="
                    "restart of the host loses the line"]]
        (is (str/includes? text part) part)))
    (testing "a place nobody took comes back"
      (swap! (:world port) update :now + queue/reservation-ms)
      (is (= ["c"] (queue/pump! port))))))

(deftest a-reservation-ends-when-the-row-stands-for-it
  (let [port (stub)]
    (queue/admit! port [(ask "a")])
    (swap! (:world port) update :rows conj (row "a" "coordinator:c"))
    (is (nil? (queue/admit! port [(ask "b")])) "a counts once, not twice")))

(deftest who-takes-a-place
  (let [limits (wip/read-limits on)]
    (are [r counted?] (= counted? (boolean (seq (rows/lings-at-work limits #{"wave-1"} [r]))))
      (row "l" "coordinator:c")                 true
      (row "l" "coordinator:c" :spawning)       true
      (row "l" "coordinator:c" :blocked)        true
      (row "l" "coordinator:c" :idle)           false
      (row "l" "coordinator:c" :error)          false
      (row "coordinator:c" nil)                 false
      (row "wave-1" "coordinator:c")            false)))

(deftest a-ling-is-a-reader-only-by-all-its-presets
  (let [limits (wip/read-limits on)]
    (are [presets kind] (= kind (rows/kind-of limits presets))
      nil                    :builder
      []                     :builder
      ["explorer"]           :reader
      "explorer"             :reader
      ["explorer" "tdd"]     :builder)))

(deftest a-swarm-is-named-by-its-coordinator
  (let [parents {"lead" "coordinator:7" "kid" "lead"}]
    (is (= "coordinator:7" (rows/swarm-of parents "kid") (rows/swarm-of parents "coordinator:7-hive")))))

(deftest a-place-is-charged-to-the-swarm-that-really-spawned
  (let [limits (wip/read-limits on)
        swarm  (fn [r] (:swarm (first (rows/lings-at-work limits (constantly false) [r]))))]
    (is (= "coordinator:A" (swarm (assoc (row "x" "coordinator:B") :slave/spawned-by "coordinator:A"))))
    (testing "a chain of spawners that ends at no coordinator is one shared swarm"
      (doseq [spawned-by [nil "" "ling-L"]]
        (is (= "unknown" (swarm (assoc (row "x" "coordinator:B") :slave/spawned-by spawned-by))))))))

(deftest an-unknown-spawner-buys-nothing
  (let [port   (fn [rows]
                 (doto (stub) (-> :world (swap! assoc :rows rows :spawners {"h1" nil "h2" nil "mine" nil}))))
        r1+r2  [(row "r1" "coordinator:c") (row "r2" "coordinator:c")]]
    (testing "no place over the limit by naming a lead"
      (let [port (port r1+r2)]
        (queue/admit! port [(ask "h1" "r1")])
        (queue/admit! port [(ask "h2" "r2")])
        (is (= [] (queue/pump! port)))
        (is (= #{["unknown" #{} nil]}
               (set (map (juxt :swarm :ancestors :spawner) (:waiting @(:state* port))))))))
    (testing "no better place by naming a fresh coordinator"
      (let [line (fn [parent]
                   (let [port (port [(row "u1" nil) (row "u2" nil)])]
                     (queue/admit! port [(ask "mine" parent)])
                     (queue/admit! port [(ask "b2" "coordinator:b")])
                     (waiting port)))]
        (is (= ["b2" "mine"] (line "coordinator:a") (line "coordinator:fresh")))))
    (testing "and no right to cancel, for the named parent or for nobody"
      (let [port (port r1+r2)]
        (queue/admit! port [(ask "h1" "r1")])
        (doseq [who ["r1" "coordinator:c" "unknown" nil]]
          (is (:error (queue/cancel! port who "h1")) (str who)))
        (is (= ["h1"] (waiting port)))))))

(deftest a-named-parent-buys-nothing-in-the-line
  (let [port (doto (stub) (-> :world (swap! assoc :rows [(row "r1" "coordinator:c") (row "r2" "coordinator:c")]
                                            :spawners {"h1" "coordinator:c" "h2" "coordinator:c"})))]
    (queue/admit! port [(ask "h1" "r1")])
    (queue/admit! port [(ask "h2" "r2")])
    (is (= [] (queue/pump! port)) "r1 and r2 did not ask for these, so they are not waiting for them")
    (testing "and the one who really spawned it may cancel, the named parent may not"
      (is (:error (queue/cancel! port "r1" "h1")))
      (is (= {:cancelled "h1"} (queue/cancel! port "coordinator:c" "h1"))))))

;; --- the line ---------------------------------------------------------------

(deftest a-waiting-spawn-starts-when-a-place-is-free
  (let [port (full-host)]
    (queue/admit! port [(ask "x")])
    (is (= [] (queue/pump! port)))
    (ends! port "r1")
    (is (= ["x"] (queue/pump! port)))
    (is (= [] (queue/pump! port)) "and only once")
    (is (= ["x"] (started port)))
    (is (= [] (waiting port)))))

(deftest a-card-priority-orders-the-line
  (let [port (full-host)]
    (queue/admit! port [(assoc (ask "low") :card "later")])
    (queue/admit! port [(ask "none")])
    (queue/admit! port [(assoc (ask "high") :card "urgent")])
    (is (= ["high" "none" "low"] (waiting port)))))

(deftest two-pumps-start-a-spawn-once
  (dotimes [_ 30]
    (let [port (full-host)]
      (queue/admit! port [(ask "x")])
      (ends! port "r1")
      (run! deref (doall (repeatedly 4 #(future (queue/pump! port)))))
      (is (= ["x"] (started port))))))

(deftest a-slow-start-holds-its-place
  (let [port (assoc (full-host) :async! (fn [_never-ran] nil))]
    (queue/admit! port [(ask "x")])
    (queue/admit! port [(ask "y")])
    (ends! port "r1")
    (is (= ["x"] (queue/pump! port)))
    (is (= [] (queue/pump! port)) "x has no row yet, but its place is taken")
    (is (= ["y"] (waiting port)))))

(deftest an-idle-row-of-the-same-name-does-not-give-the-place-away
  (let [port (stub)]
    (swap! (:world port) assoc :rows [(row "r1" "coordinator:c") (row "x" "coordinator:c" :idle)])
    (is (nil? (queue/admit! port [(ask "x")])))
    (is (str/starts-with? (queue/admit! port [(ask "y")]) "QUEUED"))))

(deftest a-spawn-that-waits-again-gives-its-place-back
  (let [port (full-host)]
    (swap! (:world port) assoc-in [:answers "x"] {:error "heap" :retry-ms 1000})
    (queue/admit! port [(ask "x")])
    (ends! port "r1")
    (queue/pump! port)
    (is (= {} (:reserved @(:state* port))))))

(deftest many-spawns-at-once-never-pass-the-limit
  (dotimes [_ 20]
    (let [port    (stub)
          answers (mapv deref (doall (for [i (range 8)] (future (queue/admit! port [(ask (str "l" i))])))))]
      (is (= 2 (count (filter nil? answers))))
      (is (= 6 (count (waiting port)))))))

(deftest a-name-waits-once
  (let [port (full-host)]
    (queue/admit! port [(ask "x")])
    (is (str/includes? (queue/admit! port [(ask "x")]) "already waits"))
    (is (= ["x"] (waiting port)))))

(deftest a-place-is-not-shared-by-name
  (let [port (stub)]
    (is (nil? (queue/admit! port [(ask "a")])))
    (is (nil? (queue/admit! port [(ask "b")])))
    (testing "another swarm takes no place by using the name of one"
      (let [text (queue/admit! port [(ask "a" "coordinator:other")])]
        (is (str/includes? text "a ling named a already waits or runs"))))
    (testing "but who asked first may send the same spawn again"
      (is (nil? (queue/admit! port [(ask "a")])))
      (is (= 2 (:running (queue/pulse-entry port)))))
    (testing "and callers nobody knows are not one caller"
      (let [port (doto (stub) (-> :world (swap! assoc :spawners {"u" nil})))]
        (is (nil? (queue/admit! port [(ask "u")])))
        (is (str/includes? (queue/admit! port [(ask "u")]) "already waits or runs"))))))

(deftest a-waiting-name-that-somebody-else-took-is-told-the-truth
  (let [port (full-host)]
    (queue/admit! port [(ask "x")])
    (swap! (:world port) assoc :rows [(row "r1" "coordinator:c") (row "x" "coordinator:other")])
    (is (= [] (queue/pump! port)))
    (is (= [] (waiting port)))
    (is (str/includes? (:message (first (:shouts @(:world port)))) "a ling named x already waits or runs"))))

(deftest a-slow-start-is-never-put-back-by-its-own-gate
  (let [port  (assoc (full-host) :start! host/start!)
        slow  (fn [_]
                (swap! (:world port) update :now + (* 10 queue/reservation-ms))
                (queue/admit! port [(ask "y")])
                (if-let [text (queue/admit! port [(ask "x")])]
                  {:type "text" :text text :isError true}
                  {:type "text" :text "{\"success\":true}"}))]
    (queue/admit! port [(ask "x")])
    (ends! port "r1")
    (with-redefs [resolve/try-resolve {'hive-mcp.tools.consolidated.agent/handle-gated-spawn slow}]
      (is (= ["x"] (queue/pump! port))))
    (is (= ["y"] (waiting port)))
    (is (not-any? #{["x" :error]} (told port)))))

(deftest the-start-of-an-unknown-caller-passes-by-its-ticket
  (let [port (doto (assoc (full-host) :start! host/start!)
               (-> :world (swap! assoc :spawners {"u" nil})))
        gate (fn [_]
               (if-let [text (queue/admit! port [(ask "u")])]
                 {:type "text" :text text :isError true}
                 {:type "text" :text "{\"success\":true}"}))]
    (queue/admit! port [(ask "u")])
    (ends! port "r1")
    (with-redefs [resolve/try-resolve {'hive-mcp.tools.consolidated.agent/handle-gated-spawn gate}]
      (queue/pump! port))
    (is (not-any? #{["u" :error]} (told port)))
    (is (= 1 (count (:reserved @(:state* port)))))))

(deftest a-cancel-during-the-start-answers-what-happens
  (let [port   (full-host)
        answer (atom nil)
        during (fn [result]
                 (assoc port :start! (fn [_]
                                       (reset! answer [(queue/cancel! port "coordinator:other" "x")
                                                       (queue/cancel! port "coordinator:c" "x")])
                                       result)))]
    (queue/admit! port [(ask "x")])
    (ends! port "r1")
    (queue/pump! (during {:error "heap" :retry-ms 1000 :hold :heap}))
    (is (str/includes? (:error (first @answer)) "only an ancestor"))
    (is (str/includes? (:error (second @answer)) "x starts right now"))
    (is (= [] (waiting port)) "the host sent it back, and the cancel holds")
    (is (= {} (:reserved @(:state* port))))
    (is (= [] (told port)) "who cancelled knows")))

(deftest turning-the-limit-off-strands-nobody
  (let [port (full-host)]
    (queue/admit! port [(ask "x")])
    (swap! (:world port) assoc :config {})
    (ends! port "r1")
    (is (= ["x"] (queue/pump! port)))))

(deftest crit-queues-instead-of-losing-the-brief
  (let [port (stub)]
    (swap! (:world port) assoc :snapshot {:state :crit})
    (is (str/includes? (queue/admit! port [(ask "x")]) "crit"))
    (is (= [] (queue/pump! port)))
    (swap! (:world port) assoc :snapshot {:state :ok})
    (is (= ["x"] (queue/pump! port)))))

(deftest a-spawn-waits-only-so-long
  (doseq [[config limit] {on (* 120 60000), (assoc on :max-wait-ms 60000) 60000}]
    (let [port (full-host)]
      (swap! (:world port) assoc :config config :snapshot {:state :crit})
      (is (str/includes? (queue/admit! port [(ask "x")]) (str "waits at most " (quot limit 60000) " min")))
      (swap! (:world port) update :now + limit)
      (queue/pump! port)
      (is (= ["x"] (waiting port)))
      (swap! (:world port) update :now inc)
      (is (= [] (queue/pump! port)))
      (is (= [[] [["x" :error]]] [(waiting port) (told port)]))
      (is (str/includes? (:message (first (:shouts @(:world port))))
                         (str "waited " (quot limit 60000) " min for a place"))))))

(deftest the-parent-hears-that-its-queued-ling-started
  (let [port (full-host)]
    (queue/admit! port [(ask "x")])
    (ends! port "r1")
    (queue/pump! port)
    (is (= [["x" :progress "coordinator:c" "The queued spawn x started."]]
           (map (juxt :agent-id :event-type :parent-id :message) (:shouts @(:world port)))))))

(deftest what-the-line-tells-is-heard-as-a-sense
  (let [port (full-host)]
    (swap! (:world port) assoc-in [:answers "x"] {:error "heap" :retry-ms 0 :hold :heap})
    (queue/admit! port [(ask "x")])
    (ends! port "r1")
    (queue/pump! port)
    (swap! (:world port) assoc :answers {})
    (queue/pump! port)
    (is (= [:sense/progress :sense/progress] (map #(classes/classify (classes/registry) %) (:shouts @(:world port)))))))

(deftest an-unreadable-registry-counts-as-a-full-host
  (let [port (stub)]
    (swap! (:world port) assoc :rows nil)
    (let [text (queue/admit! port [(ask "x" "lead")])]
      (is (str/starts-with? text "QUEUED"))
      (is (str/includes? text "x is at place 1 (the swarm registry cannot be read, so the host counts as full)")))
    (is (= [] (queue/pump! port)))
    (is (= [["x"] []] [(waiting port) (told port)])
        "and nobody is dropped because his spawner cannot be seen")
    (is (= [4 4] ((juxt :used :limit) (queue/pulse-entry port))))
    (swap! (:world port) assoc :rows [(row "lead" "coordinator:c" :idle)])
    (is (= ["x"] (queue/pump! port)))))

(deftest a-lead-gets-a-helper-when-nobody-of-its-swarm-works
  (testing "another ling of the swarm works, so the helper waits for it"
    (let [port (full-host)]
      (queue/admit! port [(ask "h1" "r1")])
      (is (= [] (queue/pump! port)))
      (queue/admit! port [(ask "h2" "r2")])
      (is (= ["h1"] (queue/pump! port)) "both leads wait now, so the first helper passes the limit")
      (is (= [] (queue/pump! port)) "and only the first")
      (is (= ["h2"] (waiting port)))))
  (testing "what other swarms do does not matter"
    (let [port (stub)]
      (swap! (:world port) assoc :rows [(row "r1" "coordinator:c") (row "b1" "coordinator:b")])
      (is (nil? (queue/admit! port [(ask "h1" "r1")])) "it goes on at once"))))

(def ^:private at-the-ceiling
  "The refusal of a helper on a full host without an overshoot."
  (str "the lings at work hold 4 units, and h would pass the most that may run now, 4. "
       "Do the work in the ling that asked"))

(defn- chain-of-leads
  "r1 spawned r2, both wait, and the config allows nothing over the limit."
  []
  (doto (stub (assoc on :overshoot-places 0))
    (-> :world (swap! assoc :rows [(row "r1" "coordinator:c") (row "r2" "r1")]))))

(deftest a-spawn-that-can-never-start-is-refused-at-the-ask
  (let [port (chain-of-leads)
        text (queue/admit! port [(ask "h" "r2")])]
    (is (str/starts-with? text "agent spawn refused, nothing was spawned or queued"))
    (is (str/includes? text at-the-ceiling))
    (is (= [] (waiting port)))
    (testing "and one refused operation refuses its batch"
      (is (str/includes? (queue/admit! port [(ask "h" "r2") (ask "y" "coordinator:c")]) at-the-ceiling))
      (is (= [] (waiting port))))))

(deftest a-spawn-that-becomes-impossible-is-dropped-and-told
  (let [port (chain-of-leads)]
    (swap! (:world port) assoc :snapshot {:state :crit})
    (is (str/starts-with? (queue/admit! port [(ask "h" "r2")]) "QUEUED"))
    (swap! (:world port) assoc :snapshot {:state :ok})
    (is (= [] (queue/pump! port)))
    (is (= [[] [["h" :error]]] [(waiting port) (told port)]))
    (is (str/includes? (:message (first (:shouts @(:world port)))) at-the-ceiling))))

(deftest a-batch-that-uses-a-name-twice-is-refused
  (let [port (stub)]
    (is (str/includes? (queue/admit! port [(ask "a") (ask "a")]) "a ling named a already waits or runs"))
    (is (= [[] {}] [(waiting port) (:reserved @(:state* port))]))))

;; --- batches ----------------------------------------------------------------

(deftest a-batch-that-fits-goes-to-the-host-whole
  (let [port (stub)]
    (is (nil? (queue/admit! port [(ask "a") (ask "b")])))
    (is (= [] (waiting port)))))

(deftest a-batch-over-the-limit-waits-operation-by-operation
  (let [port (stub)
        text (queue/admit! port [(ask "a") (ask "b") (ask "c")])]
    (is (every? #(str/includes? text %) ["a starts now" "b starts now" "c is at place 1"]))
    (is (= ["a" "b"] (queue/pump! port)))
    (is (= ["c"] (waiting port)))))

(deftest a-batch-waits-in-the-order-it-was-asked
  (let [port (full-host)
        text (queue/admit! port (mapv ask ["z-first" "m-second" "a-third"]))]
    (is (= ["z-first" "m-second" "a-third"] (waiting port)))
    (is (every? #(str/includes? text %)
                ["z-first is at place 1" "m-second is at place 2" "a-third is at place 3"]))
    (testing "a number is never given twice, also when the last one left"
      (queue/cancel! port "coordinator:c" "a-third")
      (queue/admit! port [(ask "b-fourth")])
      (is (= ["z-first" "m-second" "b-fourth"] (waiting port)))
      (is (= [1 2 4] (map :arrival (:waiting @(:state* port))))))))

(deftest a-batch-with-an-order-cannot-wait
  (let [port (stub)
        asks [(ask "a") (ask "b") (assoc (ask "c") :depends-on? true)]]
    (is (str/includes? (queue/admit! port asks) "depends_on"))
    (is (= [] (waiting port)))
    (is (nil? (queue/admit! port (subvec asks 1))) "but it goes on when it fits")))

;; --- the start --------------------------------------------------------------

(deftest a-queued-spawn-starts-as-its-own-caller
  (let [port (full-host)]
    (swap! (:world port) assoc :ctx {:request {:caller-id "lead"} :ling-id "lead"})
    (swap! (:world port) update :rows conj (row "lead" "coordinator:c" :idle))
    (queue/admit! port [(ask "x" "lead")])
    (swap! (:world port) assoc :ctx {:request {:caller-id "somebody-else"} :ling-id nil})
    (ends! port "r1")
    (queue/pump! port)
    (is (= [{:request {:caller-id "lead"} :ling-id "lead"}] (map :context (:started @(:world port)))))
    (is (= {:type "ling" :name "x" :parent "lead"} (:params (first (:started @(:world port))))))))

(defn- with-lead
  "A full host on which the idle ling `lead` has queued x."
  [authority]
  (doto (full-host)
    (-> :world (swap! #(-> % (update :rows conj (row "lead" "coordinator:c" :idle))
                           (assoc-in [:authority "lead"] authority))))
    (queue/admit! [(ask "x" "lead")])))

(deftest a-queued-spawn-keeps-the-grant-of-the-ask
  (let [grant {"tools" ["memory:search"]}
        port  (with-lead {:grant grant :depth 2})]
    (is (= [grant 2] ((juxt :grant :depth) (first (:waiting @(:state* port))))))
    (testing "the lead has another grant by the time x starts"
      (swap! (:world port) assoc-in [:authority "lead"] {:grant nil :depth 2})
      (ends! port "r1")
      (is (= ["x"] (queue/pump! port)))
      (is (= grant (get-in @(:world port) [:started 0 :params :grant])))))
  (testing "an unrestricted spawn names no grant"
    (let [port (with-lead {:grant nil :depth 2})]
      (ends! port "r1")
      (queue/pump! port)
      (is (not (contains? (get-in @(:world port) [:started 0 :params]) :grant))))))

(deftest an-ask-the-grant-forbids-is-refused-and-not-queued
  (let [port (full-host)]
    (swap! (:world port) assoc-in [:authority "lead"] {:refused "SPAWN DENIED by grant: may not spawn"})
    (is (str/includes? (queue/admit! port [(ask "x" "lead")]) "SPAWN DENIED by grant"))
    (is (= [] (waiting port)))))

(deftest a-spawn-whose-spawner-left-the-registry-never-starts
  (let [port (with-lead {:grant {"tools" ["memory:search"]} :depth 2})]
    (ends! port "lead")
    (ends! port "r1")
    (is (= [] (queue/pump! port)))
    (is (= [[] []] [(waiting port) (started port)]))
    (is (= [["x" :error]] (map (juxt :agent-id :event-type) (:shouts @(:world port)))))
    (is (str/includes? (:message (first (:shouts @(:world port)))) "lead has no registry row any more"))))

(deftest a-spawn-without-a-name-gets-one-in-the-line
  (let [port (full-host)]
    (queue/admit! port [{:name nil :parent "coordinator:c" :params {:type "ling"}}])
    (let [[id] (waiting port)]
      (ends! port "r1")
      (queue/pump! port)
      (is (str/starts-with? id "ling-"))
      (is (= id (get-in @(:world port) [:started 0 :params :name]))))))

(deftest a-refused-start-is-told-to-the-parent
  (doseq [answer [{:error "card is claimed"} :throws]]
    (let [port (cond-> (full-host)
                 (= :throws answer) (assoc :start! (fn [_] (throw (ex-info "card is claimed" {})))))]
      (swap! (:world port) assoc-in [:answers "x"] answer)
      (queue/admit! port [(ask "x")])
      (ends! port "r1")
      (queue/pump! port)
      (let [[shout & more] (:shouts @(:world port))]
        (is (nil? more))
        (is (= ["x" :error "coordinator:c"] ((juxt :agent-id :event-type :parent-id) shout)))
        (is (str/includes? (:message shout) "card is claimed")))
      (is (= {} (:reserved @(:state* port))) "its place is free again"))))

(deftest a-start-refused-for-a-passing-reason-waits-again-at-its-old-place
  (doseq [hold [:heap :rate-limit]]
    (let [port (full-host)
          wait #(swap! (:world port) update :now + %)]
      (swap! (:world port) assoc-in [:answers "x"] {:error "not now" :retry-ms 60000 :hold hold})
      (queue/admit! port [(ask "x")])
      (wait 1)
      (queue/admit! port [(ask "y")])
      (ends! port "r1")
      (queue/pump! port)
      (is (= ["x" "y"] (waiting port)))
      (testing "the parent hears once that it is held, however often it is refused"
        (dotimes [_ 5] (wait 60000) (queue/pump! port))
        (is (= [["x" :progress]] (filterv (comp #{"x"} first) (told port)))))
      (swap! (:world port) assoc :answers {})
      (wait 60000)
      (is (= ["x"] (queue/pump! port))))))

(deftest a-held-spawn-does-not-stop-the-line
  (let [port (full-host)]
    (swap! (:world port) assoc-in [:answers "x"] {:error "heap" :retry-ms 60000 :hold :heap})
    (queue/admit! port [(ask "x")])
    (queue/admit! port [(ask "y")])
    (ends! port "r1")
    (is (= ["x"] (queue/pump! port)))
    (is (= ["y"] (queue/pump! port)) "y takes the place that x gave back")
    (is (= ["x"] (waiting port)))))

(deftest a-hold-of-another-kind-is-told-again
  (let [port (full-host)
        hold (fn [kind]
               (swap! (:world port) #(-> % (update :now + 1000)
                                         (assoc-in [:answers "x"] {:error "not now" :retry-ms 1000 :hold kind})))
               (queue/pump! port))]
    (queue/admit! port [(ask "x")])
    (ends! port "r1")
    (run! hold [:heap :heap :rate-limit :rate-limit :heap])
    (is (= 3 (count (told port))))))

(deftest the-children-in-the-line-can-be-counted
  (let [port (full-host)]
    (queue/admit! port [(ask "x" "lead")])
    (is (= [{:id "x" :parent "lead"}] (queue/asked-children port)))
    (testing "also while they start"
      (let [port (assoc port :async! (fn [_never-ran] nil))]
        (swap! (:world port) update :rows conj (row "lead" "coordinator:c" :idle))
        (ends! port "r1")
        (is (= ["x"] (queue/pump! port)))
        (is (= [{:id "x" :parent "lead"}] (queue/asked-children port)))))))

(deftest a-spawn-that-waits-again-is-a-request-in-the-line
  (let [port (full-host)]
    (swap! (:world port) assoc-in [:answers "x"] {:error "heap" :retry-ms 1000})
    (queue/admit! port [(ask "x")])
    (queue/admit! port [(ask "y")])
    (ends! port "r1")
    (queue/pump! port)
    (let [line (:waiting @(:state* port))]
      (is (vector? line))
      (is (= #{"x" "y"} (set (map :id line)))))
    (is (= ["x" "y"] (waiting port)) "at its old place")))

(deftest the-hosts-answer-is-read
  (are [response expected] (= expected (host/read-answer response))
    {:type "text" :text "{\"success\":true}"}                          {:ok? true}
    {:type "text" :text "{\"success\":false,\"message\":\"no\"}"}      {:error "no"}
    {:type "text" :text "claimed" :isError true}                       {:error "claimed"}
    {:type "text" :text "{\"success\":true}" :isError true}            {:error "{\"success\":true}"}
    nil                                                                {:error "the host gave no answer"}
    {:type "text" :text "{\"reason\":\"heap-pressure\",\"message\":\"full\",\"retry_after_s\":5}"}
    {:error "full" :retry-ms 5000 :hold :heap}))

;; --- the verb and the pulse -------------------------------------------------

(defn- body [response] (json/read-str (:text response) :key-fn keyword))

(deftest only-an-ancestor-cancels
  (let [port (full-host)]
    (queue/admit! port [(ask "x" "r1")])
    (doseq [who [nil "r2" "coordinator:other"]]
      (is (:isError (queue/handle-spawn-queue port {:cancel "x" :_caller_id who})) (str who)))
    (testing "the caller the host knows is believed, not the id in the arguments"
      (is (:isError (queue/handle-spawn-queue (assoc port :caller (constantly "r2"))
                                              {:cancel "x" :_caller_id "r1"}))))
    (is (= ["x"] (waiting port)))
    (is (= {:cancelled "x"} (body (queue/handle-spawn-queue port {:cancel "x" :_caller_id "coordinator:c"}))))
    (is (= [] (waiting port)))
    (is (:isError (queue/handle-spawn-queue port {:cancel "x" :_caller_id "coordinator:c"})))))

(deftest the-line-can-be-read
  (let [port (full-host)]
    (queue/admit! port [(ask "x")])
    (swap! (:world port) update :now + 5000)
    (is (= {:enabled true
            :queue [{:place 1 :name "x" :parent "coordinator:c" :swarm "coordinator:c"
                     :kind "builder" :priority "medium" :waiting-s 5}]}
           (body (queue/handle-spawn-queue port {}))))
    (is (= {:running 2 :queued 1 :used 4 :limit 4 :state :ok :load-per-core nil :swap-used-pct nil}
           (queue/pulse-entry port)))))

(deftest a-spawn-of-a-killed-parent-leaves-the-line
  (let [port (full-host)]
    (swap! (:world port) update :rows conj (row "lead" "coordinator:c" :idle))
    (queue/admit! port [(ask "x" "lead")])
    (swap! (:world port) assoc :ended {"lead" :killed})
    (ends! port "r1")
    (is (= [] (queue/pump! port)))
    (is (= [[] []] [(waiting port) (started port)]))
    (is (= [["coordinator:c" true]]
           (map (juxt :parent-id #(str/includes? (:message %) "lead was killed"))
                (:shouts @(:world port)))))))

(deftest a-spawn-whose-real-spawner-ended-leaves-the-line
  (doseq [[end word] {:killed "was killed" :ended "has ended"}]
    (let [port (full-host)]
      (swap! (:world port) #(-> % (update :rows conj (row "lead" "coordinator:c" :idle))
                                (assoc :spawners {"x" "lead"})))
      (queue/admit! port [(ask "x" "coordinator:c")])
      (swap! (:world port) assoc :ended {"lead" end})
      (ends! port "r1")
      (is (= [] (queue/pump! port)) "although the parent it names is alive")
      (is (= ["coordinator:c"] (map :parent-id (:shouts @(:world port)))))
      (is (str/includes? (:message (first (:shouts @(:world port)))) (str "lead, who asked for it, " word))))))

(deftest a-named-parent-that-ended-does-not-stop-a-live-spawner
  (let [port (full-host)]
    (swap! (:world port) assoc :spawners {"x" "coordinator:c"} :ended {"lead" :ended})
    (queue/admit! port [(ask "x" "lead")])
    (ends! port "r1")
    (is (= ["x"] (queue/pump! port)))
    (is (= ["x"] (started port)))))

(deftest a-spawn-whose-card-is-taken-never-starts
  (let [port (full-host)]
    (queue/admit! port [(assoc (ask "x") :card "k")])
    (swap! (:world port) assoc :cards {"k" "the card k is done"})
    (ends! port "r1")
    (queue/pump! port)
    (is (= [] (started port)))
    (is (= {} (:reserved @(:state* port))) "its place is free again")
    (is (str/includes? (:message (first (:shouts @(:world port)))) "the card k is done"))))

(def ^:dynamic *ctx* nil)

(deftest a-start-passes-the-gate-by-its-place-and-as-its-caller
  (let [seen (atom nil)
        port (assoc (full-host) :start! host/start!)
        gate #(queue/admit! port [(ask %)])]
    (swap! (:world port) assoc :ctx {:request {:caller-id "lead"} :ling-id "lead"})
    (gate "x")
    (ends! port "r1")
    (with-redefs [resolve/try-resolve
                  {'hive-mcp.context.request/*request-ctx* #'*ctx*
                   'hive-mcp.tools.consolidated.agent/handle-gated-spawn
                   (fn [params]
                     (reset! seen {:name  (:name params) :ctx *ctx* :ling caller/*ling-id*
                                   :own   (gate "x")
                                   :child @(future (gate "child-of-x"))})
                     {:type "text" :text "{\"success\":true}"})}]
      (is (= ["x"] (queue/pump! port))))
    (is (= {:name "x" :ctx {:caller-id "lead"} :ling "lead" :own nil} (dissoc @seen :child)))
    (is (str/starts-with? (:child @seen) "QUEUED")
        "a ling started from the line gives its own children no free place")
    (is (= [["x" :progress]] (told port)))))

(deftest the-gate-asks-twice-for-a-batch
  (testing "a named operation passes by its place, on a host the batch just filled"
    (let [port (stub)]
      (is (nil? (queue/admit! port [(assoc (ask "a") :batch? true) (assoc (ask "b") :batch? true)])))
      (is (= [nil nil] (mapv #(queue/admit! port [(ask %)]) ["a" "b"])))
      (is (str/starts-with? (queue/admit! port [(ask "c")]) "QUEUED"))))
  (testing "a nameless operation takes its place when it is asked again"
    (let [port     (stub)
          nameless {:name nil :parent "coordinator:c" :params {:type "ling"}}]
      (is (nil? (queue/admit! port (repeat 2 (assoc nameless :batch? true)))))
      (is (= [nil nil] [(queue/admit! port [nameless]) (queue/admit! port [nameless])]))
      (is (str/starts-with? (queue/admit! port [nameless]) "QUEUED")))))
