(ns hive-agent.sixth-sense.cursor-test
  "Consume-once `ss drain`: the pure per-consumer cursor step, the sensorium
   holding it, and the MCP verbs over a recording sense-store port."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.data.json :as json]
            [hive-agent.events.handlers :as handlers]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.state :as state]))

(defn- sense [i cls]
  {:sense/id (str "s" i) :sense/class cls :sense/agent "a" :sense/project "p"
   :sense/parent "c" :sense/text (str i) :sense/at i})

(defn- ids [batch] (mapv :sense/id (:senses batch)))

(deftest claim-is-consume-once-per-consumer
  (let [l0 (reduce slog/append (slog/empty-log "e") (map #(sense % :sense/blocked) (range 1 4)))
        {c1 :cursors b1 :batch} (slog/claim {} "coord" l0 nil nil nil)
        {c2 :cursors b2 :batch} (slog/claim c1 "coord" l0 nil nil nil)]
    (is (= [] (ids b1)) "a new consumer starts at the HEAD: nothing said before it arrived")
    (is (= 3 (get c1 "coord")) "and its cursor lands on the head, not on 0")
    (is (= [] (ids b2)) "second drain with nothing new gets nothing")
    (is (= 3 (get c2 "coord")))
    (testing "a new sense is delivered once"
      (let [l1 (slog/append l0 (sense 4 :sense/error))
            {c3 :cursors b3 :batch} (slog/claim c2 "coord" l1 nil nil nil)]
        (is (= ["s4"] (ids b3)))
        (is (= [] (ids (:batch (slog/claim c3 "coord" l1 nil nil nil)))))
        (testing "consumers are independent"
          (is (= [] (ids (:batch (slog/claim c3 "ling-7" l1 nil nil nil))))
              "a second new consumer also starts at the head")
          (let [l2 (slog/append l1 (sense 5 :sense/error))
                {c4 :cursors} (slog/claim c3 "ling-7" l1 nil nil nil)]
            (is (= ["s5"] (ids (:batch (slog/claim c4 "ling-7" l2 nil nil nil))))
                "and hears what is said after it joined")))))
    (testing "an explicit cursor replays but never moves the stored cursor back"
      (let [{c :cursors b :batch} (slog/claim c2 "coord" l0 nil nil 1)]
        (is (= ["s2" "s3"] (ids b)))
        (is (= 3 (get c "coord")))))
    (testing "a limit resumes after the last returned sense"
      (let [{c :cursors b :batch} (slog/claim {} "coord" l0 nil 2 0)]
        (is (= ["s1" "s2"] (ids b)) "an explicit cursor 0 reads the retained backlog")
        (is (= ["s3"] (ids (:batch (slog/claim c "coord" l0 nil 2 nil)))))))))

(deftest from-oldest-is-the-only-way-to-read-the-backlog
  (let [l0 (reduce slog/append (slog/empty-log "e") (map #(sense % :sense/blocked) (range 1 4)))]
    (testing "the default is the head"
      (is (= [] (ids (:batch (slog/claim {} "new" l0 nil nil nil))))))
    (testing "from=oldest replays the retained senses for a consumer with no cursor"
      (is (= ["s1" "s2" "s3"] (ids (:batch (slog/claim {} "new" l0 nil nil 0)))))
      (is (= ["s1" "s2"] (ids (:batch (slog/claim {} "newer" l0 nil 2 0))))))
    (testing "an explicit 0 replays, and never moves the stored cursor back"
      (let [{c :cursors} (slog/claim {} "has" l0 nil nil nil)]
        (is (= ["s1" "s2" "s3"] (ids (:batch (slog/claim c "has" l0 nil nil 0)))))
        (is (= 3 (get (:cursors (slog/claim c "has" l0 nil nil 0)) "has"))
            "the stored cursor stays at the head, so the next implicit drain is empty")))))

(defn- feed! [s & shouts]
  (doseq [sh shouts] (state/sense! s sh)))

(deftest sensorium-drain-for-is-consume-once-under-concurrency
  (let [s (state/->sensorium {:clock (constantly 0)})]
    (apply feed! s (for [i (range 40)]
                     {:agent-id (str "l" i) :event-type :completed :shout-id (str "x" i)}))
    (let [_       (swap! (:cursors* s) assoc "coord" 0)  ; never drained: reads 1..40
          drain   #(state/drain-for! s "coord" nil nil 5)
          batches (mapv deref (doall (for [_ (range 8)] (future (drain)))))
          more    (loop [acc []] (let [b (state/drain-for! s "coord" nil nil 5)]
                                   (if (seq (:senses b)) (recur (into acc (:senses b))) acc)))
          all     (concat (mapcat :senses batches) more)]
      (is (= 40 (count all)) "every sense delivered")
      (is (= 40 (count (distinct (map :sense/id all)))) "none delivered twice"))
    (is (= [] (:senses (state/drain-for! s "coord" nil nil nil))))
    (is (= 40 (count (state/recent s nil 100))) "recent still sees everything")))

(deftest a-new-consumer-does-not-replay-the-backlog
  (let [s (state/->sensorium {:clock (constantly 0)})]
    (feed! s {:agent-id "l1" :event-type :completed :message "old" :shout-id "a"})
    (is (= [] (mapv :sense/text (:senses (state/drain-for! s "fresh" nil nil nil))))
        "a consumer with no cursor starts at the head")
    (is (= ["old"] (mapv :sense/text (:senses (state/drain-for! s "other" 0 nil nil))))
        "from=oldest is the opt-in that reads the retained backlog")
    (is (= ["old"] (mapv :sense/text (:senses (state/drain-for! s "fresh" 0 nil nil))))
        "an explicit cursor 0 replays the backlog, without moving the stored cursor back")
    (is (= [] (mapv :sense/text (:senses (state/drain-for! s "fresh" nil nil nil))))
        "and the next implicit drain is empty: the stored cursor stayed at the head")
    (feed! s {:agent-id "l2" :event-type :failed :message "new" :shout-id "b"})
    (is (= ["new"] (mapv :sense/text (:senses (state/drain-for! s "fresh" nil nil nil))))
        "a consumer that started at the head hears what is said after it arrived")
    (is (= [] (mapv :sense/text (:senses (state/drain-for! s "brand-new" nil nil nil))))
        "a consumer arriving now starts at the head and hears none of the past")))

(defn- recording-port
  "The api sense port over `s`, recording each call."
  [s]
  (let [calls (atom [])
        port  (api/sense-port s)]
    [calls
     {:drain! (fn [opts] (swap! calls conj [:drain! opts]) ((:drain! port) opts))
      :recent (fn [opts] (swap! calls conj [:recent opts]) ((:recent port) opts))}]))

(defn- call [port p]
  (json/read-str (:text (tool/handle-ss port p))))

(deftest ss-drain-verb-consumes-once-and-recent-does-not
  (let [s (state/->sensorium {:clock (constantly 0)})
        [calls port] (recording-port s)]
    (feed! s {:agent-id "l1" :event-type :completed :message "done" :shout-id "a"}
           {:agent-id "l2" :event-type :blocked :message "stuck" :shout-id "b"})
    (is (= [] (get (call port {:command "drain"}) "senses"))
        "a first drain starts at the head: the backlog is not replayed")
    (is (= ["done" "stuck"] (map #(get % "text") (get (call port {:command "drain" :consumer "oldest" :from "oldest"}) "senses")))
        "from=oldest hands over the retained backlog")
    (is (= [] (get (call port {:command "drain"}) "senses")) "no new senses -> nothing")
    (is (= 2 (count (get (call port {:command "recent"}) "senses"))) "recent is not consumed")
    (is (= [] (get (call port {:command "ss drain"}) "senses")) "recent did not rewind drain")
    (feed! s {:agent-id "l3" :event-type :failed :message "boom" :shout-id "c"})
    (is (= ["error"] (map #(get % "class") (get (call port {:command "drain"}) "senses"))))
    (testing "the consumer is the explicit one, else the transport caller, else coordinator"
      ;; these senses name no parent, so a named caller asks for every parent.
      ;; A NEW consumer starts at the head, so it reads the backlog only when
      ;; it asks for it: from="oldest" replays what the retained log holds.
      (is (= 3 (count (get (call port {:command "drain" :_caller_id "ling-9" :parent "*" :from "oldest"}) "senses"))))
      (is (= 3 (count (get (call port {:command "drain" :_caller_id "ling-9" :consumer "watch" :parent "*"
                                           :from "oldest"}) "senses"))))
      (is (= [] (get (call port {:command "drain" :consumer "watch" :parent "*"}) "senses")))
      (is (= [] (get (call port {:command "drain" :_caller_id "ling-9" :parent "*"}) "senses"))
          "without from=oldest a new consumer hears only what comes next")
      (is (= ["coordinator" "oldest" "coordinator" "coordinator" "coordinator" "ling-9" "watch" "watch" "ling-9"]
             (keep (fn [[k o]] (when (= :drain! k) (:consumer o))) @calls))))))

(deftest consumer-id-resolution
  (is (= "coordinator" (tool/consumer-id {})))
  (is (= "coordinator" (tool/consumer-id {:consumer " " :_caller_id ""})))
  (is (= "ling-1" (tool/consumer-id {:_caller_id "ling-1"})))
  (is (= "w" (tool/consumer-id {:consumer "w" :_caller_id "ling-1"}))))

(defn- effect->shout
  "The fanout shout a :hivemind/shout effect becomes."
  [{:keys [agent-id event-type message data]}]
  (merge data {:agent-id agent-id :event-type event-type :message message}))

(deftest error-exit-and-blocked-emit-senses
  (let [failed    ((var-get #'handlers/spawn-failed-effects)
                   {:agent-id "l1" :turns 3 :tool-calls 2 :error-message "handler error"})
        completed ((var-get #'handlers/spawn-completed-effects)
                   {:agent-id "l2" :turns 50 :tool-calls 40})
        class-of  #(:sense/class (core/perceive % core/open-receptor))]
    (is (= :sense/error (class-of (effect->shout (:hivemind/shout failed)))))
    (is (= :sense/completed (class-of (effect->shout (:hivemind/shout completed)))))
    (is (= :sense/blocked (class-of {:agent-id "l3" :event-type "blocked" :message "?"})))
    (is (nil? (class-of {:agent-id "l4" :event-type :progress :message "turn 3"}))
        "per-turn progress is not a sense")))
