(ns hive-agent.sixth-sense.scope-prune-test
  "Who a reader hears by default (`scoped-receptor`), and which consumers the
   log stops carrying (`prune-cursors`). Both pure."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.state :as state]))

(defn- sense [i parent]
  {:sense/id (str "s" i) :sense/class :sense/blocked :sense/agent (str "l" i)
   :sense/project "p" :sense/parent parent :sense/text (str "t" i) :sense/at i})

(defn- log-of [capacity n]
  (reduce slog/append (slog/empty-log "e" capacity)
          (map #(sense % (if (even? %) "c:1" "c:2")) (range 1 (inc n)))))

;; =============================================================================
;; scoped-receptor
;; =============================================================================

(defn- scope
  "`scoped-receptor` as {:parent :projects :classes} with nil keys dropped."
  [tuned caller params]
  (some->> (tool/scoped-receptor tuned caller params) (filter (comp some? val)) (into {})))

(deftest the-default-scope-is-the-caller
  (testing "nothing named, nothing tuned: the caller's own lings"
    (is (= {:parent "c:1"} (scope nil "c:1" {})))
    (is (= {:parent "c:1"} (scope {} "c:1" {}))))
  (testing "no caller id known: nothing scopes the call, as before"
    (is (nil? (tool/scoped-receptor {} nil {})))
    (is (= {:projects ["p"]} (scope {} nil {:projects ["p"]}))))
  (testing "a named parent is taken as given"
    (is (= {:parent "c:9"} (scope {} "c:1" {:parent " c:9 "}))))
  (testing "narrowing by project or class never widens by parent"
    (is (= {:parent "c:1" :projects ["p"]} (scope {} "c:1" {:projects ["p"]})))
    (is (= {:parent "c:1" :classes ["error"]} (scope {} "c:1" {:classes ["error"] :parent ""})))
    (is (= {:parent "c:1" :classes [:sense/blocked]}
           (scope {:receptor/classes #{:sense/blocked}} "c:1" {}))
        "nor does a tuning that names no parent"))
  (testing "\"*\" hears every parent, on the call or tuned"
    (is (= {:classes ["ask"]} (scope {} "c:1" {:parent "*" :classes ["ask"]})))
    (is (= {:classes [:sense/ask]}
           (scope {:receptor/parent "*" :receptor/classes #{:sense/ask}} "c:1" {})))))

(deftest a-tuning-is-defaults-and-a-filter-on-the-call-only-narrows
  (let [tuned {:receptor/parent "c:X" :receptor/projects #{"p1"} :receptor/classes #{:sense/blocked}}]
    (testing "each key comes from the call when named, else from the tuning"
      (is (= {:parent "c:X" :projects ["p1"] :classes [:sense/blocked]} (scope tuned "c:me" {})))
      (is (= {:parent "c:X" :projects ["p2"] :classes [:sense/blocked]} (scope tuned "c:me" {:projects ["p2"]})))
      (is (= {:parent "c:X" :projects ["p1"] :classes ["error"]} (scope tuned "c:me" {:classes ["error"]})))
      (is (= {:parent "c:9" :projects ["p1"] :classes [:sense/blocked]} (scope tuned "c:me" {:parent "c:9"})))
      (is (= {:parent "c:X" :projects ["p1"] :classes ["error"]} (scope tuned nil {:classes ["error"]}))
          "a caller without an id keeps the process-wide parent too"))
    (testing "a reader tuned to every parent still hears every parent when it adds a filter"
      (is (= {:classes ["blocked"]} (scope {:receptor/parent "*"} "c:me" {:classes ["blocked"]})))))
  (testing "end to end: the filtered read is a subset of the unfiltered one"
    (let [s      (state/->sensorium {:clock (constantly 0) :project-fn (constantly nil)})
          port   (api/sense-port s)
          agents (fn [r] (set (map #(get % "agent") (get (json/read-str (:text r)) "senses"))))]
      (state/sense! s {:agent-id "mine" :event-type :blocked :message "x" :data {:parent-id "c:me"}})
      (state/sense! s {:agent-id "theirs" :event-type :blocked :message "x" :data {:parent-id "c:other"}})
      (state/sense! s {:agent-id "done" :event-type :completed :message "x" :data {:parent-id "c:other"}})
      (tool/handle-tune port {:_caller_id "c:me" :parent "*"})
      (is (= #{"mine" "theirs" "done"} (agents (tool/handle-recent port {:_caller_id "c:me"}))))
      (is (= #{"mine" "theirs"} (agents (tool/handle-recent port {:_caller_id "c:me" :classes ["blocked"]})))))))

(deftest a-wait-hides-no-more-silently-than-a-drain
  (let [s     (state/->sensorium {:clock (constantly 0) :project-fn (constantly nil)})
        clock (atom 0)
        port  (assoc (api/sense-port s) :now-ms #(deref clock) :sleep-ms (fn [ms] (swap! clock + ms)))
        body  (fn [r] (json/read-str (:text r)))]
    (state/sense! s {:agent-id "orphan" :event-type :blocked :message "x"})
    (state/sense! s {:agent-id "old" :event-type :blocked :message "x" :data {:parent-id "c:old"}})
    (is (= {"timeout" true "hidden" {"count" 2 "orphans" 1 "after" 0}}
           (dissoc (body (tool/handle-wait port {:_caller_id "c:me" :consumer "c:me" :timeout_s 2 :from "oldest"})) "pulse"))
        "summed over every poll of the wait, from where the wait started")
    (state/sense! s {:agent-id "other" :event-type :blocked :message "x" :data {:parent-id "c:old"}})
    (state/sense! s {:agent-id "mine" :event-type :blocked :message "x" :data {:parent-id "c:me"}})
    ;; a fresh consumer: from=oldest is what reads the span the wait above
    ;; already consumed, so the hidden count starts from 0 again
    (let [r (body (tool/handle-wait port {:_caller_id "c:me" :consumer "c:new" :timeout_s 0 :from "oldest"}))]
      (is (= ["mine"] (mapv #(get % "agent") (get r "senses"))))
      (is (= {"count" 3 "orphans" 1 "after" 0} (get r "hidden")) "on a match too"))))

(deftest what-a-scope-hides-is-counted-never-silent
  ;; measured shape: a coordinator resumed under a new pid, an ask stored
  ;; without a parent, an agent that names none. A plain drain used to
  ;; consume all three unseen and say nothing.
  (let [s     (state/->sensorium {:clock (constantly 0) :project-fn (constantly nil)})
        port  (api/sense-port s)
        shout (fn [agent parent] (cond-> {:agent-id agent :event-type :blocked :message "stuck"}
                                   parent (assoc :data {:parent-id parent})))
        body  (fn [r] (json/read-str (:text r)))]
    (state/sense! s (shout "orphan-ask" nil))
    (state/sense! s (shout "old-pid-ling" "coordinator:36290"))
    (state/sense! s (shout "mine" "coordinator:99999"))
    (let [r (body (tool/handle-drain port {:_caller_id "coordinator:99999" :from "oldest"}))]
      (is (= ["mine"] (mapv #(get % "agent") (get r "senses"))))
      (is (= {"count" 2 "orphans" 1 "after" 0} (get r "hidden"))
          "two senses were consumed unseen, one of them nobody's")
      (testing "and the span replays through a wider receptor"
        (is (= ["orphan-ask" "old-pid-ling" "mine"]
               (mapv #(get % "agent")
                     (get (body (tool/handle-drain port {:_caller_id "coordinator:99999"
                                                         :cursor (get-in r ["hidden" "after"])
                                                         :parent "*"}))
                          "senses"))))))
    (is (not (contains? (body (tool/handle-drain port {:_caller_id "coordinator:99999"})) "hidden"))
        "nothing hidden, nothing said")))

(deftest tuning-to-every-parent-never-poisons-the-process-wide-receptor
  (let [s    (state/->sensorium {:clock (constantly 0) :project-fn (constantly nil)})
        port (api/sense-port s)]
    (state/sense! s {:agent-id "l1" :event-type :blocked :message "stuck" :data {:parent-id "c:1"}})
    (tool/handle-tune port {:parent "*" :classes ["blocked"]})
    (is (= {:receptor/classes #{:sense/blocked}} (state/receptor s)) "no literal \"*\" parent")
    (is (= ["l1"] (mapv :sense/agent (:senses (state/drain s nil))))
        "the receptor contract (api/drain) still hears")))

(deftest one-readers-tune-touches-no-other-reader
  ;; measured 2026-10-13: coordinator A ran `ss tune parent=A`; coordinator
  ;; B's unscoped `ss recent` then returned only A's lings, and B's unscoped
  ;; drain consumed its own lings' senses unseen.
  (let [s      (state/->sensorium {:clock (constantly 0) :project-fn (constantly nil)})
        port   (api/sense-port s)
        stuck  (fn [agent parent] {:agent-id agent :event-type :blocked :message "stuck"
                                   :data {:parent-id parent :project-id "p"}})
        agents (fn [r] (mapv #(get % "agent") (get (json/read-str (:text r)) "senses")))]
    (state/sense! s (stuck "a-ling" "c:A"))
    (state/sense! s (stuck "b-ling" "c:B"))
    (tool/handle-tune port {:_caller_id "c:A" :parent "c:A" :classes ["blocked"]})
    (is (= ["b-ling"] (agents (tool/handle-drain port {:_caller_id "c:B" :from "oldest"})))
        "B still hears its own lings, and consumed nothing else of its own")
    (is (= ["a-ling"] (agents (tool/handle-drain port {:_caller_id "c:A" :from "oldest"}))))
    (is (= {} (state/receptor s)) "the process-wide receptor was never touched")
    (testing "tuning to every parent, then clearing it"
      (tool/handle-tune port {:_caller_id "c:A" :parent "*"})
      (is (= ["a-ling" "b-ling"] (agents (tool/handle-recent port {:_caller_id "c:A"}))))
      (is (= ["b-ling"] (agents (tool/handle-recent port {:_caller_id "c:B"}))))
      (tool/handle-tune port {:_caller_id "c:A"})
      (is (= ["a-ling"] (agents (tool/handle-recent port {:_caller_id "c:A"})))))))

(deftest a-limit-that-is-not-positive-consumes-nothing-unseen
  (let [log (log-of 8 3)]
    (doseq [limit [0 -1]]
      (let [{:keys [cursors batch]} (slog/claim {"c" 0} "c" log {} limit nil)]
        (is (= 3 (count (:senses batch))) (str "limit " limit " is no limit"))
        (is (= {"c" 3} cursors))))))

(deftest a-drain-hears-its-own-swarm-unless-told-otherwise
  (let [s    (state/->sensorium {:clock (constantly 0) :project-fn (constantly nil)})
        port (api/sense-port s)
        ask  (fn [agent parent] {:agent-id agent :event-type :blocked :message "stuck"
                                 :data {:parent-id parent :project-id "p"}})
        agents (fn [r] (mapv #(get % "agent") (get (json/read-str (:text r)) "senses")))]
    (state/sense! s (ask "mine" "c:1"))
    (state/sense! s (ask "theirs" "c:2"))
    (is (= ["mine"] (agents (tool/handle-recent port {:_caller_id "c:1"}))))
    (is (= ["mine" "theirs"] (agents (tool/handle-recent port {:_caller_id "c:1" :parent "*"}))))
    (is (= ["theirs"] (agents (tool/handle-recent port {:_caller_id "c:1" :parent "c:2"}))))
    (is (= ["mine" "theirs"] (agents (tool/handle-recent port {})))
        "a transport that names no caller hears everything")
    (testing "the process-wide receptor scopes a caller without an id, and only it"
      (state/tune! s {:receptor/parent "c:2"})
      (is (= ["theirs"] (agents (tool/handle-recent port {}))))
      (is (= ["mine"] (agents (tool/handle-recent port {:_caller_id "c:1"})))))))

;; =============================================================================
;; prune-cursors
;; =============================================================================

(deftest consumers-the-log-rolled-past-are-dropped
  (let [log (log-of 4 10)]                                   ; retains 7..10
    (is (= {"caught-up" 10 "lagging" 7 "at-edge" 6 "ahead" 99}
           (slog/prune-cursors {"caught-up" 10 "lagging" 7 "at-edge" 6 "dead" 5 "ancient" 0 "ahead" 99}
                               log))
        "a cursor at 6 lost nothing (it reads 7..10) and stays; 5 already lost sense 6")
    (is (= {"dead" 5} (slog/prune-cursors {"dead" 5} log "dead")) "the draining consumer is kept"))
  (testing "a drain by anyone drops them, and status no longer lists them"
    (let [{:keys [cursors]} (slog/claim {"dead" 1 "me" 8} "me" (log-of 4 10) {} nil nil)]
      (is (= {"me" 10} cursors))))
  (testing "a consumer primed at 0 on an empty log is a live reader, not a stale one"
    (is (= {"fresh#channel" 0} (slog/prune-cursors {"fresh#channel" 0} (slog/empty-log "e"))))
    (is (= {"fresh#channel" 0 "me" 0}
           (:cursors (slog/claim {"fresh#channel" 0} "me" (slog/empty-log "e") {} nil nil))))))

(defspec dropping-a-stale-consumer-changes-no-later-drain 300
  (prop/for-all [capacity (gen/choose 1 8)
                 n        (gen/choose 0 20)
                 cursor   (gen/choose 0 25)
                 more     (gen/choose 0 6)
                 limit    (gen/one-of [(gen/return nil) (gen/choose 1 5)])
                 scoped?  gen/boolean]
    (let [log      (log-of capacity n)
          cursors  {"x" cursor}
          pruned   (slog/prune-cursors cursors log)
          later    (reduce slog/append log (map #(sense (+ 100 %) "c:1") (range more)))
          receptor (if scoped? {:receptor/parent "c:1"} {})
          ;; the WHOLE batch: senses, cursor, :dropped?, :hidden, :orphans.
          ;; :from is where the read started, the one thing dropping a
          ;; cursor is allowed to change.
          drain    (fn [cs] (update (slog/claim cs "x" later receptor limit nil) :batch dissoc :from))]
      ;; Dropping a consumer the log rolled past turns it into a NEW one: its
      ;; next drain reads what a consumer with no cursor reads. A cursor the
      ;; log did not roll past is KEPT and its drain is unchanged.
      (if (= pruned cursors)
        (= (drain cursors) (drain pruned))
        (= (drain pruned) (drain {}))))))
