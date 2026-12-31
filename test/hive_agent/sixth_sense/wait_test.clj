;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-agent.sixth-sense.wait-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.wait-params :as wait-params]))

(def sense {:sense/id "s1" :sense/class :sense/blocked :sense/agent "child"
            :sense/parent "root" :sense/project "p" :sense/text "help" :sense/at 10})

(deftrifecta wait-outcome
  hive-agent.sixth-sense.mcp-tool/wait-outcome
  {:golden-path "test/golden/ss-wait-outcome.edn"
   :cases {:empty {:senses [] :cursor 3 :epoch "e"}
           :match {:senses [sense] :cursor 4 :epoch "e"}}
   :gen (gen/elements [{:senses [] :cursor 3 :epoch "e"}
                        {:senses [sense] :cursor 4 :epoch "e"}])
   :pred #(or (nil? %) (and (map? %) (= 1 (count (get % "senses")))))
   :num-tests 30
   :mutations [["always timeout" (fn [_] nil)]
               ["empty match" (fn [_] {"senses" []})]]})

(deftest wait-consumes-only-once-and-honors-receptor
  (let [log* (atom (slog/empty-log "e"))
        cursors (atom {})
        time (atom 0)
        seen (atom [])
        port {:now-ms (fn [] @time)
              :sleep-ms (fn [ms] (swap! time + ms))
              :drain! (fn [{:keys [consumer receptor cursor] :as opts}]
                        (swap! seen conj opts)
                        (let [{next-cursors :cursors batch :batch}
                              (slog/claim @cursors consumer @log* (core/->receptor receptor) nil cursor)]
                          (reset! cursors next-cursors)
                          batch))}
        opts {:consumer "client" :cursor 0 :receptor {:parent "root" :projects ["p"] :classes ["blocked"]}}]
    (swap! log* slog/append (assoc sense :sense/id "hidden" :sense/project "other"))
    (is (= {"timeout" true "hidden" {"count" 1 "orphans" 0 "after" 0}} (tool/poll-wait port opts 0))
        "the sense the receptor consumed unseen is counted")
    (swap! log* slog/append sense)
    (is (= "s1" (get-in (tool/poll-wait port (dissoc opts :cursor) 1000) ["senses" 0 "id"]))
        "the explicit cursor was spent on the first poll; the stored one resumes")
    (is (= {"timeout" true} (tool/poll-wait port (dissoc opts :cursor) 0)))
    (is (= "s1" (get-in (tool/poll-wait port (assoc opts :consumer "another" :cursor 0) 0) ["senses" 0 "id"]))
        "a second NEW consumer reads the backlog on its own first poll")
    (is (every? #(= "client" (:consumer %)) (take 3 @seen)))))

(deftest wait-consumer-does-not-consume-default-drain
  (let [log* (atom (slog/append (slog/empty-log "e") sense))
        cursors (atom {})
        port {:drain! (fn [{:keys [consumer receptor cursor limit from-oldest?]}]
                        (let [{next-cursors :cursors batch :batch}
                              (slog/claim @cursors consumer @log* (core/->receptor receptor) limit cursor)]
                          (reset! cursors next-cursors)
                          batch))}
        clock {:now-ms (constantly 0) :sleep-ms (fn [_] (throw (Exception. "unexpected sleep")))}]
    (is (= "s1" (get-in (json/read-str (:text (tool/handle-wait port clock {:consumer "watch-A" :timeout_s 0 :from "oldest"})))
                        ["senses" 0 "id"])))
    (is (= "s1" (get-in (json/read-str (:text (tool/handle-drain port {:from "oldest"}))) ["senses" 0 "id"])))
    (is (= {"watch-A" 1 "coordinator" 1} @cursors))))

(deftest wait-bounds-its-answer-so-it-never-overflows-the-client
  ;; an earlier bug report: one wait of 5 senses was 295,616 characters.
  (let [big (apply str (repeat 50000 "x"))
        senses (mapv #(assoc sense :sense/id (str "s" %) :sense/text big) (range 30))
        seen (atom nil)
        port {:drain! (fn [opts] (reset! seen opts) {:senses (take (or (:limit opts) 1000) senses) :cursor 30})}
        clock {:now-ms (constantly 0) :sleep-ms (fn [_] nil)}
        out (json/read-str (:text (tool/handle-wait port clock {:timeout_s 0})))]
    (is (= tool/wait-default-limit (:limit @seen)) "a wait with no limit asks for the default")
    (is (= 20 (count (get out "senses"))))
    (is (every? #(= tool/wait-text-chars (count (get % "text"))) (get out "senses")))
    (is (every? #(true? (get % "truncated")) (get out "senses")))
    (is (< (count (:text (tool/handle-wait port clock {:timeout_s 0}))) 100000)))
  (testing "a caller's own limit wins, and short senses are untouched"
    (let [port {:drain! (fn [opts] {:senses (take (:limit opts) [sense sense]) :cursor 2})}
          out (json/read-str (:text (tool/handle-wait port {:now-ms (constantly 0) :sleep-ms (fn [_] nil)}
                                                      {:timeout_s 0 :limit 1})))]
      (is (= 1 (count (get out "senses"))))
      (is (nil? (get-in out ["senses" 0 "truncated"]))))))

(deftest mounted-wait-interrupt-ends-poll-and-restores-flag
  (let [sleeps (atom 0)
        port {:drain! (fn [_] {:senses [] :cursor 0})
              :now-ms (constantly 0)
              :sleep-ms (fn [_] (swap! sleeps inc) (throw (InterruptedException. "cancelled")))}
        ;; The contribution mounts guarded leaves; inject sleep at the port.
        handler (get-in (tool/handlers-for port) ["wait"])
        guarded-handler (#'tool/guarded handler)]
    (try
      (let [answer (guarded-handler {:consumer "watch-A" :timeout_s 1})
            interrupted? (.isInterrupted (Thread/currentThread))]
        (is interrupted?)
        (is (= {"interrupted" true} (json/read-str (:text answer))))
        (is (not (:isError answer)))
        (is (= 1 @sleeps)))
      (finally (Thread/interrupted)))))

(deftest wait-sleeps-only-up-to-deadline-and-parses-wire-params
  (let [time (atom 0)
        calls (atom [])
        port {:drain! (fn [opts] (swap! calls conj opts) {:senses [] :cursor 0})}
        clock {:now-ms (fn [] @time) :sleep-ms (fn [ms] (swap! time + ms))}
        r (tool/handle-wait port clock {:timeout_s "0.003" :consumer "x"
                                        :projects "[\"p\"]" :classes ["blocked"]})]
    (is (= {"timeout" true} (json/read-str (:text r))))
    (is (= 3 @time))
    (is (= #{"p"} (:receptor/projects (core/->receptor (:receptor (first @calls))))))
    (is (= #{:sense/blocked} (:receptor/classes (core/->receptor (:receptor (first @calls))))))
    (is (= "x" (:consumer (first @calls))))
    (is (= 2 (count @calls))))
  (let [calls (atom 0)
        port {:drain! (fn [_] (swap! calls inc) (throw (Exception. "should not drain"))) }]
    (doseq [params [{:timeout_s 101 :consumer "x"}
                    {:timeout_s 115 :consumer "x"}
                    {:timeout_s -1 :consumer "x"}
                    {:timeout_s 1.0e100 :consumer "x"}
                    {:timeout_ms 100001 :consumer "x"}
                    {:timeout_ms 118000 :consumer "x"}
                    {:timeout_ms "soon" :consumer "x"}
                    {:timeout_s 0 :consumer "   "}
                    {:timeout_s 0 :consumer 7}]]
      (let [r (tool/handle-wait port params)]
        (is (:isError r))
        (is (clojure.string/includes? (get (json/read-str (:text r)) "error")
                                      (if (= "x" (:consumer params)) "timeout_s" "consumer")))))
    (is (zero? @calls))))

(defn- log-port
  "A sense port over `log*` that keeps each consumer's cursor in `cursors`."
  [log* cursors]
  {:drain! (fn [{:keys [consumer receptor cursor limit from-oldest?]}]
             (let [{next-cursors :cursors batch :batch}
                   (slog/claim @cursors consumer @log* (core/->receptor receptor) limit cursor)]
               (reset! cursors next-cursors)
               batch))})

(deftest wait-shares-the-default-drain-cursor
  (let [log* (atom (slog/append (slog/empty-log "e") sense))
        cursors (atom {})
        port (log-port log* cursors)
        clock {:now-ms (constantly 0) :sleep-ms (fn [_] (throw (Exception. "unexpected sleep")))}
        caller {:_caller_id "coordinator:7" :parent "*"}]
    (is (= "s1" (get-in (json/read-str (:text (tool/handle-wait port clock (assoc caller :timeout_s 0 :from "oldest"))))
                        ["senses" 0 "id"]))
        "no consumer is no error")
    (is (= [] (get (json/read-str (:text (tool/handle-drain port caller))) "senses"))
        "the caller's default drain does not hear again what its default wait delivered")
    (is (= {"coordinator:7" 1} @cursors))))

(deftest wait-after-drain-replays-nothing
  (let [log* (atom (reduce slog/append (slog/empty-log "e")
                           (for [i (range 20)]
                             (assoc sense :sense/id (str "old" i)
                                    :sense/parent (if (even? i) "coordinator:7" "other")))))
        cursors (atom {})
        port (log-port log* cursors)
        time (atom 0)
        clock {:now-ms (fn [] @time) :sleep-ms (fn [ms] (swap! time + ms))}
        caller {:_caller_id "coordinator:7"}]
    (is (= 10 (count (get (json/read-str (:text (tool/handle-drain port (assoc caller :from "oldest")))) "senses")))
        "from=oldest reads the retained backlog this caller's receptor admits")
    (is (= [] (get (json/read-str (:text (tool/handle-drain port caller))) "senses")))
    (is (= {"timeout" true} (json/read-str (:text (tool/handle-wait port clock (assoc caller :timeout_s 2)))))
        "senses the caller already drained are not delivered again")
    (is (= 2000 @time) "the wait blocked until its timeout")))

(deftest wait-blocks-until-a-new-sense
  (let [log* (atom (slog/append (slog/empty-log "e") (assoc sense :sense/parent "coordinator:7" :sense/id "old")))
        cursors (atom {})
        port (log-port log* cursors)
        time (atom 0)
        clock {:now-ms (fn [] @time)
               :sleep-ms (fn [ms]
                           (swap! time + ms)
                           (when (= 3000 @time)
                             (swap! log* slog/append (assoc sense :sense/parent "coordinator:7" :sense/id "new"))))}
        caller {:_caller_id "coordinator:7"}]
    (tool/handle-drain port (assoc caller :from "oldest"))
    (is (= ["new"] (mapv #(get % "id") (get (json/read-str (:text (tool/handle-wait port clock (assoc caller :timeout_s 10))))
                                           "senses"))))
    (is (= 3000 @time) "the wait answered when the new sense arrived, not before")
    (is (= [] (get (json/read-str (:text (tool/handle-drain port caller))) "senses"))
        "drain after the wait finds nothing left to deliver")))

(deftest wait-honors-timeout-ms
  ;; The host takes a top-level timeout_ms as its own read deadline for the
  ;; call, so the wait must return before it, by transport-margin-ms, or the
  ;; caller gets "Read timed out" instead of {timeout true}.
  (doseq [params [{:consumer "x" :timeout_ms 2500}
                  {"consumer" "x" "timeout_ms" 2500}
                  {:consumer "x" "timeout_ms" "2500"}]]
    (let [time (atom 0)
          port {:drain! (fn [_] {:senses [] :cursor 0})}
          clock {:now-ms (fn [] @time) :sleep-ms (fn [ms] (swap! time + ms))}]
      (is (= {"timeout" true} (json/read-str (:text (tool/handle-wait port clock params)))))
      (is (= 1500 @time)
          (str "timeout_ms is read, keyword- or string-keyed, and the wait ends "
               "1 s before the host's read deadline: " (pr-str params)))))
  (let [time (atom 0)
        port {:drain! (fn [_] {:senses [] :cursor 0})}
        clock {:now-ms (fn [] @time) :sleep-ms (fn [ms] (swap! time + ms))}]
    (tool/handle-wait port clock {:consumer "x" :timeout_ms 400})
    (is (= 0 @time) "a timeout_ms under the margin returns at once, never negative"))
  (let [time (atom 0)
        port {:drain! (fn [_] {:senses [] :cursor 0})}
        clock {:now-ms (fn [] @time) :sleep-ms (fn [ms] (swap! time + ms))}]
    (tool/handle-wait port clock {:consumer "x" :timeout_s 1 :timeout_ms 90000})
    (is (= 1000 @time) "timeout_s wins over timeout_ms")))

(deftest wait-honors-string-keyed-params
  (let [time (atom 0)
        seen (atom nil)
        port {:drain!   (fn [opts] (reset! seen opts) {:senses [] :cursor 0})
              :now-ms   (fn [] @time)
              :sleep-ms (fn [ms] (swap! time + ms))}]
    (is (= {"timeout" true}
           (json/read-str (:text (tool/handle-ss port {"command" "wait" "consumer" "x"
                                                       "timeout_ms" 2500})))))
    (is (= (- 2500 wait-params/transport-margin-ms) @time)
        (str "a string-keyed timeout_ms is read, not ignored for the 30 s default, "
             "and the wait ends transport-margin-ms before the host's read deadline"))
    (is (= "x" (:consumer @seen)) "a string-keyed consumer names the cursor"))
  (let [time (atom 0)
        port {:drain!   (fn [_] {:senses [] :cursor 0})
              :now-ms   (fn [] @time)
              :sleep-ms (fn [ms] (swap! time + ms))}]
    (tool/handle-ss port {"command" "ss wait" "consumer" "x" "timeout_s" 1})
    (is (= 1000 @time) "a string-keyed timeout_s is read")))

(deftest wire-params-reads-string-keys-and-keeps-keywords
  (is (= {"timeout_ms" 5000 :timeout_ms 5000} (tool/wire-params {"timeout_ms" 5000})))
  (is (= 7 (:limit (tool/wire-params {"limit" 9 :limit 7})))
      "a keyword key wins over the same name given as a string")
  (is (= {:parent "p"} (tool/wire-params {:parent "p"})) "keyword params pass through unchanged")
  (is (= {} (tool/wire-params {}))))

(deftest wait-bound-stays-under-the-harness-background-limit
  (let [time (atom 0)
        port {:drain! (fn [_] {:senses [] :cursor 0})}
        clock {:now-ms (fn [] @time) :sleep-ms (fn [ms] (swap! time + ms))}]
    (doseq [params [{:consumer "x" :timeout_ms 110000}
                    {:consumer "x" :timeout_ms 119999}
                    {:consumer "x" :timeout_s 101}]]
      (let [r (tool/handle-wait port clock params)]
        (is (:isError r) (pr-str params))
        (is (clojure.string/includes? (get (json/read-str (:text r)) "error") "100 seconds"))))
    (is (zero? @time) "a refused wait does not sleep")
    (is (= {"timeout" true}
           (json/read-str (:text (tool/handle-wait port clock {:consumer "x" :timeout_ms 100000})))))
    (is (= 99000 @time)
        "timeout_ms 100000 is accepted and waits 1 s less, ending before the host's read deadline")))
