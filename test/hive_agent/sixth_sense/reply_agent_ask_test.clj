;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.sixth-sense.reply-agent-ask-test
  "`ss reply to=<agent-id>` to an agent that is parked on its own ask answers
   that ask: a nudge left the ask to time
   out after 300 s while the asker waited. One pending ask is resolved; of
   several the newest, and the answer says so; none nudges as before. The
   answer always names the ask it answered. With deliver_to_successor a
   reply that cannot reach an ended ling is forwarded to its live successor
   of the same lineage. Every port is a fake; nothing is redefined."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.mcp-tool :as mcp-tool]))

(defn- port
  "A reply port over a fake host ask table `asks` ({ask-id entry}) and
   registry `runs` ({agent run-state}), recording every effect in `calls`.
   A respond removes the ask, as the host's respond-ask! does."
  ([calls asks] (port calls asks {}))
  ([calls asks runs]
   {:pending-ask? (fn [id] (contains? @asks id))
    :agent-asks   (fn [agent] (api/agent-pending-asks @asks agent))
    :run-state    (fn [id] (get runs id))
    :successors   (fn [agent] (filterv #(api/successor-of? agent (:agent %)) (vals runs)))
    :respond!     (fn [id m]
                    (swap! calls conj [:respond id m])
                    (if (contains? @asks id)
                      (do (swap! asks dissoc id) {:ok true :routed :respond})
                      {:ok false :routed :respond}))
    :nudge!       (fn [id m] (swap! calls conj [:nudge id m]) {:ok true :routed :nudge})}))

(defn- ask [agent t] {:agent-id agent :question "which route?" :asked-at t :response-chan ::chan})

(deftest one-pending-ask-is-answered-not-nudged
  (let [calls (atom [])
        asks  (atom {"ask-1" (ask "lz-a" 100)})
        r     (api/reply! (port calls asks) {:to "lz-a" :message "use route B"})]
    (is (true? (:ok r)))
    (is (= :respond (:routed r)) "the bug: an agent id was routed as a nudge")
    (is (= "ask-1" (:ask-id r)) "the answer names the ask it resolved")
    (is (= [[:respond "ask-1" "use route B"]] @calls) "nothing is nudged")
    (is (empty? @asks) "the ask is resolved, so it never times out")
    (is (nil? (:open-asks r)))))

(deftest of-several-pending-asks-the-newest-is-answered-and-the-answer-says-so
  (let [calls (atom [])
        asks  (atom {"ask-old" (ask "lz-a" 100)
                     "ask-new" (ask "lz-a" 300)
                     "ask-mid" (ask "lz-a" 200)
                     "ask-other" (ask "lz-b" 999)})
        r     (api/reply! (port calls asks) {:to "lz-a" :message "yes"})]
    (is (= "ask-new" (:ask-id r)))
    (is (= 3 (:pending-asks r)))
    (is (= ["ask-old" "ask-mid"] (:open-asks r)))
    (is (re-find #"answered the newest, ask-new" (:note r)))
    (is (= #{"ask-old" "ask-mid" "ask-other"} (set (keys @asks))))))

(deftest no-pending-ask-nudges-as-before
  (let [calls (atom [])
        r     (api/reply! (port calls (atom {"ask-x" (ask "someone-else" 1)})) {:to "lz-a" :message "status?"})]
    (is (= :nudge (:routed r)))
    (is (contains? r :ask-id))
    (is (nil? (:ask-id r)) "no ask was answered, and the answer says so")
    (is (= [[:nudge "lz-a" "status?"]] @calls))))

(deftest an-ask-id-reply-names-its-ask
  (let [r (api/reply! (port (atom []) (atom {"ask-1" (ask "lz-a" 1)})) {:to "ask-1" :message "ok"})]
    (is (= :respond (:routed r)))
    (is (= "ask-1" (:ask-id r)))))

(deftest a-respond-that-loses-the-race-falls-back-to-the-nudge
  (let [calls (atom [])
        p     (assoc (port calls (atom {"ask-1" (ask "lz-a" 1)}))
                     :respond! (fn [id m] (swap! calls conj [:respond id m]) {:ok false :error "gone"}))
        r     (api/reply! p {:to "lz-a" :message "hi"})]
    (is (= :nudge (:routed r)))
    (is (nil? (:ask-id r)))
    (is (re-find #"nudged instead" (:note r)))
    (is (= [[:respond "ask-1" "hi"] [:nudge "lz-a" "hi"]] @calls))))

(deftest an-ended-ling-parked-on-an-ask-is-still-answered
  (testing "answering restarts nothing, so a lagging ended-run state does not refuse it"
    (let [calls (atom [])
          r     (api/reply! (port calls (atom {"ask-1" (ask "lz-a" 1)})
                                  {"lz-a" {:agent "lz-a" :spawn-mode :hive-agent :live? false}})
                            {:to "lz-a" :message "go"})]
      (is (= :respond (:routed r)))
      (is (= "ask-1" (:ask-id r))))))

(deftest reply-route-is-pure-over-agent-asks
  (is (= :respond-agent (api/reply-route #{} nil nil {"lz-a" [{:ask-id "a"}]} (constantly nil) "lz-a")))
  (is (= :nudge (api/reply-route #{} nil nil {} (constantly nil) "lz-a")))
  (is (= :respond (api/reply-route #{"a"} nil nil {"a" [{:ask-id "b"}]} (constantly nil) "a")))
  (is (= :nudge (api/reply-route #{} (constantly nil) (constantly nil) (constantly nil) "lz-a"))
      "the 5-arity keeps the old answer"))

(deftest agent-pending-asks-reads-both-ask-shapes
  (is (= ["b" "a"]
         (mapv :ask-id (api/agent-pending-asks {"a" {:agent-id "x" :timestamp 20}
                                                "b" {:agent-id "x" :asked-at 10}
                                                "c" {:agent-id "y" :asked-at 1}}
                                               "x"))))
  (is (every? #(not (contains? % :response-chan))
              (api/agent-pending-asks {"a" (ask "x" 1)} "x")))
  (is (nil? (api/agent-pending-asks {"a" (ask "x" 1)} ""))))

;; -----------------------------------------------------------------------------
;; F2: deliver_to_successor
;; -----------------------------------------------------------------------------

(deftest successor-of-knows-the-resume-suffixes
  (is (api/successor-of? "lz-a" "lz-a-w-3f2a9c1d-1"))
  (is (api/successor-of? "lz-a" "lz-a-r2"))
  (is (api/successor-of? "lz-a" "lz-a-w-3f2a9c1d-1-r2"))
  (is (not (api/successor-of? "lz-a" "lz-a")))
  (is (not (api/successor-of? "lz-a" "lz-ab-r2")))
  (is (not (api/successor-of? "lz-a" "lz-a-polish"))))

(deftest pick-successor-keeps-the-lineage
  (let [mk (fn [agent parent live?] {:agent agent :parent parent :spawn-mode :hive-agent :live? live?})]
    (is (= "lz-a-w-aa-2" (:agent (api/pick-successor "lz-a" "coord:1"
                                                     [(mk "lz-a-w-aa-1" "coord:1" false)
                                                      (mk "lz-a-w-aa-2" "coord:1" true)
                                                      (mk "lz-a-r9" "coord:2" true)]))))
    (is (nil? (api/pick-successor "lz-a" "coord:1" [(mk "lz-a-r2" "coord:2" true)]))
        "another coordinator's ling of the same name is not the successor")
    (is (nil? (api/pick-successor "lz-a" nil [(mk "lz-a-r2" nil false)])) "a dead successor is none")))

(def ended {:agent "lz-a" :spawn-mode :hive-agent :live? false :parent "coord:1"
            :registry-status :idle :run-id "run-7"})

(deftest a-reply-to-an-ended-ling-reaches-its-successor
  (let [calls (atom [])
        runs  {"lz-a" ended
               "lz-a-w-3f2a9c1d-1" {:agent "lz-a-w-3f2a9c1d-1" :spawn-mode :hive-agent
                                    :live? true :parent "coord:1"}}
        r     (api/reply! (port calls (atom {}) runs)
                          {:to "lz-a" :message "also fix X" :deliver-to-successor? true})]
    (is (true? (:ok r)))
    (is (= :successor (:routed r)))
    (is (= "lz-a-w-3f2a9c1d-1" (:successor r)))
    (is (= :reply/run-ended (get-in r [:original :error/type])))
    (is (= {:run_id "run-7"} (:resume r)) "the resume run id is still named")
    (is (= [[:nudge "lz-a-w-3f2a9c1d-1" "also fix X"]] @calls))))

(deftest a-forwarded-reply-answers-the-successors-pending-ask
  (let [calls (atom [])
        asks  (atom {"ask-9" (ask "lz-a-r2" 5)})
        runs  {"lz-a" ended
               "lz-a-r2" {:agent "lz-a-r2" :spawn-mode :hive-agent :live? true :parent "coord:1"}}
        r     (api/reply! (port calls asks runs)
                          {:to "lz-a" :message "grant 10" :deliver-to-successor? true})]
    (is (= :successor (:routed r)))
    (is (= :respond (:forwarded-route r)))
    (is (= "ask-9" (:ask-id r)))
    (is (= [[:respond "ask-9" "grant 10"]] @calls))))

(deftest an-expired-ask-of-an-ended-ling-is-forwarded
  (let [calls (atom [])
        exp   {:ask-id "ask-x" :agent-id "lz-a" :parent-id "coord:1" :expired-at 9}
        runs  {"lz-a" ended
               "lz-a-r2" {:agent "lz-a-r2" :spawn-mode :hive-agent :live? true :parent "coord:1"}}
        p     (assoc (port calls (atom {}) runs) :expired-ask {"ask-x" exp})
        r     (api/reply! p {:to "ask-x" :message "route B" :deliver-to-successor? true})]
    (is (= :successor (:routed r)))
    (is (= "lz-a-r2" (:successor r)))
    (is (= :reply/ask-expired (get-in r [:original :error/type])))
    (is (= [[:nudge "lz-a-r2" "route B"]] @calls))))

(deftest without-the-option-or-a-successor-nothing-is-forwarded
  (let [runs {"lz-a" ended
              "lz-a-r2" {:agent "lz-a-r2" :spawn-mode :hive-agent :live? true :parent "coord:1"}}]
    (testing "the option is off by default"
      (let [calls (atom [])
            r     (api/reply! (port calls (atom {}) runs) {:to "lz-a" :message "x"})]
        (is (= :reply/run-ended (:error/type r)))
        (is (= [] @calls))))
    (testing "no successor: the refusal stands and says so"
      (let [calls (atom [])
            r     (api/reply! (port calls (atom {}) {"lz-a" ended})
                              {:to "lz-a" :message "x" :deliver-to-successor? true})]
        (is (false? (:ok r)))
        (is (= :reply/run-ended (:error/type r)))
        (is (contains? r :successor))
        (is (re-find #"no live successor" (:note r)))
        (is (= [] @calls))))
    (testing "a delivered reply is never forwarded"
      (let [calls (atom [])
            r     (api/reply! (port calls (atom {}) {"lz-b" {:agent "lz-b" :live? true}})
                              {:to "lz-b" :message "x" :deliver-to-successor? true})]
        (is (= :nudge (:routed r)))
        (is (= [[:nudge "lz-b" "x"]] @calls))))))

(deftest the-wire-option-is-read
  (is (= {:to "a" :message "m" :deliver-to-successor? true}
         (mcp-tool/reply-opts {:to "a" :message "m" :deliver_to_successor true})))
  (is (= {:to "a" :message "m" :deliver-to-successor? true}
         (mcp-tool/reply-opts {:to "a" :message "m" :deliver_to_successor "true"})))
  (is (= {:to "a" :message "m"} (mcp-tool/reply-opts {:to "a" :message "m" :deliver_to_successor "false"})))
  (is (some #{"deliver_to_successor"} (:params (first (filter #(= "reply" (:verb %)) mcp-tool/verbs))))))
