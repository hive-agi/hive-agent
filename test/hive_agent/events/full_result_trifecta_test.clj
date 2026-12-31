(ns hive-agent.events.full-result-trifecta-test
  "Trifecta for collect evidence: the 500-char cap is a PREVIEW of the wire
   result only. `builders/result-evidence` keeps the whole text, and the
   completion handler records it in the task journal that collect reads."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.events.builders :as b]
            [hive-agent.events.handlers :as h]))

(def ^:private completed-handler @#'h/handle-headless-spawn-completed)
(def ^:private dispatch-handler  @#'h/handle-headless-dispatch-completed)

(deftrifecta result-evidence
  hive-agent.events.builders/result-evidence
  {:golden-path "test/golden/full-result-evidence.edn"
   :cases       {:nil        nil
                 :short      {:result "ok"}
                 :at-cap     {:result (apply str (repeat 500 "a"))}
                 :over-cap   {:result (apply str (repeat 501 "b"))}
                 :bare-str   "plain"}
   :gen         (gen/one-of [(gen/return nil)
                             (gen/fmap (fn [s] {:result s}) gen/string-alphanumeric)])
   :pred        (fn [v] (or (nil? v)
                            (and (string? (:full-result v))
                                 (= (count (:full-result v)) (:result-chars v))
                                 (= (> (:result-chars v) 500) (:preview-truncated? v)))))
   :num-tests   200
   :mutations   [["truncates full"  (fn [r] (some-> (b/result-evidence r)
                                                    (update :full-result #(subs % 0 (min 10 (count %))))))]
                 ["never flags"     (fn [r] (some-> (b/result-evidence r) (assoc :preview-truncated? false)))]]})

(defn- journal-event [handler builder result]
  (get-in (handler {} (builder {:agent-id "l" :task-id "t-1" :run-id "w-1" :result result}))
          [:journal/record-task-result :event]))

(deftest collect-journal-keeps-the-full-result
  (let [big (apply str (repeat 1200 "x"))]
    (doseq [[handler builder] [[completed-handler b/headless-spawn-completed]
                               [dispatch-handler  b/headless-dispatch-completed]]]
      (let [ev (journal-event handler builder {:result big :turns 2})]
        (is (= big (:result ev)) "journal holds the whole text, not the preview")
        (is (true? (:preview-truncated? ev)))
        (is (= 1200 (:result-chars ev)))
        (is (= "w-1" (:run-id ev)))))))

(deftest nats-result-stays-a-preview
  (let [big (apply str (repeat 1200 "x"))
        fx  (completed-handler {} (b/headless-spawn-completed
                                   {:agent-id "l" :task-id "t-1" :result {:result big}}))]
    (is (= 500 (count (get-in fx [:nats/publish-agent-event :result :result]))))
    (is (true? (get-in fx [:nats/publish-agent-event :result :preview-truncated?])))))

(deftest short-results-are-not-flagged
  (let [ev (journal-event completed-handler b/headless-spawn-completed {:result "ok"})]
    (is (= "ok" (:result ev)))
    (is (not (contains? ev :preview-truncated?)))))

(defspec journal-result-is-never-shorter-than-the-preview 100
  (prop/for-all [s gen/string-alphanumeric]
    (let [ev (journal-event completed-handler b/headless-spawn-completed {:result s})]
      (= s (:result ev)))))
