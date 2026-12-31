(ns hive-agent.swarm.hivemind.ask-popup-test
  "A pending ask also pops up natively through the :prompt! port, and what the
   human types there answers the asking agent and is shouted to its spawner.

   No host: the ports are stubs; :prompt! stands in for hive-notify's
   ask-first! and records the question it was handed."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.hivemind.ask :as ask]))

;; =============================================================================
;; Pure: the popup question
;; =============================================================================

(deftest a-text-ask-pops-an-entry-with-the-context
  (let [q (ask/popup-question {:agent-id "ling-a" :question "which schema?"
                               :context "v1 has 3 consumers" :expects :text}
                              9000)]
    (is (= {:summary "ling-a asks: which schema?" :body "v1 has 3 consumers"
            :input :text :timeout-ms 9000}
           q))))

(deftest a-choice-ask-pops-one-button-per-option
  (let [q (ask/popup-question {:agent-id "ling-a" :question "go?" :options ["yes" "no"]
                               :expects :confirm}
                              9000)]
    (is (= [[:o1 "yes"] [:o2 "no"]] (:choices q)))
    (is (nil? (:input q)))
    (is (= "no" (ask/popup-answer q :o2)))
    (is (nil? (ask/popup-answer q :o9)))))

(deftest too-many-options-are-asked-as-text-and-listed
  (let [opts (mapv #(str "opt" %) (range 10))
        q    (ask/popup-question {:agent-id "a" :question "pick" :options opts :expects :choice} 1000)]
    (is (= :text (:input q)))
    (is (re-find #"Suggested: opt0 \| opt1" (:body q)))))

(deftest typed-text-is-the-answer-and-blank-is-none
  (is (= "v2" (ask/popup-answer {:input :text} "v2")))
  (is (nil? (ask/popup-answer {:input :text} "  ")))
  (is (nil? (ask/popup-answer {:input :text} nil))))

;; =============================================================================
;; The round trip through the popup port
;; =============================================================================

(defn- ports [popup-reply]
  (let [asks (atom {}) shouts (atom []) prompted (promise)]
    {:asks asks :shouts shouts :prompted prompted
     :broadcast! (fn [_])
     :shout! (fn [aid et data] (swap! shouts conj [aid et data]) true)
     :parent-of (fn [_] "coord")
     :prompt! (fn [q] (deliver prompted q) popup-reply)}))

(deftest the-popup-answer-unblocks-the-asker-and-reaches-the-spawner
  (let [p (ports {:answer "v2, keep a v1 view" :backend :dialog})
        r (ask/ask! p "ling-a" "which schema?" nil
                    :context "v1 has 3 consumers" :timeout-ms 5000)]
    (testing "the human's typed text is the asker's answer"
      (is (= "v2, keep a v1 view" (:answer r)))
      (is (= "human" (:by r))))
    (testing "the popup was asked for text, with the context"
      (let [q (deref (:prompted p) 1000 nil)]
        (is (= :text (:input q)))
        (is (= "v1 has 3 consumers" (:body q)))))
    (testing "the spawner hears the answer in its piggyback"
      (is (= [["ling-a" :progress "coord" "v2, keep a v1 view"]]
             (mapv (fn [[aid et d]] [aid et (:to d) (:answer d)]) @(:shouts p)))))
    (is (empty? @(:asks p)))))

(deftest a-closed-popup-leaves-the-ask-to-other-surfaces
  (let [p (ports {:answer nil :backend nil})
        r (future (ask/ask! p "ling-a" "which schema?" nil :timeout-ms 5000))]
    (deref (:prompted p) 1000 nil)
    (let [ask-id (loop [n 0] (or (ffirst @(:asks p)) (when (< n 200) (Thread/sleep 5) (recur (inc n)))))]
      (is (some? ask-id) "still pending after the popup closed")
      (is (true? (ask/respond-ask! p ask-id "from emacs" :by "human")))
      (is (= "from emacs" (:answer (deref r 2000 ::hung)))))))

(deftest without-a-prompt-port-nothing-pops
  (let [p (dissoc (ports {:answer "x"}) :prompt!)
        r (ask/ask! p "ling-a" "q?" nil :timeout-ms 30)]
    (is (:timeout r))
    (is (not (realized? (:prompted p))))))

(deftest interrupting-the-asker-withdraws-its-popup
  (let [entered (promise)
        withdrawn (promise)
        wait-for-answer (promise)
        p (assoc (ports nil)
                 :prompt! (fn [_]
                            (deliver entered true)
                            (try
                              @wait-for-answer
                              (finally (deliver withdrawn true)))))
        caller (future (ask/ask! p "ling-a" "q?" nil :timeout-ms 10000))]
    (try
      (is (= true (deref entered 2000 :not-started)))
      (is (= 1 (count @(:asks p))))
      (is (future-cancel caller))
      (is (= true (deref withdrawn 2000 :still-visible)))
      (is (empty? @(:asks p)))
      (finally
        (future-cancel caller)
        (deliver wait-for-answer {:answer nil})))))
