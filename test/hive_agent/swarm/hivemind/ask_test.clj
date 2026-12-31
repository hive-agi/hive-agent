(ns hive-agent.swarm.hivemind.ask-test
  "An ask is not only yes/no: it can carry context and expect a typed
   answer, and the answer reaches every agent the ask copied.

   No host: the ports (pending-asks atom, broadcast, shout, spawner lookup)
   are stubs."
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.hivemind.ask :as ask]))

;; =============================================================================
;; Pure
;; =============================================================================

(deftest answer-kind-is-explicit-or-read-off-the-options
  (is (= :text (ask/answer-kind nil nil)))
  (is (= :text (ask/answer-kind "" [])))
  (is (= :choice (ask/answer-kind nil ["a" "b"])))
  (is (= :confirm (ask/answer-kind "confirm" nil)))
  (is (= :text (ask/answer-kind :text ["a"])) "an explicit kind wins over options")
  (is (= :choice (ask/answer-kind "bogus" ["a"])) "an unknown kind falls back"))

(deftest options-follow-the-kind
  (is (= ["yes" "no"] (ask/ask-options :confirm nil)))
  (is (= ["approve" "deny"] (ask/ask-options :confirm ["approve" "deny"])))
  (is (nil? (ask/ask-options :text ["ignored"])))
  (is (= ["a"] (ask/ask-options :choice ["a"])))
  (is (nil? (ask/ask-options :choice []))))

(deftest entry-carries-context-kind-and-cc
  (let [e (ask/pending-ask-entry {:agent-id "ling-1" :question "which db?" :asked-at 1
                                  :context "postgres is slow on X" :expects :text
                                  :cc ["ling-2" "ling-2" "ling-3"]})]
    (is (= "postgres is slow on X" (:context e)))
    (is (= :text (:expects e)))
    (is (= ["ling-2" "ling-3"] (:cc e)) "cc is de-duplicated"))
  (testing "absent context and cc are omitted, not nil"
    (let [e (ask/pending-ask-entry {:agent-id "ling-1" :question "q?" :asked-at 1
                                    :context "  " :cc []})]
      (is (not (contains? e :context)))
      (is (not (contains? e :cc))))))

(deftest ask-event-tells-surfaces-what-input-to-show
  (let [ev (ask/ask-event "ask-1" {:agent-id "ling-1" :question "q?" :options nil
                                   :asked-at 5 :context "ctx" :expects :text
                                   :response-chan ::never-on-the-wire})]
    (is (= :hivemind-ask (:type ev)))
    (is (= :text (:expects ev)))
    (is (= "ctx" (:context ev)))
    (is (= 5 (:timestamp ev)))
    (is (not (contains? ev :response-chan)))))

(deftest the-spawner-and-cc-are-told-never-the-asker
  (is (= ["ling-2"] (ask/answer-recipients {:agent-id "ling-1" :cc ["ling-1" "ling-2"]})))
  (is (= ["coord" "ling-2"]
         (ask/answer-recipients {:agent-id "ling-1" :parent-id "coord" :cc ["ling-2" "coord"]})))
  (testing "nor the one who answered, however its id is spelled"
    (let [entry {:agent-id "ling-1" :parent-id "coordinator:ab12cd34" :cc ["ling-2"]}]
      (is (= ["ling-2"] (ask/answer-recipients entry "coordinator:ab12cd34")))
      (is (= ["ling-2"] (ask/answer-recipients entry "coordinator:ab12cd34-hive")))
      (is (= ["coordinator:ab12cd34" "ling-2"] (ask/answer-recipients entry "human"))))))

(deftest the-answer-quotes-the-headline-of-a-long-ask
  (let [told #(select-keys (ask/answer-shout "a1" % "grant 5" "lead" "coord") [:message :question])]
    (is (= {:message "kid asked \"5 more turns: two left\". lead answered: grant 5"
            :question "5 more turns: two left"}
           (told {:agent-id "kid" :question "a page of grammar" :headline "5 more turns: two left"})))
    (is (= {:message "kid asked \"which db?\". lead answered: grant 5" :question "which db?"}
           (told {:agent-id "kid" :question "which db?"})))))

;; =============================================================================
;; ask! / respond-ask! round trips
;; =============================================================================

(defn- ports []
  (let [asks (atom {})
        events (atom [])
        shouts (atom [])]
    {:asks asks
     :events events
     :shouts shouts
     :broadcast! (fn [ev] (swap! events conj ev))
     :shout! (fn [aid et data] (swap! shouts conj [aid et data]) true)
     :parent-of (fn [_] "coord")}))

(defn- await-pending
  "The ask-id of the first pending ask, once ask! has registered it."
  [asks]
  (loop [n 0]
    (or (ffirst @asks)
        (when (< n 200) (Thread/sleep 5) (recur (inc n))))))

(deftest a-typed-answer-reaches-the-asker-and-every-cc
  (let [p (ports)
        result (future (ask/ask! p "ling-1" "Which schema should the migration target?" nil
                                 :context "v1 has 3 consumers, v2 has none yet"
                                 :cc ["ling-2" "ling-3"]
                                 :timeout-ms 5000))
        ask-id (await-pending (:asks p))]
    (testing "the announcement asks for text and carries the context"
      (let [ev (first @(:events p))]
        (is (= :text (:expects ev)))
        (is (= "v1 has 3 consumers, v2 has none yet" (:context ev)))
        (is (= "coord" (:parent-id ev)))))
    (is (true? (ask/respond-ask! p ask-id "v2, and keep a v1 view for a release")))
    (let [r (deref result 2000 ::hung)]
      (is (= "v2, and keep a v1 view for a release" (:answer r)))
      (is (= (:answer r) (:decision r)) ":decision stays for existing callers")
      (is (= "human" (:by r))))
    (testing "the spawner and each cc agent are shouted the answer, addressed to them"
      (is (= #{"coord" "ling-2" "ling-3"} (set (map (comp :to #(nth % 2)) @(:shouts p)))))
      (is (every? (fn [[aid et data]]
                    (and (= "ling-1" aid) (= :progress et)
                         (= "v2, and keep a v1 view for a release" (:answer data))))
                  @(:shouts p))))
    (is (empty? @(:asks p)))))

(deftest the-first-answer-wins-and-a-second-does-not-block
  (let [p (ports)
        result (future (ask/ask! p "ling-1" "go?" ["yes" "no"] :timeout-ms 5000))
        ask-id (await-pending (:asks p))]
    (is (true? (ask/respond-ask! p ask-id "yes")))
    (is (false? (deref (future (ask/respond-ask! p ask-id "no")) 1000 ::blocked)))
    (is (= "yes" (:answer (deref result 2000 ::hung))))))

(deftest timeout-shouts-blocked-and-drops-the-entry
  (let [p (ports)
        r (ask/ask! p "ling-1" "deploy?" nil :expects :confirm :timeout-ms 20 :project-id "proj")]
    (is (:timeout r))
    (is (= [:blocked] (map second @(:shouts p))))
    (is (= :ask-timeout (:reason (nth (first @(:shouts p)) 2))))
    (is (= ["yes" "no"] (:options (first @(:events p)))) "a bare :confirm offers yes/no")
    (is (empty? @(:asks p)))))

(deftest unknown-ask-is-refused
  (is (false? (ask/respond-ask! (ports) "nope" "x"))))

(deftest a-surface-that-throws-does-not-break-the-ask
  (let [p (assoc (ports) :broadcast! (fn [_] (throw (Exception. "no channel"))))
        result (future (ask/ask! p "ling-1" "q?" nil :timeout-ms 5000))
        ask-id (await-pending (:asks p))]
    (ask/respond-ask! p ask-id "fine")
    (is (= "fine" (:answer (deref result 2000 ::hung))))
    (async/close! (async/chan))))
