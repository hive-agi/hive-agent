(ns hive-agent.sixth-sense.core-test
  "Pure core of sixth-sense: classification, receptor admission, the class
   registry's OCP property, and the wire projection."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.data.json :as json]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.schema :as schema]))

(defn- shout [et & {:as kv}]
  (merge {:agent-id "ling-1" :event-type et :message "hello"
          :project-id "hive" :parent-id "coord" :timestamp 1000 :shout-id "s1"}
         kv))

(deftest builtin-classes-are-perceived
  (doseq [[et cls] [[:blocked :sense/blocked]
                    [:completed :sense/completed]
                    [:error :sense/error]
                    [:conversation/ask :sense/ask]
                    ["conversation/ask" :sense/ask]
                    ["completed" :sense/completed]]]
    (testing (str et)
      (let [s (core/perceive (shout et) {})]
        (is (= cls (:sense/class s)))
        (is (schema/valid-sense? s))))))

(deftest progress-chatter-is-not-a-sense
  (doseq [et [:progress :started :wrap_notify :conversation/tell nil "progress"]]
    (is (nil? (core/perceive (shout et) {})) (str et))))

(deftest context-death-wins-over-error
  (is (= :sense/context-death
         (:sense/class (core/perceive (shout :error :message "prompt is too long: 210000 tokens") {}))))
  (is (= :sense/context-death
         (:sense/class (core/perceive (shout :error :data {:error/type :context-overflow}) {}))))
  (is (= :sense/error (:sense/class (core/perceive (shout :error :message "boom") {})))))

(deftest sense-projection
  (let [s (core/perceive (shout :blocked) {})]
    (is (= {:sense/id "s1" :sense/class :sense/blocked :sense/agent "ling-1"
            :sense/project "hive" :sense/parent "coord" :sense/text "hello" :sense/at 1000}
           s)))
  (testing "an ask is identified by its ask id, so replying to it answers the ask"
    (is (= "a-9" (:sense/id (core/perceive (shout :ask :ask-id "a-9") {})))))
  (testing "missing timestamp falls back to the injected clock"
    (is (= 42 (:sense/at (core/perceive classes/default-registry {} (dissoc (shout :blocked) :timestamp) 42)))))
  (testing "a shout with no speaker is not a sense"
    (is (nil? (core/perceive (dissoc (shout :blocked) :agent-id) {})))))

(deftest receptor-admission
  (let [s (core/perceive (shout :blocked) {})]
    (is (core/admits? {} s))
    (is (core/admits? {:receptor/parent "coord"} s))
    (is (not (core/admits? {:receptor/parent "other"} s)))
    (is (core/admits? {:receptor/projects #{"hive" "x"}} s))
    (is (not (core/admits? {:receptor/projects #{"x"}} s)))
    (is (core/admits? {:receptor/classes #{:sense/blocked}} s))
    (is (not (core/admits? {:receptor/classes #{:sense/ask}} s)))
    (is (nil? (core/perceive (shout :blocked) {:receptor/classes #{:sense/ask}})))))

(deftest registry-is-open-for-extension
  (testing "a new sense class is ONE registration; perceive follows without an edit"
    (let [reg (classes/with-class classes/default-registry
                {:sense/class :sense/claim-conflict
                 :perceives? #(= :claim-conflict (classes/event-type %))})]
      (is (= :sense/claim-conflict
             (:sense/class (core/perceive reg {} (shout :claim-conflict)))))
      (is (nil? (core/perceive (shout :claim-conflict) {})) "default registry untouched")))
  (testing "process-wide registration"
    (try
      (classes/register-class! {:sense/class :sense/wave-done
                                :perceives? #(= :wave-done (classes/event-type %))})
      (is (= :sense/wave-done
             (:sense/class (core/perceive (classes/registry) {} (shout :wave-done)))))
      (finally (classes/reset-registry!)))
    (is (nil? (core/perceive (classes/registry) {} (shout :wave-done)))))
  (testing "priority decides between overlapping classes"
    (let [reg (classes/with-class classes/default-registry
                {:sense/class :sense/urgent :priority 99
                 :perceives? #(= "URGENT" (:message %))})]
      (is (= :sense/urgent (:sense/class (core/perceive reg {} (shout :blocked :message "URGENT")))))))
  (testing "an invalid registration fails loudly"
    (is (thrown? clojure.lang.ExceptionInfo
                 (classes/with-class {} {:sense/class :not-sense/x :perceives? any?})))))

(deftest receptor-coercion
  (is (nil? (core/->receptor nil)))
  (is (= {} (core/->receptor {})))
  (is (= {:receptor/parent "c" :receptor/projects #{"p"} :receptor/classes #{:sense/ask :sense/blocked}}
         (core/->receptor {:parent "c" :projects ["p"] :classes ["ask" :sense/blocked]})))
  (is (schema/valid-receptor? (core/->receptor {"parent" "c" "classes" ["context-death"]}))))

(deftest wire-contract
  (let [w (core/sense->wire (core/perceive (shout :blocked) {}))]
    (is (= #{"id" "class" "agent" "project" "parent" "text" "at"} (set (keys w))))
    (is (= "blocked" (get w "class")))
    (is (= {"id" "s1" "class" "blocked" "agent" "ling-1" "project" "hive"
            "parent" "coord" "text" "hello" "at" 1000}
           (json/read-str (json/write-str w))))))
