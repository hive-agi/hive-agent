(ns hive-agent.loop.turn.tool-step-compress-test
  "Arrival compression at the tool boundary: results are matched to their calls,
   compressed before they enter history, and left alone when no parameters are
   given."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.init :as init]
            [hive-agent.loop.turn.tool-step :as step]
            [hive-agent.loop.io]
            [hive-agent.compress.dictionary :as dictionary]))

(defn- log [n] (str/join "\n" (map #(str "compiling src/app/mod" % ".clj") (range n))))

(def calls
  [{:id "c1" :type "function" :function {:name "bash" :arguments (json/write-str {"command" "make src/app/mod150.clj"})}}
   {:id "c2" :type "function" :function {:name "read_file" :arguments (json/write-str {"path" "src/app/core.clj"})}}])

(def results
  [{:role "tool" :tool_call_id "c1" :content (log 300)}
   {:role "tool" :tool_call_id "c2" :content (log 300)}])

(deftest results-are-compressed-by-their-own-tool-kind
  (let [{:keys [results before after]} (step/compress-results {} calls results)
        [bash read] results]
    (is (< after before))
    (is (< (count (:content bash)) (count (log 300))) "a bash log is elided")
    (is (= (log 300) (:content read)) "a file read passes through untouched")
    (is (= ["c1" "c2"] (map :tool_call_id results)) "pairing ids survive")))

(deftest dictionary-arm-is-selected-through-tool-output-params
  (let [repeated (str/join "\n" (repeat 180 "a long repeated result line that should compress"))
        selected (step/compress-results {:strategy :dictionary :min-tokens 1}
                                        [(first calls)]
                                        [{:role "tool" :tool_call_id "c1" :content repeated}])
        encoded (-> selected :results first :content)]
    (is (< (:after selected) (:before selected)))
    (is (= repeated (dictionary/decode encoded)))))

(deftest the-call-arguments-reach-query-aware-elision
  (let [plain (-> (step/compress-results {} calls results) :results first :content)
        aware (-> (step/compress-results {:query-aware? true :query-lines 5} calls results) :results first :content)]
    (is (not (str/includes? plain "mod150.clj")))
    (is (str/includes? aware "mod150.clj"))))

(deftest a-result-with-no-matching-call-is-still-compressed-without-terms
  (let [{:keys [results]} (step/compress-results {} [] [(first results)])]
    (is (< (count (:content (first results))) (count (log 300))))))

(deftest tool-output-parameters-travel-in-compress-opts-and-only-as-a-map
  (with-redefs [init/resolve-base-config         (constantly {:kg-compress false :context-strategy "raw"})
                init/resolve-llm-router          (constantly nil)
                init/resolve-transcript-store    (constantly nil)
                init/register-transcript-store!  (fn [_ store] store)
                init/create-kg-store             (constantly nil)
                init/seed-kg!                    (constantly nil)
                hive-agent.loop.io/ensure-kg-dir! (fn [id] (str "/nonexistent/" id))]
    (testing "a map is carried"
      (is (= {:min-tokens 600}
             (-> (init/init-loop-context {:task "t" :agent-id "a" :tools [] :tool-output {:min-tokens 600}})
                 :compress-opts :tool-output))))
    (testing "anything else leaves compression off"
      (is (nil? (-> (init/init-loop-context {:task "t" :agent-id "b" :tools [] :tool-output true})
                    :compress-opts :tool-output))))))
