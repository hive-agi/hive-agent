(ns hive-agent.compress.arrival-test
  "Arrival compression as an opt-in gene of the bb loop: off by default,
   applied to the newest batch only, before the piggyback, with the originals
   kept for the transcript."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-agent.compress.arrival :as arrival]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.repeat-break :as rb]
            [hive-agent.loop.spawn :as spawn]
            [hive-agent.tools.bridge :as bridge]))

(defn- log [n] (str/join "\n" (map #(str "compiling src/app/mod" % ".clj") (range n))))

(def call {:id "c1" :type "function"
           :function {:name "bash" :arguments (json/write-str {"command" "make"})}})

(def result {:role "tool" :tool_call_id "c1" :content (log 300)})

(deftest the-gene-is-off-unless-tool-output-is-a-map
  (is (nil? (arrival/compressor {})) "absent: off")
  (is (nil? (arrival/compressor {:tool-output true})) "a non-map: off")
  (is (nil? (arrival/compressor {:tool-output nil})))
  (is (fn? (arrival/compressor {:tool-output {}})) "{} is the starting levels"))

(deftest a-compressor-shortens-the-batch-and-keeps-each-original
  (let [arrive (arrival/compressor {:tool-output {} :agent-id "arrival-t1"})
        [out]  (arrive [call] [result])]
    (is (< (count (:content out)) (count (:content result))))
    (is (= (:content result) (:content (arrival/original out))) "original rides on metadata")
    (is (= "c1" (:tool_call_id out)))))

(deftest a-result-it-leaves-alone-has-no-original
  (let [arrive (arrival/compressor {:tool-output {} :agent-id "arrival-t2"})
        small  {:role "tool" :tool_call_id "c1" :content "ok"}
        [out]  (arrive [call] [small])]
    (is (= small out))
    (is (nil? (meta out)))))

(deftest a-failing-compression-hands-the-batch-back
  (with-redefs [arrival/compress-results (fn [& _] (throw (ex-info "boom" {})))]
    (let [arrive (arrival/compressor {:tool-output {}})]
      (is (= [result] (arrive [call] [result]))))))

(deftest appended-text-reaches-content-and-original
  (let [r (-> {:role "tool" :tool_call_id "c1" :content "short"}
              (vary-meta assoc ::arrival/original "long original"))
        a (arrival/append-content r "\n[msg]")]
    (is (= "short\n[msg]" (:content a)))
    (is (= "long original\n[msg]" (:content (arrival/original a))))))

(deftest the-bridge-compresses-before-the-piggyback
  (let [piggy "\n---\nCOORDINATOR: stop now"
        ctx   (-> (bridge/make-context {:agent-id   "arrival-t3"
                                        :arrival-fn (arrival/compressor {:tool-output {} :agent-id "arrival-t3"})})
                  (assoc :drain-fn (fn [_ _] piggy)))]
    (with-redefs [bridge/execute-tool-call (fn [& _] result)]
      (let [[out] (bridge/execute-tool-calls ctx [call])]
        (is (str/ends-with? (:content out) piggy) "the message to the ling survives whole")
        (is (< (count (:content out)) (+ (count (:content result)) (count piggy))))
        (is (= (str (:content result) piggy) (:content (arrival/original out))))))))

(deftest without-the-gene-the-bridge-batch-is-untouched
  (let [ctx (assoc (bridge/make-context {:agent-id "arrival-t4"}) :drain-fn (constantly nil))]
    (with-redefs [bridge/execute-tool-call (fn [& _] result)]
      (is (= [result] (bridge/execute-tool-calls ctx [call]))))))

(deftest only-the-newest-batch-is-compressed-so-the-prefix-is-stable
  (let [requests (atom [])
        provider (reify proto/ILLMProvider
                   (chat-completion [_ params]
                     (swap! requests conj (:messages params))
                     (if (< (count @requests) 3)
                       {:tool_calls [(assoc call :id (str "c" (count @requests)))]}
                       {:content "done"}))
                   (chat-completion-stream [_ _] nil))
        arrive   (arrival/compressor {:tool-output {} :agent-id "arrival-t5"})
        executor (fn [calls]
                   (arrive calls (mapv #(assoc result :tool_call_id (:id %)) calls)))
        llm-fn   (bb-provider/provider->llm-fn provider {:model "m"} executor
                                               {:llm-deadline-ms 0})]
    (dotimes [t 3] (llm-fn nil {:task "t" :turn t}))
    (let [[_ second-req third-req] @requests]
      (is (= 3 (count @requests)))
      (is (= second-req (subvec third-req 0 (count second-req)))
          "turn 3's request starts with turn 2's, unchanged")
      (is (= 2 (count (filter #(= "tool" (:role %)) third-req))))
      (is (every? #(< (count (:content %)) (count (:content result)))
                  (filter #(= "tool" (:role %)) third-req))))))

(deftest spawn-config-carries-the-gene-only-as-a-map
  (is (= {:min-tokens 600}
         (:tool-output (spawn/build-spawn-config {:id "a"} {:task "t" :tool-output {:min-tokens 600}} nil))))
  (is (= {} (:tool-output (spawn/build-spawn-config {:id "a" :tool-output {}} {:task "t"} nil)))
      "the member ctx's gene")
  (is (not (contains? (spawn/build-spawn-config {:id "a"} {:task "t"} nil) :tool-output))
      "default: off")
  (is (not (contains? (spawn/build-spawn-config {:id "a"} {:task "t" :tool-output true} nil) :tool-output))))

(deftest the-transcript-reads-the-originals
  (let [compressed ((arrival/compressor {:tool-output {}}) [call] [result])
        response   (rb/with-tool-results {:tool_calls [call]} compressed)]
    (is (= [result] (mapv arrival/original (rb/tool-results response))))))
