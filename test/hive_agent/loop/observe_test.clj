;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.loop.observe-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-agent.loop.observe :as observe]
            [hive-agent.loop.observe.edn-sink :as sink]
            [hive-agent.loop.bb-provider :as provider]
            [hive-agent.loop.bb-ling :as ling]
            [hive-agent.llm.protocol :as proto]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ctx {:agent-id "assay-one" :run-id "r1" :turn 2 :attempt 1
          :provider :anthropic :model-requested "requested" :latency-ms 12})
(def usage {:prompt_tokens 15 :completion_tokens 4
            :cache_creation_input_tokens 3 :cache_read_input_tokens 5
            :completion_tokens_details {:reasoning_tokens 2}})

(defn call-case [n]
  (observe/call-record ctx {:model "served" :usage (assoc usage :prompt_tokens n)}))
(defn- missing-usage [n]
  (assoc (call-case n) :usage {:input 0 :output 0 :cache-read 0 :cache-write 0 :reasoning 0}))
(deftrifecta call-record
  hive-agent.loop.observe-test/call-case
  {:golden-path "test/golden/loop/observe-call.edn"
   :cases {"cached" 15 "zero" 0 "large" 1000}
   :gen (gen/elements [0 15 1000]) :pred #(and (map? (:usage %)) (not (:error? %)))
   :num-tests 20 :mutations [["missing-usage" missing-usage]]})

(def call {:id "c1" :function {:name "bash"
                                :arguments "{\"command\":\"echo ok\",\"api_key\":\"SECRET\"}"}})
(defn tool-case [n]
  (observe/tool-result-record (select-keys ctx [:agent-id :run-id :turn]) call
                              {:tool_call_id "c1" :content (apply str (repeat n "x"))}))
(defn- clipped-tool [n]
  (assoc (tool-case n) :chars 0))
(deftrifecta tool-result-record
  hive-agent.loop.observe-test/tool-case
  {:golden-path "test/golden/loop/observe-tool.edn"
   :cases {"small" 2 "long" 10001}
   :gen (gen/elements [2 10001]) :pred #(and (not (str/includes? (:args-redacted %) "SECRET"))
                                       (= (:chars %) (count (:text %))))
   :num-tests 10 :mutations [["clipped-tool" clipped-tool]]})

(defn line-case [kind]
  (sink/render-line kind {:agent-id "assay-one" :usage {:input 12}}))
(defn- no-kind [kind]
  (sink/render-line :wrong {:agent-id "assay-one" :usage {:input 12}}))
(deftrifecta render-line
  hive-agent.loop.observe-test/line-case
  {:golden-path "test/golden/loop/observe-line.edn"
   :cases {"call" :llm-call "tool" :tool-result}
   :gen (gen/elements [:llm-call :tool-result])
   :pred #(and (str/ends-with? % "\n") (map? (edn/read-string %)))
   :num-tests 10 :mutations [["no-kind" no-kind]]})

(deftest sink-appends-selected-agents
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory "call-observe" (make-array java.nio.file.attribute.FileAttribute 0)))
        o (sink/edn-sink {:dir dir :agent-pred #(str/starts-with? % "assay-")})]
    (observe/on-llm-call o {:agent-id "assay-one" :turn 1})
    (observe/on-tool-result o {:agent-id "assay-one" :text "full"})
    (observe/on-llm-call o {:agent-id "other"})
    (let [lines (str/split-lines (slurp (java.io.File. dir "assay-one.edn")))]
      (is (= [:llm-call :tool-result] (mapv (comp :kind edn/read-string) lines)))
      (is (= "full" (:text (edn/read-string (second lines))))))
    (is (not (.exists (java.io.File. dir "other.edn"))))))

(deftest scripted-real-kernel-observes-provider-calls-and-complete-tool-text
  (let [seen (atom [])
        text (apply str (repeat 11000 "z"))
        script (atom [{:model "served" :usage usage
                       :tool_calls [{:id "c1" :function {:name "bash" :arguments "{\"command\":\"echo hi\"}"}}]}
                      {:model "served" :usage usage :content "done"}])
        llm (provider/provider->llm-fn
             (reify proto/ILLMProvider
               (chat-completion [_ _] (let [response (first @script)]
                                        (swap! script subvec 1) response))
               (chat-completion-stream [_ _] nil))
             {:model "requested" :provider :test}
             (fn [_] [{:role "tool" :tool_call_id "c1" :content text}])
             {:agent-id "assay-one" :run-id "r1"})
        observer (reify observe/ICallObserver
                   (on-llm-call [_ r] (swap! seen conj [:llm (:attempt r) (:turn r)]))
                   (on-tool-result [_ r] (swap! seen conj [:tool (:chars r) (:text r)])))
        throwing (reify observe/ICallObserver
                   (on-llm-call [_ _] (throw (ex-info "broken" {})))
                   (on-tool-result [_ _] (throw (ex-info "broken" {}))))]
    (observe/register! ::record observer)
    (observe/register! ::throws throwing)
    (try
      (let [outcome (ling/run-bb-ling {:task "go" :llm-fn llm})]
        (is (= :outcome/completed (:adt/variant outcome)))
        (is (= 2 (:turns outcome)))
        (is (= [[:llm 1 1] [:tool 11000 text] [:llm 1 2]] @seen)))
      (finally
        (observe/unregister! ::record)
        (observe/unregister! ::throws)))))

(deftest retries-publish-every-attempt
  (let [seen (atom [])
        calls (atom 0)
        p (reify proto/ILLMProvider
            (chat-completion [_ _]
              (if (= 1 (swap! calls inc))
                (throw (ex-info "overloaded" {:status 503}))
                {:model "served" :content "ok" :usage usage}))
            (chat-completion-stream [_ _] nil))
        watcher (reify observe/ICallObserver
                  (on-llm-call [_ record] (swap! seen conj record))
                  (on-tool-result [_ _] nil))]
    (observe/register! ::retry watcher)
    (try
      (let [r (provider/chat-with-retry!
               p {:model "requested" :provider :test :turn 4}
               {:agent-id "assay-retry" :run-id "r2" :max-retries 1
                :sleep-fn (fn [_] nil)})]
        (is (= "ok" (get-in r [:ok :content])))
        (is (= [1 2] (mapv :attempt @seen)))
        (is (= [true false] (mapv :error? @seen)))
        (is (= [4 4] (mapv :turn @seen))))
      (finally (observe/unregister! ::retry)))))

(deftest observer-registry-and-error-isolation
  (let [seen (atom [])
        o (reify observe/ICallObserver
            (on-llm-call [_ r] (swap! seen conj (:turn r)))
            (on-tool-result [_ r] (swap! seen conj (:chars r))))]
    (is (identical? o (observe/register! ::registry o)))
    (is (some #(identical? o %) (observe/observers)))
    (is (nil? (observe/notify-llm-call! {:agent-id "a" :turn 7})))
    (is (nil? (observe/notify-tool-result! {:agent-id "a" :chars 11})))
    (is (= [7 11] @seen))
    (is (nil? (observe/unregister! ::registry)))
    (is (not-any? #(identical? o %) (observe/observers)))))

(defn registry-case [n]
  (let [o (reify observe/ICallObserver
            (on-llm-call [_ _] nil)
            (on-tool-result [_ _] nil))
        id [:registry-case n]
        installed (observe/register! id o)
        present (boolean (some #(identical? o %) (observe/observers)))]
    (observe/unregister! id)
    {:installed? (identical? o installed)
     :present? present
     :removed? (not-any? #(identical? o %) (observe/observers))}))
(defn- registry-absent [_] {:installed? false :present? false :removed? true})
(deftrifecta registry-port
  hive-agent.loop.observe-test/registry-case
  {:golden-path "test/golden/loop/observe-registry.edn"
   :cases {"one" 1 "two" 2}
   :gen (gen/elements [1 2]) :num-tests 10
   :pred #(every? true? (vals %))
   :mutations [["registry-absent" registry-absent]]})

(defn sink-case [n]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory "sink-trifecta" (make-array java.nio.file.attribute.FileAttribute 0)))
        observer (sink/edn-sink {:dir dir :agent-pred #(str/starts-with? % "assay-")})
        id (str "assay-" n)]
    (observe/on-llm-call observer {:agent-id id :turn n})
    (observe/on-tool-result observer {:agent-id id :text "x"})
    (mapv (comp :kind edn/read-string) (str/split-lines (slurp (java.io.File. dir (str id ".edn")))))))
(defn- sink-missing [_] [:llm-call])
(deftrifecta edn-sink
  hive-agent.loop.observe-test/sink-case
  {:golden-path "test/golden/loop/observe-sink.edn"
   :cases {"one" 1 "two" 2}
   :gen (gen/elements [1 2]) :num-tests 10
   :pred #(= [:llm-call :tool-result] %)
   :mutations [["sink-missing" sink-missing]]})

(deftest notify-spawn-reaches-only-spawn-observers
  (let [seen      (atom [])
        call-only (reify observe/ICallObserver
                    (on-llm-call [_ _] nil)
                    (on-tool-result [_ _] nil))
        spawner   (reify
                    observe/ICallObserver
                    (on-llm-call [_ _] nil)
                    (on-tool-result [_ _] nil)
                    observe/ISpawnObserver
                    (on-spawn [_ s] (swap! seen conj s)))
        broken    (reify observe/ISpawnObserver
                    (on-spawn [_ _] (throw (ex-info "sink down" {}))))
        spawn     {:agent-id "ling-1" :config {:tool-output {} :model "m"}}]
    (try
      (observe/register! ::call-only call-only)
      (observe/register! ::spawner spawner)
      (observe/register! ::broken broken)
      (testing "a call-only observer is skipped, a failing one cannot fail the spawn"
        (is (nil? (observe/notify-spawn! spawn))))
      (testing "a spawn observer receives the spawn as published"
        (is (= [spawn] @seen)))
      (finally
        (doseq [id [::call-only ::spawner ::broken]] (observe/unregister! id))))))
