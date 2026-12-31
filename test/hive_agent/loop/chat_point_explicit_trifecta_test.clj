(ns hive-agent.loop.chat-point-explicit-trifecta-test
  "record-explicit: a spawn with an explicit :llm-fn records its history for
   chat points, rebuilt from the ::bb-provider/request metadata."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-agent.loop.bb-provider :as bb-provider]
            [hive-agent.loop.chat-point.explicit :as explicit]
            [hive-agent.loop.repeat-break :as rb]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private task-msg {:role "user" :content "task"})

(def ^:private tool-call
  {:id "t1" :type "function" :function {:name "bash" :arguments "{}"}})

(def ^:private tool-result
  {:role "tool" :tool_call_id "t1" :content "ok"})

(defn- stub-llm-fn
  "An explicit llm-fn answering the response SHAPE names: :text and
   :tool-call carry the request metadata provider->llm-fn attaches, :bare
   carries none, :error is the kernel's error shape."
  [shape]
  (fn [_ctx _state]
    (case shape
      :text      (vary-meta {:content "done"} assoc
                            ::bb-provider/request {:messages [task-msg] :turn 1})
      :tool-call (-> {:tool_calls [tool-call]}
                     (vary-meta assoc ::bb-provider/request {:messages [task-msg] :turn 2})
                     (rb/with-tool-results [tool-result]))
      :bare      {:content "no metadata"}
      :error     {:error {:reason :llm/call-failed}})))

(defn recorded
  "What the chat-point recorder sees for one call of a recorded explicit
   llm-fn answering SHAPE: [history turn], or nil when nothing was recorded."
  [shape]
  (let [seen (atom nil)
        f    (explicit/record-explicit (stub-llm-fn shape)
                                       (fn [history turn] (reset! seen [history turn])))]
    (f {} {})
    @seen))

(deftrifecta record-explicit-history
  hive-agent.loop.chat-point-explicit-trifecta-test/recorded
  {:golden-path "test/golden/loop/chat-point-explicit-history.edn"
   :cases {:text      :text
           :tool-call :tool-call
           :bare      :bare
           :error     :error}
   :gen (gen/elements [:text :tool-call :bare :error])
   :pred (some-fn nil? (fn [[history turn]] (and (vector? history) (pos-int? turn))))
   :num-tests 30
   :mutations [["records nothing" (fn [_] nil)]
               ["drops the tool results" (fn [shape]
                                           (when (#{:text :tool-call} shape)
                                             [[task-msg] 1]))]]})

(deftest a-recorded-call-keeps-the-whole-exchange
  (is (= [[task-msg
           {:role "assistant" :tool_calls [tool-call]}
           tool-result]
          2]
         (recorded :tool-call))))

(deftest the-response-passes-through-unchanged
  (let [resp ((explicit/record-explicit (stub-llm-fn :tool-call) (fn [_ _] nil)) {} {})]
    (is (= {:tool_calls [tool-call]} resp))
    (is (= [tool-result] (rb/tool-results resp)))))

(deftest no-recorder-means-the-fn-itself
  (let [f (stub-llm-fn :text)]
    (is (identical? f (explicit/record-explicit f nil)))))
