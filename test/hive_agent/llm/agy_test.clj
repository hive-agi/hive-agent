;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-agent.llm.agy-test
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.llm.agy :as agy]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.router :as router]))

(def ^:private operator
  {:binary "/opt/agy" :state "/h/.gemini" :home "/h" :bus "/run/user/1/bus"
   :workspace "/h/wt" :workspace-mode :read-write :permit #{:edit} :hive-tools :read-write})

(defn- fake-provider
  "An agy provider whose CLI turn is RUN (fn [emit!] outcome). CALLS records
   the workspace lifecycle and what the turn was given."
  [calls run]
  (agy/make-provider
    {:paths      (constantly operator)
     :execute    (fn [{:keys [paths model task emit! cancelled?]}]
                   (swap! calls conj {:paths paths :model model :task task
                                      :cancelled? (cancelled?)})
                   (run emit!))
     :workspace! (fn [] (swap! calls conj :workspace!) "/tmp/agy-ws")
     :cleanup!   (fn [dir] (swap! calls conj [:cleanup! dir]))}))

(defn- answering [& chunks]
  (fn [emit!]
    (doseq [c chunks] (emit! {:role :assistant :content c}))
    {:state :succeeded}))

(defn- drain [ch]
  (loop [acc []]
    (let [[v port] (async/alts!! [ch (async/timeout 5000)])]
      (cond (not= port ch) (conj acc :timed-out)
            (nil? v) acc
            :else (recur (conj acc v))))))

(deftest model-id-strips-routing-prefixes-only
  (is (= "gemini-4-neon" (agy/model-id "agy:gemini-4-neon")))
  (is (= "gemini-helium" (agy/model-id "antigravity/gemini-helium")))
  (is (= "gemini-4-carbon" (agy/model-id "google/gemini-4-carbon")))
  (is (= "gemini-4-neon-high" (agy/model-id "gemini-4-neon-high")))
  (is (nil? (agy/model-id nil)))
  (is (nil? (agy/model-id "agy:"))))

(deftest prompt-text-flattens-messages
  (testing "a lone user message is sent as is"
    (is (= "hi" (agy/prompt-text [{:role "user" :content "hi"}]))))
  (testing "several messages become labelled sections, in order"
    (is (= "System:\nBe terse\n\nUser:\nhi\n\nAssistant:\nyes\n\nUser:\nmore"
           (agy/prompt-text [{:role :system :content "Be terse"}
                             {:role "user" :content "hi"}
                             {:role "assistant" :content "yes"}
                             {:role "user" :content "more"}]))))
  (testing "content parts are joined and blank messages dropped"
    (is (= "a\nb" (agy/prompt-text [{:role "user" :content [{:type "text" :text "a"}
                                                             {:type "image_url" :image_url {}}
                                                             {:type :text :text "b"}]}
                                    {:role "assistant" :content nil}])))))

(deftest run-paths-is-read-only-over-the-given-workspace
  (is (= {:binary "/opt/agy" :state "/h/.gemini" :home "/h" :bus "/run/user/1/bus"
          :workspace "/tmp/x" :workspace-mode :read-only}
         (agy/run-paths operator "/tmp/x"))))

(deftest a-turn-answers-with-the-streamed-text
  (let [calls (atom [])
        p     (fake-provider calls (answering "SYN" "TH-OK"))
        out   (proto/chat-completion p {:model "agy:gemini-4-neon"
                                        :messages [{:role "user" :content "go"}]})]
    (is (= {:role "assistant" :content "SYNTH-OK" :model "gemini-4-neon"} out))
    (let [[ws turn cleanup] @calls]
      (is (= :workspace! ws))
      (is (= {:paths (agy/run-paths operator "/tmp/agy-ws") :model "gemini-4-neon"
              :task "go" :cancelled? false}
             turn))
      (is (= [:cleanup! "/tmp/agy-ws"] cleanup)))))

(deftest a-nil-model-leaves-the-cli-model
  (let [calls (atom [])
        out   (proto/chat-completion (fake-provider calls (answering "ok"))
                                     {:messages [{:role "user" :content "go"}]})]
    (is (= "agy" (:model out)))
    (is (nil? (:model (second @calls))))))

(deftest a-failed-turn-is-a-typed-error-and-still-cleans-up
  (let [calls (atom [])
        p     (fake-provider calls (fn [_] {:state :failed :error :agy/login-required
                                            :message "Run agy once to log in."}))
        e     (try (proto/chat-completion p {:messages [{:role "user" :content "go"}]}) nil
                   (catch clojure.lang.ExceptionInfo e e))]
    (is (= :agy/login-required (:error (ex-data e))))
    (is (re-find #"log in" (ex-message e)))
    (is (= [:cleanup! "/tmp/agy-ws"] (last @calls)))))

(deftest a-cancelled-turn-is-typed
  (let [p (fake-provider (atom []) (fn [_] {:state :cancelled}))
        e (try (proto/chat-completion p {:messages [{:role "user" :content "go"}]}) nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= :agy/cancelled (:error (ex-data e))))))

(deftest a-passed-timeout-reads-as-cancelled
  (let [calls (atom [])]
    (proto/chat-completion (fake-provider calls (answering "ok"))
                           {:timeout-ms -1 :messages [{:role "user" :content "go"}]})
    (is (true? (:cancelled? (second @calls))))))

(deftest tools-are-refused-before-any-workspace-is-made
  (let [calls (atom [])
        e     (try (proto/chat-completion (fake-provider calls (answering "x"))
                                          {:messages [{:role "user" :content "go"}]
                                           :tools [{:type "function" :function {:name "bash"}}]})
                   nil
                   (catch clojure.lang.ExceptionInfo e e))]
    (is (= :agy/tools-unsupported (:error (ex-data e))))
    (is (empty? @calls))))

(deftest the-stream-carries-chunks-then-stop-or-an-error
  (is (= [{:role "assistant" :content "a"} {:role "assistant" :content "b"}
          {:role "assistant" :finish_reason "stop"}]
         (drain (proto/chat-completion-stream (fake-provider (atom []) (answering "a" "b"))
                                              {:messages [{:role "user" :content "go"}]}))))
  (let [[delta & more] (drain (proto/chat-completion-stream
                               (fake-provider (atom []) (fn [_] {:state :failed :error :agy/turn-failed}))
                               {:messages [{:role "user" :content "go"}]}))]
    (is (= "error" (:finish_reason delta)))
    (is (string? (:error delta)))
    (is (empty? more))))

(deftest the-router-routes-agy-and-keeps-it-off-the-known-keys
  (is (= :agy (router/resolve-provider-key {:provider :agy :model "gemini-4-neon"})))
  (is (= :agy (router/resolve-provider-key {:provider "antigravity"})))
  (is (= :agy (router/resolve-provider-key {:model "agy:gemini-4-neon"})))
  (is (= :agy (router/resolve-provider-key {:model "antigravity/gemini-helium"})))
  (is (= :gemini (router/resolve-provider-key {:model "gemini:gemini-4-neon"})))
  (is (= :openai-compat (router/resolve-provider-key {:model "gemini-4-neon"})))
  (is (contains? (:providers (router/->llm-router)) :agy))
  (is (not (contains? (router/known-provider-keys) :agy)))
  (is (not (contains? (router/direct-oauth-provider-keys) :agy)))
  (let [r (router/->llm-router {:providers {:agy (fake-provider (atom []) (answering "routed"))}
                                :default-model-fn (constantly nil)})]
    (is (= "routed" (:content (proto/chat-completion
                               r {:provider :agy :model "gemini-4-neon"
                                  :messages [{:role "user" :content "go"}]}))))))
