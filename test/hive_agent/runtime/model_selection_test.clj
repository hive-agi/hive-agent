(ns hive-agent.runtime.model-selection-test
  "A wave member's :model reaches the subscription it runs on, or the run is
   refused. A requested model is never replaced by the profile's default."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-spi.addon.headless :as headless]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.substrate :as sub]
            [hive-agent.runtime.acp :as acp]
            [hive-agent.runtime.acp-test :as fixtures]
            [hive-agent.runtime.codex :as codex]
            [hive-agent.runtime.kimi :as kimi]
            [hive-agent.runtime.native-control :as native]
            [hive-agent.runtime.native-control-test :as nc]
            [hive-agent.runtime.worker :as worker]))

;;; ------------------------------------------------------------------ worker

(defrecord SelectableStub [run-fn]
  worker/IModelSelection
  (select-model [this model] (assoc this :model model))
  worker/INativeExecution
  (execute! [this id task emit! cancelled?] (run-fn this id task emit! cancelled?)))

(deftest with-model-binds-refuses-or-leaves-alone
  (let [d (->SelectableStub nil)]
    (is (identical? d (worker/with-model d nil)) "no request, no change")
    (is (= "gpt-6-luna" (:model (worker/with-model d "gpt-6-luna"))))
    (is (= :worker/invalid-model
           (:error (ex-data (is (thrown? Exception (worker/with-model d "bad model")))))))
    (is (= :worker/model-unsupported
           (:error (ex-data (is (thrown? Exception
                                         (worker/with-model (nc/->DriverStub nil) "gpt-6-sol"))))))
        "a driver that cannot select is refused, not silently run on its default")))

;;; ---------------------------------------------------------- native control

(defn- control [driver]
  (let [{:keys [sink release]} (nc/setup (fn [& _] {:state :succeeded}) false)]
    (deliver release true)
    (native/control :stub driver (fn [_] {:ok sink}))))

(def spec {:run/adapter :stub :run/agent-id "owned" :run/task "hello"})

(deftest a-requested-model-reaches-the-driver
  (let [seen (promise)
        c (control (->SelectableStub (fn [this & _] (deliver seen (:model this)) {:state :succeeded})))
        h (:ok (run/submit! c (assoc spec :run/opts {:model "gpt-5.6-terra"})))]
    (is h)
    (is (= "gpt-5.6-terra" (deref seen 2000 ::timeout)))
    (is (= :succeeded (get-in (run/await-run c h 2000) [:ok :run/state])))))

(deftest a-model-the-driver-cannot-select-is-refused-at-submit
  (let [c (control (nc/->DriverStub (fn [& _] {:state :succeeded})))]
    (is (= :run/model-unsupported
           (:error (run/submit! c (assoc spec :run/opts {:model "gpt-6-sol"})))))
    (is (:ok (run/submit! c (assoc spec :run/agent-id "no-model")))
        "the same driver still serves members that name no model")))

(deftest a-malformed-model-is-an-unsupported-spec
  (let [c (control (->SelectableStub (fn [& _] {:state :succeeded})))]
    (is (= :run/unsupported-spec
           (:error (run/submit! c (assoc spec :run/opts {:model "two words"})))))))

;;; -------------------------------------------------------------- protocols

(deftest codex-threads-carry-the-model-only-when-asked
  (let [calls (atom [])
        client (fixtures/->RpcStub calls (atom {}))]
    (codex/new-thread! client "/workspace" :read-only "gpt-6-luna")
    (codex/new-thread! client "/workspace")
    (codex/resume-thread! client "t-1" "/workspace" :read-only "gpt-5.6-terra")
    (is (= "gpt-6-luna" (get-in @calls [0 2 :model])))
    (is (not (contains? (get-in @calls [1 2]) :model)) "no model, the profile decides")
    (is (= "gpt-5.6-terra" (get-in @calls [2 2 :model])))))

(deftest kimi-selects-the-model-through-the-session-config-option
  (let [calls (atom [])
        client (fixtures/->RpcStub calls (atom {}))]
    (acp/set-model! client "session_1" "kimi-code/k3")
    (is (= [:request "session/set_config_option"
            {:sessionId "session_1" :configId "model" :value "kimi-code/k3"}]
           (first @calls)))
    (is (= :acp/invalid-model (:error (acp/set-model! client "session_1" ""))))))

;;; ------------------------------------------------------------ kimi region

(deftest the-credential-slot-follows-the-region
  (is (= "oauth/kimi-code" (kimi/oauth-key :mainland-cn)))
  (testing "the global slot is the Kimi Code CLI's own sha256 of the endpoint pair"
    (is (= "oauth/kimi-code-env-0e4f99c69cc27850" (kimi/oauth-key :global))))
  (is (= :runtime/invalid-region
         (:error (ex-data (is (thrown? Exception (kimi/region {:region :mars}))))))))

(deftest rendering-binds-the-reviewed-profile-to-a-region
  (doseq [r ["subscription/kimi-config.toml" "subscription/kimi-config-write.toml"]]
    (let [tpl (slurp (io/resource r))]
      (is (= tpl (kimi/render-profile tpl :mainland-cn)) "mainland is the reviewed file")
      (let [g (kimi/render-profile tpl :global)]
        (is (re-find #"base_url = \"https://api.kimi.ai/coding/v1\"" g))
        (is (re-find #"key = \"oauth/kimi-code-env-0e4f99c69cc27850\"\noauth_host = \"https://auth.kimi.ai\"" g))
        (is (not (re-find #"kimi\.com" g))))))
  (is (thrown? Exception (kimi/render-profile "no provider block" :global))
      "a drifted template is refused, not rendered half-bound"))

(deftest a-profile-bound-to-another-region-is-refused
  (let [dir (doto (io/file (System/getProperty "java.io.tmpdir")
                           (str "kimi-region-" (System/nanoTime)))
              (.mkdirs))
        tpl (slurp (io/resource "subscription/kimi-config.toml"))]
    (try
      (spit (io/file dir "config.toml") (kimi/render-profile tpl :global))
      (is (= {:profile (str dir) :region :global}
             (kimi/verify-profile! {:profile (str dir) :region :global})))
      (is (= :runtime/kimi-profile-region
             (:error (ex-data (is (thrown? Exception (kimi/verify-profile! {:profile (str dir)})))))))
      (finally
        (run! io/delete-file (reverse (file-seq dir)))))))

;;; ------------------------------------------------------ oauth substrate

(defn- recording-run-control [specs]
  (reify
    run/IRunSubmit
    (submit! [_ s]
      (swap! specs conj [:submit s])
      {:ok {:run/id "r" :run/adapter (:run/adapter s)
            :run/transcript-ref {:agent-id (:run/agent-id s) :cursor {:turn 0}}}})
    run/IRunContinue
    (continue! [_ _ s]
      (swap! specs conj [:continue s])
      {:ok {:run/id "r2" :run/adapter (:run/adapter s)
            :run/transcript-ref {:agent-id (:run/agent-id s) :cursor {:turn 0}}}})))

(deftest the-oauth-backend-forwards-a-members-model
  (let [specs (atom [])
        b (sub/oauth-backend (recording-run-control specs) :provider)]
    (headless/headless-spawn! b {:id "m1" :provider :codex :model "gpt-6-sol"} {:task "t"})
    (headless/headless-dispatch! b {:id "m1" :provider :codex :model "gpt-6-sol"} {:task "again"})
    (headless/headless-spawn! b {:id "m2" :provider :kimi} {:task "t"})
    (is (= [[:submit {:model "gpt-6-sol"}] [:continue {:model "gpt-6-sol"}] [:submit nil]]
           (mapv (fn [[k s]] [k (:run/opts s)]) @specs)))))
