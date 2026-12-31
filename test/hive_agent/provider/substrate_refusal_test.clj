(ns hive-agent.provider.substrate-refusal-test
  "A refused subscription submit or continue names its cause: the ex-message
   carries the error keyword and its hint (`substrate/refusal-message`), the
   ex-data keeps :error, and a bare vendor alias never reaches the run port."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-spi.addon.headless :as headless]
            [hive-agent.ports.run-control :as run]
            [hive-agent.provider.substrate :as substrate]))

;; =============================================================================
;; refusal-message: pure trifecta
;; =============================================================================

(defn- drop-error
  "Pre-fix message: the cause lived only in ex-data."
  [verb _error]
  (str "Subscription " (name verb) " refused."))

(defn- drop-hint
  "Names the keyword but not what to do about it."
  [verb error]
  (str "Subscription " (name verb) " refused: " error))

(def gen-error
  (gen/elements (into [nil :run/unknown-cause] (keys substrate/refusal-hints))))

(deftrifecta refusal-message-contract
  hive-agent.provider.substrate/refusal-message
  {:golden-path "test/golden/provider/refusal-message.edn"
   :apply?      true
   :cases       {:submit-owned     [:submit :run/agent-already-owned]
                 :continue-owned   [:continue :run/agent-already-owned]
                 :submit-alias     [:submit :run/model-is-alias]
                 :submit-stopped   [:submit :run/stopped]
                 :submit-missing   [:submit :runtime/missing-path]
                 :submit-unhinted  [:submit :run/unknown-cause]
                 :continue-nil     [:continue nil]}
   :gen         (gen/tuple (gen/elements [:submit :continue]) gen-error)
   :pred        #(and (string? %) (str/starts-with? % "Subscription "))
   :mutations   [["drop-error" drop-error]
                 ["drop-hint" drop-hint]]})

(defspec message-names-the-error-and-its-hint 200
  (prop/for-all [verb (gen/elements [:submit :continue]) error gen-error]
    (let [msg (substrate/refusal-message verb error)]
      (and (str/includes? msg (name verb))
           (or (nil? error) (str/includes? msg (str error)))
           (or (nil? (get substrate/refusal-hints error))
               (str/includes? msg (get substrate/refusal-hints error)))))))

(deftest model-is-alias-recognises-bare-vendor-names-only
  (is (every? substrate/model-is-alias? ["kimi" "claude" "chatgpt" "codex" "Kimi" " kimi "]))
  (is (not-any? substrate/model-is-alias? [nil "k3" "kimi-code/k3" "claude-sonnet-5-5"
                                           "gpt-6-sol" "kimi-k2"])))

;; =============================================================================
;; oauth-backend through a stub run-control
;; =============================================================================

(def ^:private handle
  {:run/id "run-1" :run/adapter :kimi
   :run/transcript-ref {:agent-id "ling-1" :cursor {:turn 0}}})

(defrecord StubRunControl [submit-reply continue-reply calls]
  run/IRunSubmit
  (submit! [_ spec] (swap! calls conj [:submit spec]) submit-reply)
  run/IRunContinue
  (continue! [_ parent spec] (swap! calls conj [:continue parent spec]) continue-reply)
  run/IRunObserve
  (observe-run [_ _] {:ok {:run/state :running :run/cursor {:turn 0}}})
  run/IRunCancel
  (cancel! [_ _] {:ok {:run/state :cancelled :run/cursor {:turn 0}}}))

(defn- backend [submit-reply continue-reply]
  (let [calls (atom [])]
    {:calls calls
     :backend (substrate/oauth-backend
               (->StubRunControl submit-reply continue-reply calls)
               (constantly :kimi))}))

(defn- thrown
  "The ex-info F throws, or nil."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(deftest a-refused-submit-names-its-cause
  (let [{b :backend} (backend {:error :run/agent-already-owned} nil)
        e (thrown #(headless/headless-spawn! b {:id "ling-1"} {:task "do it"}))]
    (is (some? e))
    (is (str/includes? (ex-message e) ":run/agent-already-owned"))
    (is (str/includes? (ex-message e) (substrate/refusal-hints :run/agent-already-owned)))
    (is (= :run/agent-already-owned (:error (ex-data e))))
    (is (= "ling-1" (:id (ex-data e))))))

(deftest a-refused-continue-names-its-cause
  (let [{b :backend} (backend {:ok handle} {:error :run/stopped})]
    (is (= "ling-1" (headless/headless-spawn! b {:id "ling-1"} {:task "first"})))
    (let [e (thrown #(headless/headless-dispatch! b {:id "ling-1"} {:task "second"}))]
      (is (str/starts-with? (ex-message e) "Subscription continue refused: :run/stopped"))
      (is (str/includes? (ex-message e) (substrate/refusal-hints :run/stopped)))
      (is (= :run/stopped (:error (ex-data e))))
      (is (= "ling-1" (:ling-id (ex-data e)))))))

(deftest an-admitted-continue-is-forwarded
  (let [{b :backend calls :calls} (backend {:ok handle} {:ok (assoc handle :run/id "run-2")})]
    (headless/headless-spawn! b {:id "ling-1" :model "k3"} {:task "first"})
    (is (true? (headless/headless-dispatch! b {:id "ling-1" :model "k3"} {:task "second"})))
    (is (= [:submit :continue] (mapv first @calls)))
    (is (= {:model "k3"} (:run/opts (last (last @calls)))))))

(deftest a-continue-carries-the-effort
  (testing "the ctx effort reaches the continue spec (F6: a second dispatch keeps it)"
    (let [{b :backend calls :calls} (backend {:ok handle} {:ok (assoc handle :run/id "run-2")})]
      (headless/headless-spawn! b {:id "ling-1" :model "gemini-4-hydrogen" :effort :high} {:task "first"})
      (is (true? (headless/headless-dispatch! b {:id "ling-1" :model "gemini-4-hydrogen" :effort :high}
                                            {:task "second"})))
      (is (= {:model "gemini-4-hydrogen" :effort :high}
             (:run/opts (last (last @calls)))))))
  (testing "a task-opts effort wins over the ctx effort"
    (let [{b :backend calls :calls} (backend {:ok handle} {:ok (assoc handle :run/id "run-3")})]
      (headless/headless-spawn! b {:id "ling-1"} {:task "first"})
      (headless/headless-dispatch! b {:id "ling-1"} {:task "second" :effort "low"})
      (is (= {:effort :low} (:run/opts (last (last @calls))))))))

(deftest a-bare-vendor-alias-never-reaches-the-run-port
  (testing "submit"
    (let [{b :backend calls :calls} (backend {:ok handle} nil)
          e (thrown #(headless/headless-spawn! b {:id "ling-1" :model "kimi"} {:task "x"}))]
      (is (= :run/model-is-alias (:error (ex-data e))))
      (is (= "kimi" (:model (ex-data e))))
      (is (str/includes? (ex-message e) ":run/model-is-alias"))
      (is (empty? @calls))))
  (testing "continue"
    (let [{b :backend calls :calls} (backend {:ok handle} {:ok handle})]
      (headless/headless-spawn! b {:id "ling-1"} {:task "first"})
      (let [e (thrown #(headless/headless-dispatch! b {:id "ling-1" :model "claude"} {:task "x"}))]
        (is (= :run/model-is-alias (:error (ex-data e))))
        (is (str/starts-with? (ex-message e) "Subscription continue refused"))
        (is (= [:submit] (mapv first @calls)))))))
