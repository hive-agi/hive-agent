;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.reasoning-effort-test
  "The canonical reasoning-effort level: one closed value object, validated at
   the boundary, and ONE open projection (effort-projection, a multimethod)
   each provider registers a method for. A spawn that names no level changes
   nothing."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.auth.gemini :as gemini-auth]
            [hive-agent.llm.anthropic]
            [hive-agent.llm.codec.gemini :as gcodec]
            [hive-agent.llm.codec.responses]
            [hive-agent.llm.gemini :as gemini]
            [hive-agent.llm.openrouter :as openrouter]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.llm.reasoning :as reasoning]
            [malli.core :as m]
            [taoensso.timbre :as log]))

(def provider-namespaces
  "Every namespace that registers an effort-projection method."
  '[hive-agent.llm.anthropic
    hive-agent.llm.codec.responses
    hive-agent.llm.openrouter
    hive-agent.llm.codec.gemini
    hive-agent.runtime.agy])

(def expected-wires
  "The dispatch values effort-projection must carry once every provider
   namespace is loaded."
  #{:anthropic :responses :openrouter :moonshot :kimi :venice :gemini :agy :default})

(defn- ignored-lines
  "Run F with timbre captured; the :reasoning/effort-ignored maps it logged."
  [f]
  (let [seen (atom [])]
    (log/with-merged-config
      {:min-level :trace
       :appenders {:println {:enabled? false}
                   :capture {:enabled? true :min-level :info
                             :fn (fn [{:keys [vargs]}]
                                   (let [v (first vargs)]
                                     (when (= :reasoning/effort-ignored (:event v))
                                       (swap! seen conj v))))}}}
      (f))
    @seen))

;;; ------------------------------------------------------ the value object

(deftest the-canonical-level-set-is-closed
  (is (= [:minimal :low :medium :high :xhigh :max :ultra] reasoning/effort-order))
  (doseq [l reasoning/effort-order]
    (is (= l (reasoning/canonical-effort l)))
    (is (= l (reasoning/canonical-effort (name l))) "string spelling accepted")))

(deftest an-unknown-level-is-refused
  (doseq [bad [:extreme "extreme" :none nil 42]]
    (let [e (try (reasoning/canonical-effort bad) nil (catch Exception e e))]
      (is (some? e) (str "refused " (pr-str bad)))
      (is (= :reasoning/invalid-effort (:error (ex-data e)))))))

(deftest the-effort-schema-admits-exactly-the-closed-set
  (is (m/validate reasoning/Effort :high))
  (is (m/validate reasoning/Effort :minimal))
  (is (m/validate reasoning/Effort :ultra))
  (is (not (m/validate reasoning/Effort :extreme)))
  (is (not (m/validate reasoning/Effort "high"))))

;;; ------------------------------------------------------ the shared clamp

(deftest clamp-goes-to-the-nearest-accepted-and-ties-to-the-cheaper
  (is (= :low (reasoning/clamp-effort [:low :high] :minimal)))
  (is (= :high (reasoning/clamp-effort [:low :high] :max)))
  (is (= :low (reasoning/clamp-effort [:low :medium :high] :minimal)))
  (is (= :high (reasoning/clamp-effort [:low :medium :high] :xhigh)))
  (testing "a non-contiguous accepted vector clamps to the nearest member"
    (is (= :low (reasoning/clamp-effort [:low :xhigh] :medium)))
    (is (= :xhigh (reasoning/clamp-effort [:low :xhigh] :high))))
  (testing "an exact tie goes to the cheaper level"
    ;; :medium sits between :low and :high; :high sits between :low and :max.
    (is (= :low (reasoning/clamp-effort [:low :high] :medium)))
    (is (= :low (reasoning/clamp-effort [:low :max] :high)))
    (is (= :high (reasoning/clamp-effort [:low :high] :xhigh)))))

;;; ------------------------------------------------------ the projection

(deftest the-default-projection-is-nil
  (is (nil? (reasoning/effort-projection :no-such-wire "m" :high)))
  (is (nil? (reasoning/effort-projection :openai-compat "m" :high))))

(deftest every-provider-registers-its-method
  (apply require provider-namespaces)
  (is (= expected-wires (set (keys (methods reasoning/effort-projection))))
      "a provider that loses its method fails here"))

(deftest every-registered-wire-obeys-the-contract
  (apply require provider-namespaces)
  (let [[_ in-schema out-schema] reasoning/EffortProjection]
    (doseq [wire  expected-wires
            model [nil "m" "claude-opus-5-5" "gpt-6-luna" "gemini-4-carbon"
                   "gemini-4-hydrogen" "gemini-3-pro" "gemini-2.5-pro" "llama-3"]
            level reasoning/effort-order]
      (let [args [wire model level]
            out  (reasoning/effort-projection wire model level)]
        (is (m/validate in-schema args) (pr-str args))
        (is (m/validate out-schema out)
            (str (pr-str args) " -> " (pr-str (m/explain out-schema out)))))))
  (is (nil? (reasoning/effort-projection :no-such-wire "m" :high))
      "an unknown wire yields nil"))

(deftest anthropic-projection-clamps
  (is (= {:effort :low} (reasoning/effort-projection :anthropic "claude" :minimal))
      "no :minimal, clamps up to :low")
  (is (= {:effort :high} (reasoning/effort-projection :anthropic "claude" :high)))
  (is (= {:effort :max} (reasoning/effort-projection :anthropic "claude" :ultra))
      "no :ultra, clamps down to :max"))

(deftest responses-projection-accepts-ultra
  (is (= {:effort :low} (reasoning/effort-projection :responses "gpt" :minimal)))
  (is (= {:effort :ultra} (reasoning/effort-projection :responses "gpt" :ultra))))

(deftest openai-compat-projection-per-provider
  (is (= {:reasoning {:effort "high"}} (reasoning/effort-projection :openrouter "m" :high)))
  (is (= {:reasoning_effort "high"} (reasoning/effort-projection :kimi "m" :high)))
  (is (= {:reasoning_effort "high"} (reasoning/effort-projection :moonshot "m" :high)))
  (is (= {:reasoning {:effort "max"}} (reasoning/effort-projection :openrouter "m" :ultra))
      "no :ultra in the compat vocabulary, clamps to :max"))

(deftest gemini-projection-by-family-prefix
  (is (= {:thinkingLevel "HIGH"} (reasoning/effort-projection :gemini "gemini-4-hydrogen" :high)))
  (is (= {:thinkingLevel "XHIGH"} (reasoning/effort-projection :gemini "gemini-4-neon" :xhigh)))
  (is (= {:thinkingLevel "HIGH"} (reasoning/effort-projection :gemini "gemini-4-carbon" :xhigh))
      "carbon clamps XHIGH to HIGH")
  (is (= {:thinkingLevel "LOW"} (reasoning/effort-projection :gemini "gemini-4-carbon" :minimal))
      "MINIMAL clamps to LOW")
  (is (= {:thinkingLevel "HIGH"} (reasoning/effort-projection :gemini "gemini-4-hydrogen-cyber-permissive" :high))
      "a suffixed id resolves to its family")
  (is (= {:thinkingLevel "HIGH"} (reasoning/effort-projection :gemini "gemini-4-unknown" :xhigh))
      "an unlisted gemini-4 id clamps XHIGH to HIGH")
  (is (= {:thinkingLevel "LOW"} (reasoning/effort-projection :gemini "gemini-3-pro" :low)))
  (is (= {:thinkingBudget 24576} (reasoning/effort-projection :gemini "gemini-2.5-pro" :high)))
  (is (nil? (reasoning/effort-projection :gemini "llama-3" :high))
      "a model with no control answers nil")
  (doseq [l reasoning/effort-order]
    (is (not (contains? (reasoning/effort-projection :gemini "gemini-4-hydrogen" l) :thinkingBudget))
        "never a budget on generation 4")))

(deftest note-ignored-effort-is-nil-safe
  (is (nil? (reasoning/note-ignored-effort :gemini "llama-3" :high)))
  (is (nil? (reasoning/note-ignored-effort :openai-compat "groq" nil))))

;;; ------------------------------------------------ spawn level -> request body

(deftest resolve-for-wire-folds-the-spawn-level-in
  (testing "no level leaves the operator's opts untouched"
    (is (= {:effort :high} (reasoning/resolve-for-wire :anthropic "m" {} {:anthropic {:effort :high}})))
    (is (nil? (reasoning/resolve-for-wire :openai-compat "m" {} nil))))
  (testing "a spawn level overrides the effort field, keeping the rest"
    (is (= {:effort :low :display :summarized}
           (reasoning/resolve-for-wire :anthropic "m" {:effort :low}
                                       {:anthropic {:effort :high :display :summarized}})))
    (is (= {:effort :medium :summary :auto}
           (reasoning/resolve-for-wire :responses "m" {:effort :medium}
                                       {:responses {:summary :auto}}))))
  (testing "a wire whose projection answers nil leaves the base untouched"
    (is (nil? (reasoning/resolve-for-wire :no-such-wire "m" {:effort :high} nil)))))

(deftest gemini-codec-uses-the-projection
  (let [body (gcodec/build-inner-body
              {:model "gemini-4-hydrogen" :messages [{:role "user" :content "q"}]
               :effort :high})]
    (is (= {:thinkingLevel "HIGH"} (get-in body [:generationConfig :thinkingConfig]))))
  (let [body (gcodec/build-inner-body
              {:model "gemini-4-hydrogen" :messages [{:role "user" :content "q"}]})]
    (is (nil? (get-in body [:generationConfig :thinkingConfig]))
        "no level names no thinkingConfig"))
  (testing "a projected fragment passed by the caller is used as given"
    (let [body (gcodec/build-inner-body
                {:model "gemini-4-hydrogen" :messages [{:role "user" :content "q"}]
                 :effort :high :thinking-config {:thinkingLevel "LOW"}})]
      (is (= {:thinkingLevel "LOW"} (get-in body [:generationConfig :thinkingConfig]))))))

;;; ------------------------------------------------ the ignored-effort line

(def ^:private compat-request #'openrouter/build-request-body)

(deftest the-ignored-line-names-a-spawn-effort-only
  (let [msgs [{:role "user" :content "q"}]]
    (testing "a spawn-named effort a provider cannot carry logs one line"
      (let [lines (ignored-lines
                   #(compat-request {:messages msgs :effort :high} "llama-3" {:provider :groq}))]
        (is (= 1 (count lines)))
        (is (= {:wire :groq :model "llama-3" :effort :high}
               (select-keys (first lines) [:wire :model :effort])))))
    (testing "an operator-configured effort on such a provider logs nothing"
      (is (empty? (ignored-lines
                   #(compat-request {:messages msgs :reasoning {:effort :high}}
                                    "llama-3" {:provider :groq})))))
    (testing "an effort the provider carries logs nothing and reaches the body"
      (let [body  (atom nil)
            lines (ignored-lines
                   #(reset! body (compat-request {:messages msgs :effort :high}
                                                 "m" {:provider :openrouter})))]
        (is (empty? lines))
        (is (= {:effort "high"} (:reasoning @body)))))
    (testing "a configured effort still reaches a provider that carries it"
      (is (= "medium" (:reasoning_effort
                       (compat-request {:messages msgs :reasoning {:effort :medium}}
                                       "kimi-for-coding" {:provider :kimi})))))))

(defn- gemini-call
  "Drive the Gemini OAuth rail for MODEL at EFFORT over an injected transport;
   [captured-request-body ignored-lines]."
  [model effort]
  (let [captured (atom nil)
        provider (gemini/make-provider
                  {:access-fn (fn [] {:token "tok" :project-id "proj"
                                      :endpoint gemini-auth/default-endpoint})
                   :on-401    (fn [] nil)
                   :request   (fn [_headers body _stream? _opts]
                                (reset! captured body)
                                {:status 200
                                 :body "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"ok\"}]}}]}"})})
        lines    (binding [gemini/*env* (constantly nil)
                           gemini/*stored-secret* (constantly nil)]
                   (ignored-lines
                    #(proto/chat-completion provider
                                            {:model model :effort effort
                                             :messages [{:role "user" :content "q"}]})))]
    [@captured lines]))

(deftest gemini-projects-once-and-logs-only-what-it-cannot-carry
  (let [[body lines] (gemini-call "gemini-4-carbon" :xhigh)]
    (is (= {:thinkingLevel "HIGH"} (get-in body [:request :generationConfig :thinkingConfig])))
    (is (empty? lines)))
  (let [[body lines] (gemini-call "gemini-1.5-flash" :high)]
    (is (nil? (get-in body [:request :generationConfig :thinkingConfig])))
    (is (= 1 (count lines)))
    (is (= :gemini (:wire (first lines))))))
