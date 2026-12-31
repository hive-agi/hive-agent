;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.provider.model
  "Provider DOMAIN stratum: the seed registry and the predicates over an entry.

   Pure values. This namespace requires NOTHING — not the host config, not
   HTTP, not a sibling stratum — so the seed can be read by anything without
   dragging a world along. `hive-agent.llm.provider-strata-test` gates that.")

;; =============================================================================
;; The seed
;; =============================================================================

(def seed-registry
  "OpenAI-compatible providers, as a SEED. Each entry contributes :api-url,
   :api-key-env (environment variable name), and a :default-model fallback.

   The definition is `hive-agent.llm.provider/effective-registry`: the host
   config's :llm-providers overlays this map, extending it with new providers,
   overriding fields of these, and REMOVING an entry whose value is false or
   nil. Adding a provider is a config entry, not an edit here.

   Tier-B optional fields (all back-compat, existing entries untouched):
     :auth-header-name       - auth header name (default \"Authorization\")
     :auth-scheme            - :bearer | :raw | :api-key
     :url-template           - {:path-extra str, :vars #{:deployment}}
     :field-allowlist        - set of allowed body keys
     :tool-incompatible-models - set of models or :all
     :response-extras-fn     - qualified symbol for response extras extraction
     :cache-control          - :anthropic-style when the gateway forwards a
                               cache_control marker to an Anthropic model"
  {:kimi          {:api-url       "https://api.kimi.ai/coding/v1/chat/completions"
                   :api-key-env   nil
                   :default-model "kimi-for-coding"}
   :openrouter    {:api-url       "https://openrouter.ai/api/v1/chat/completions"
                   :api-key-env   "OPENROUTER_API_KEY"
                   :default-model "deepseek/deepseek-chat"
                   ;; OpenRouter forwards a `cache_control` block marker to an
                   ;; Anthropic model unchanged, so a breakpoint placed here is
                   ;; honoured end to end. Only Anthropic-family models on this
                   ;; gateway are marked — see `cache-control-style`.
                   :cache-control :anthropic-style
                   :extra-headers {"HTTP-Referer" "https://github.com/hive-mcp"
                                   "X-Title"      "hive-agent"}}
   :deepseek      {:api-url       "https://api.deepseek.com/v1/chat/completions"
                   :api-key-env   "DEEPSEEK_API_KEY"
                   :default-model "deepseek-chat"}
   :venice        {:api-url                  "https://api.venice.ai/api/v1/chat/completions"
                   :api-key-env              "VENICE_API_KEY"
                   :default-model            "z-ai-glm-5-3-flash"
                   ;; Empirically verified 2026-04-15: venice-uncensored returns
                   ;; ZodError 400 on standard function tools; qwen3-coder works.
                   :tool-incompatible-models #{"venice-uncensored"}}
   :groq          {:api-url       "https://api.groq.com/openai/v1/chat/completions"
                   :api-key-env   "GROQ_API_KEY"
                   :default-model "llama-3.3-70b-versatile"}
   :together      {:api-url       "https://api.together.xyz/v1/chat/completions"
                   :api-key-env   "TOGETHER_API_KEY"
                   :default-model "meta-llama/Llama-3.3-70B-Instruct-Turbo"}
   :fireworks     {:api-url       "https://api.fireworks.ai/inference/v1/chat/completions"
                   :api-key-env   "FIREWORKS_API_KEY"
                   :default-model "accounts/fireworks/models/llama-v3p3-70b-instruct"}
   :openai        {:api-url       "https://api.openai.com/v1/chat/completions"
                   :api-key-env   "OPENAI_API_KEY"
                   :default-model "gpt-4o-mini"}
   :ollama-compat {:api-url       "http://localhost:11434/v1/chat/completions"
                   :api-key-env   nil
                   :default-model "devstral-small:24b"}

   ;; ---- Tier-A expansion: 15 additional OpenAI-compat providers ----
   :ai21          {:api-url       "https://api.ai21.com/studio/v1/chat/completions"
                   :api-key-env   "AI21_API_KEY"
                   :default-model "jamba-large-1.7"}
   :cerebras      {:api-url       "https://api.cerebras.ai/v1/chat/completions"
                   :api-key-env   "CEREBRAS_API_KEY"
                   :default-model "llama-3.3-70b"}
   :codestral     {:api-url       "https://codestral.mistral.ai/v1/chat/completions"
                   :api-key-env   "MISTRAL_API_KEY"
                   :default-model "codestral-latest"}
   :dashscope     {:api-url       "https://dashscope-intl.aliyuncs.com/compatible-mode/v1/chat/completions"
                   :api-key-env   "DASHSCOPE_API_KEY"
                   :default-model "qwen3-235b-a22b-instruct"}
   :deepinfra     {:api-url       "https://api.deepinfra.com/v1/openai/chat/completions"
                   :api-key-env   "DEEPINFRA_API_KEY"
                   :default-model "meta-llama/Meta-Llama-3.3-70B-Instruct"}
   :friendli      {:api-url       "https://api.friendli.ai/serverless/v1/chat/completions"
                   :api-key-env   "FRIENDLI_TOKEN"
                   :default-model "meta-llama-3.3-70b-instruct"}
   :hyperbolic    {:api-url       "https://api.hyperbolic.xyz/v1/chat/completions"
                   :api-key-env   "HYPERBOLIC_API_KEY"
                   :default-model "meta-llama/Meta-Llama-3.1-405B-Instruct"}
   :lambda        {:api-url       "https://api.lambda.ai/v1/chat/completions"
                   :api-key-env   "LAMBDA_API_KEY"
                   :default-model "llama3.3-70b-instruct-fp8"}
   :lepton        {:api-url       "https://api.lepton.ai/v1/chat/completions"
                   :api-key-env   "LEPTON_API_KEY"
                   :default-model "llama3-1-405b"}
   :mistral       {:api-url         "https://api.mistral.ai/v1/chat/completions"
                   :api-key-env     "MISTRAL_API_KEY"
                   :default-model   "mistral-large-latest"
                   ;; Mistral rejects unknown fields with 422 under strict validation.
                   :field-allowlist #{"model" "messages" "tools" "tool_choice"
                                      "temperature" "max_tokens" "top_p" "stop"
                                      "stream" "safe_prompt"}}
   :moonshot      {:api-url       "https://api.moonshot.ai/v1/chat/completions"
                   :api-key-env   "MOONSHOT_API_KEY"
                   :default-model "kimi-k2-0905-preview"}
   :nvidia        {:api-url       "https://integrate.api.nvidia.com/v1/chat/completions"
                   :api-key-env   "NVIDIA_API_KEY"
                   :default-model "meta/llama-3.3-70b-instruct"}
   :sambanova     {:api-url       "https://api.sambanova.ai/v1/chat/completions"
                   :api-key-env   "SAMBANOVA_API_KEY"
                   :default-model "Meta-Llama-3.3-70B-Instruct"}
   :xai           {:api-url       "https://api.x.ai/v1/chat/completions"
                   :api-key-env   "XAI_API_KEY"
                   :default-model "grok-4-fast"}
   :zai           {:api-url       "https://api.z.ai/api/paas/v4/chat/completions"
                   :api-key-env   "ZAI_API_KEY"
                   :default-model "glm-4.6"}

   ;; ---- Tier-B: providers with non-standard quirks ----

   ;; Perplexity: no tool calling, returns citations + search_results
   :perplexity         {:api-url                  "https://api.perplexity.ai/chat/completions"
                        :api-key-env              "PERPLEXITY_API_KEY"
                        :default-model            "sonar"
                        :tool-incompatible-models :all
                        :response-extras-fn       'hive-agent.llm.openrouter/extract-perplexity-extras}

   ;; Azure OpenAI: api-key header (not Bearer), deployment in URL path,
   ;; api-version query param. Model string at request time = deployment name.
   ;; User must supply :resource and :deployment in params.
   :azure-openai       {:api-url          "https://{resource}.openai.azure.com/openai/deployments/{deployment}/chat/completions"
                        :api-key-env      "AZURE_OPENAI_API_KEY"
                        :default-model    "gpt-5"
                        :auth-header-name "api-key"
                        :auth-scheme      :raw
                        :url-template     {:path-extra "?api-version=2024-10-21"
                                           :vars       #{:resource :deployment}}}

   ;; Gemini OpenAI-compat shim: silently ignores unsupported fields, but
   ;; allowlist avoids wire bloat and makes behavior explicit.
   :gemini-openai-shim {:api-url         "https://generativelanguage.googleapis.com/v1beta/openai/chat/completions"
                        :api-key-env     "GEMINI_API_KEY"
                        :default-model   "gemini-2.5-pro"
                        :field-allowlist #{"model" "messages" "tools" "tool_choice"
                                           "temperature" "max_tokens" "top_p"
                                           "stop" "stream"}}

   ;; Cohere v2: response content is an array of blocks rather than a string;
   ;; full parser is a follow-up task. Entry registers base routing.
   :cohere-v2          {:api-url       "https://api.cohere.com/v2/chat"
                        :api-key-env   "COHERE_API_KEY"
                        :default-model "command-a-03-2025"}

   ;; Novita: /v3/openai path prefix is absorbed by base-URL override.
   :novita             {:api-url       "https://api.novita.ai/v3/openai/chat/completions"
                        :api-key-env   "NOVITA_API_KEY"
                        :default-model "deepseek/deepseek-v3"}

   :baseten            {:api-url       "https://inference.baseten.co/v1/chat/completions"
                        :api-key-env   "BASETEN_API_KEY"
                        :default-model "llama-4-maverick"}

   ;; Runpod: per-endpoint URL. User supplies :endpoint_id at request time.
   :runpod             {:api-url       "https://api.runpod.ai/v2/{endpoint_id}/openai/v1/chat/completions"
                        :api-key-env   "RUNPOD_API_KEY"
                        :default-model "llama-3.3-70b"
                        :url-template  {:path-extra ""
                                        :vars       #{:endpoint_id}}}})

(def default-provider
  "The provider a request falls back to when it names none. Legacy behaviour."
  :openrouter)

;; =============================================================================
;; Predicates over one entry
;; =============================================================================

(defn keyless?
  "True when the entry needs no credential at all (ollama-compat and friends)."
  [entry]
  (nil? (:api-key-env entry)))

(defn dispatch-routed?
  "True when the entry names its own client instead of an OpenAI-compatible
   endpoint. Such an entry does not belong to this registry."
  [entry]
  (boolean (and (map? entry) (:dispatch entry))))

(defn templated-url?
  "True when the entry's URL carries request-specific segments to interpolate."
  [entry]
  (boolean (some-> entry :url-template :path-extra)))

(defn tool-incompatible?
  "True when this entry refuses function tools for `model` — either wholesale
   (:all) or for that model specifically."
  [entry model]
  (let [decl (:tool-incompatible-models entry)]
    (boolean (or (= :all decl)
                 (and (coll? decl) (some #{model} decl))))))

(defn anthropic-family?
  "True when `model` names an Anthropic model, however the gateway spells it:
   `anthropic/claude-opus-4-7` on OpenRouter, `claude-opus-4-7` bare."
  [model]
  (boolean (and (string? model)
                (or (re-find #"^anthropic/" model)
                    (re-find #"claude" model)))))

(defn cache-control-style
  "Which prompt-cache dialect this entry speaks for `model`, or nil.

   `:anthropic-style` means the gateway passes a `cache_control` block marker
   through to an Anthropic model, so hive-agent must place the breakpoints
   itself. Every other provider answers nil and its body is left untouched:
   a provider that caches implicitly (Gemini) or automatically (DeepSeek)
   needs no marker, and a strict OpenAI-shaped endpoint rejects the field."
  [entry model]
  (when (and (= :anthropic-style (:cache-control entry))
             (anthropic-family? model))
    :anthropic-style))
