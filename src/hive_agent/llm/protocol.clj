;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.protocol
  "LLM provider protocol for multi-backend support.

   All providers accept and return OpenRouter/OpenAI canonical format:
   - Messages: {:role \"assistant\" :content \"...\" :tool_calls [...]}
   - Tool defs: {:type \"function\" :function {:name :parameters}}
   - Deltas: {:role \"assistant\" :content \"partial...\" :tool_calls [...]}

   Translation to/from wire format (e.g. Anthropic Messages API)
   happens inside each provider implementation.")

(defprotocol ILLMProvider
  (chat-completion [this params]
    "Non-streaming chat completion.

     params keys:
       :messages   — vec of OpenRouter-format messages (required)
       :model      — model id string (required)
       :tools      — vec of OpenRouter-format tool definitions (optional)
       :api-key    — explicit API key override (optional)
       :temperature, :max_tokens, :top_p, :stop — optional

     Returns:
       {:role \"assistant\"
        :content \"...\"
        :tool_calls [{:id \"...\" :type \"function\" :function {:name \"...\" :arguments \"...\"}}]
        :usage {:prompt_tokens N :completion_tokens N :total_tokens N}
        :model \"model-id\"}")

  (chat-completion-stream [this params]
    "Streaming chat completion.

     Same params as chat-completion.

     Returns: core.async channel yielding OpenRouter-format delta chunks:
       {:role \"assistant\" :content \"partial...\"}
       {:role \"assistant\" :tool_calls [...]}
       {:role \"assistant\" :finish_reason \"stop\"}

     Channel closes when stream ends."))
