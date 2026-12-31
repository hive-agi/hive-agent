# LLM Provider Compatibility Matrix

Research snapshot: 2026-04-15. Target: `hive-agent.llm.openrouter` (multi-provider OpenAI-compat HTTP client) + `hive-agent.llm.anthropic` (custom Anthropic protocol).

Three tiers classify implementation effort:

- **Tier A** — drop-in: one `provider-registry` entry, zero code changes.
- **Tier B** — OpenAI-compat with quirks: minor shim (header swap, URL template, field filter, tool-format tweak).
- **Tier C** — custom protocol: dedicated provider class (request body, auth, streaming all differ).

Current hive-agent supports 7 Tier-A entries (openrouter, venice, groq, together, fireworks, openai, ollama-compat) plus anthropic (Tier C, via `hive-agent.llm.anthropic`).

---

## Tier A — Drop-in OpenAI-compat (add registry entry, ship)

| Provider | Base URL | Auth | Notable models | Status |
|---|---|---|---|---|
| **OpenRouter** | `https://openrouter.ai/api/v1` | Bearer + optional `HTTP-Referer`/`X-Title` | all major — meta-router | ✅ current |
| **Venice** | `https://api.venice.ai/api/v1` | Bearer | `qwen3-coder-480b-a35b-instruct`, `venice-uncensored` | ✅ current (see Tier-B note on per-model tool filter) |
| **Groq** | `https://api.groq.com/openai/v1` | Bearer | `llama-3.3-70b-versatile`, `llama-4-maverick-17b-128e`, `kimi-k2-instruct`, `qwen-3-32b` | ✅ registered |
| **Together** | `https://api.together.xyz/v1` | Bearer | `meta-llama/Llama-4-Maverick-17B-128E-Instruct-FP8`, `deepseek-ai/DeepSeek-V3`, `Qwen/Qwen2.5-72B-Instruct-Turbo` | ✅ registered |
| **Fireworks** | `https://api.fireworks.ai/inference/v1` | Bearer | `accounts/fireworks/models/llama-v3p3-70b-instruct`, `.../deepseek-v3`, `.../qwen2p5-coder-32b-instruct` | ✅ registered |
| **OpenAI** | `https://api.openai.com/v1` | Bearer | `gpt-5`, `gpt-5-mini`, `gpt-5-nano`, `gpt-5-codex` | ✅ registered |
| **Ollama-compat** | `http://localhost:11434/v1` | — | local: `devstral:24b`, `qwen3-coder:30b` | ✅ registered |
| **DeepSeek direct** | `https://api.deepseek.com/v1` | Bearer | `deepseek-chat` (V3.2), `deepseek-reasoner` (R1) | ➕ ADD. Response includes extra `reasoning_content` field on R1 — harmless. |
| **xAI Grok** | `https://api.x.ai/v1` | Bearer | `grok-4`, `grok-4-fast`, `grok-code-fast-1` | ➕ ADD. Full parity, no quirks. |
| **Moonshot Kimi direct** | `https://api.moonshot.ai/v1` (global) or `https://api.moonshot.cn/v1` (CN) | Bearer | `kimi-k2-0905-preview`, `kimi-k2-turbo-preview`, `moonshot-v1-128k` | ➕ ADD. Full parity. |
| **Z.ai GLM (intl)** | `https://api.z.ai/api/paas/v4` | Bearer | `glm-4.6`, `glm-4.5`, `glm-4.5-air` | ➕ ADD. BigModel (CN) variant uses JWT auth — separate entry. |
| **NVIDIA NIM** | `https://integrate.api.nvidia.com/v1` | Bearer `nvapi-…` | `meta/llama-3.3-70b-instruct`, `qwen/qwen3-coder-480b`, `deepseek-ai/deepseek-v3.1` | ➕ ADD. |
| **Alibaba DashScope (Qwen)** | `https://dashscope-intl.aliyuncs.com/compatible-mode/v1` (intl) or `https://dashscope.aliyuncs.com/compatible-mode/v1` (CN) | Bearer | `qwen3-max`, `qwen3-coder-plus`, `qwen3-235b-a22b` | ➕ ADD. Use the `compatible-mode/v1` path only — the native DashScope API is not OpenAI-shaped. |
| **DeepInfra** | `https://api.deepinfra.com/v1/openai` | Bearer | `meta-llama/Meta-Llama-3.3-70B-Instruct`, `deepseek-ai/DeepSeek-V3`, `Qwen/Qwen2.5-72B-Instruct`, `mistralai/Mixtral-8x22B-Instruct-v0.1` | ➕ ADD. |
| **Cerebras** | `https://api.cerebras.ai/v1` | Bearer | `llama-3.3-70b`, `llama-4-maverick-17b-128e`, `qwen-3-32b`, `deepseek-r1-distill-llama-70b` | ➕ ADD. No `n>1`, no `logprobs`. Very fast (LPU). |
| **Hyperbolic** | `https://api.hyperbolic.xyz/v1` | Bearer | `meta-llama/Meta-Llama-3.1-405B-Instruct`, `deepseek-ai/DeepSeek-V3`, `Qwen/Qwen2.5-Coder-32B-Instruct` | ➕ ADD. Tool calling partial — Llama/Qwen only. |
| **Lepton** | `https://api.lepton.ai/v1` | Bearer | `llama3-1-405b`, `mixtral-8x22b`, `qwen2-5-coder-32b` | ➕ ADD. (Per-deployment subdomain also supported but not needed for public catalog.) |
| **Friendli** | `https://api.friendli.ai/serverless/v1` | Bearer `FRIENDLI_TOKEN` | `meta-llama-3.3-70b-instruct`, `llama-4-maverick`, `deepseek-v3` | ➕ ADD. |
| **SambaNova** | `https://api.sambanova.ai/v1` | Bearer | `Meta-Llama-3.3-70B-Instruct`, `Llama-4-Maverick-17B-128E-Instruct`, `DeepSeek-R1`, `Qwen2.5-72B-Instruct` | ➕ ADD. Generous free tier. |
| **Mistral La Plateforme** | `https://api.mistral.ai/v1` | Bearer | `mistral-large-latest`, `codestral-latest`, `ministral-8b-latest`, `pixtral-large-latest` | ➕ ADD (Tier A with strict-field note — see Tier B). |
| **Mistral Codestral** | `https://codestral.mistral.ai/v1` | Bearer | `codestral-latest` | ➕ ADD as separate entry (different base). Supports FIM at `/v1/fim/completions`. |
| **AI21 Jamba** | `https://api.ai21.com/studio/v1` | Bearer | `jamba-large-1.7`, `jamba-mini-1.7` | ➕ ADD. Path prefix `/studio/v1` not `/v1` — covered by base-URL override. |
| **Lambda Labs** | `https://api.lambda.ai/v1` | Bearer | `llama3.3-70b-instruct-fp8`, `llama3.1-405b-instruct-fp8`, `deepseek-v3-0324`, `qwen25-coder-32b-instruct` | ➕ ADD. Tool calling Llama-only. |
| **Azure OpenAI (simple)** | `https://{resource}.openai.azure.com/openai/deployments/{deployment}` + `?api-version=2024-10-21` | `api-key` header | `gpt-5` (per deployment) | ➕ ADD with URL template. Header is `api-key`, not `Authorization: Bearer`. See Tier B note. |

Tier-A implementation path: extend `hive-agent.llm.openrouter/provider-registry` with the new entries. Each needs `:api-url`, `:api-key-env`, `:default-model`, optionally `:extra-headers`. For entries already on current registry, no-op.

---

## Tier B — OpenAI-compat with quirks (needs shim)

| Provider | Quirk | Shim |
|---|---|---|
| **Venice** (per-model) | `venice-uncensored` rejects `type: "function"` tools — Zod wants `web_search`/`x_search`. `qwen3-coder-480b-a35b-instruct` accepts standard function tools. | Per-model tool-schema filter: if model == `venice-uncensored`, drop `tools` field or omit. Already empirically verified. |
| **Gemini AI Studio OpenAI-shim** (`https://generativelanguage.googleapis.com/v1beta/openai/`) | Bearer. Fields silently ignored: `logprobs`, `presence_penalty`, `frequency_penalty`, `logit_bias`. `system` messages collapsed into one. `response_format` partial. | Field allowlist before POST. Otherwise registry entry + note. |
| **Mistral** | Strict schema — rejects unknown fields like Venice. `tool_choice: "any"` accepted instead of `"required"`. Some models require `tool_call_id` exactly 9 chars. | Field allowlist. Consider sending `tool_choice` as-is and letting caller set `"any"` vs `"required"`. |
| **Cohere v2** | Base path is `/v2/chat`, not `/v1/chat/completions`. `messages` array similar to OpenAI but response `message.content` is an array of content blocks, not a string. Streaming is event-typed SSE (`event: message-start`, `content-delta`, etc.). | Custom URL template + response parser. Borderline Tier C; put in Tier B because tool schema and request body are close to OpenAI. |
| **Azure OpenAI** | URL template: `{resource}.openai.azure.com/openai/deployments/{deployment}/chat/completions?api-version=...`. Auth header is `api-key: <key>`, not `Bearer`. Deployment name goes in URL path, NOT the `model` body field. | URL template + auth-header-name override + `:path-extra ?api-version=...` in registry. Simplest Tier B. |
| **Perplexity Sonar** | No function/tool calling (search is implicit). Returns `citations` array outside OpenAI schema. Supports `search_domain_filter`, `search_recency_filter`. Messages must strictly alternate user/assistant. | If `:provider :perplexity`, drop `:tools`. Expose `citations` in response extras. |
| **Novita** | Path prefix `/v3/openai`, not `/v1`. Some models silently drop `tools`. | Base-URL override only. Per-model capability flag optional. |
| **Baseten Model APIs** | Bearer. Newer Model APIs at `https://inference.baseten.co/v1`; older Truss deploys use `Api-Key <key>` header with `/predict` path. Truss is Tier C. Model APIs is Tier A+. | Use Model APIs base. |
| **Runpod Serverless (vLLM)** | Base: `https://api.runpod.ai/v2/<endpoint-id>/openai/v1`. Endpoint ID baked into URL. Non-vLLM workers expose `/run` async protocol (Tier C). | URL template with `<endpoint-id>` placeholder passed via registry config. |

Implementation path: extend `provider-registry` schema with optional fields `{:field-allowlist :auth-header :url-template :tool-filter-fn :response-extras-extractor}`. Evaluate lazily in `openrouter/build-request-body` + `build-headers`.

---

## Tier C — Custom protocol (dedicated provider class)

| Provider | Reason for Tier C | Current status |
|---|---|---|
| **Anthropic direct** | Path `/v1/messages`. Auth: `x-api-key` + `anthropic-version` headers. Body differs: `system` top-level, content blocks as arrays, `tools` with `input_schema` (no `function` wrapper). Custom SSE events (`message_start`, `content_block_delta`, `message_delta`, `message_stop`). Supports prompt caching, extended thinking, fine-grained tools. | ✅ `hive-agent.llm.anthropic` exists. Fixed AuthType ADT earlier this session. |
| **Google Vertex AI** | Auth: GCP OAuth2 Bearer minted from service-account JWT. Regional URL template. Native path uses `:generateContent` with `contents` shape. OpenAI-compat shim exists at `.../openapi/chat/completions` for Gemini + select Model Garden, but auth is still SA-signed. | Not implemented. Priority: medium — useful for Gemini-in-Vertex + Claude-on-Vertex enterprise users. |
| **AWS Bedrock** | AWS SigV4 request signing. Unified Converse API with custom body shape (`messages: [{role, content: [{text\|toolUse\|toolResult}]}]`, `inferenceConfig`, `toolConfig: {tools: [{toolSpec}]}`). Streaming is `application/vnd.amazon.eventstream` binary frames, not SSE. | Not implemented. Priority: medium — unlocks Claude/Llama/Mistral/Nova in AWS orgs. |
| **Replicate** | `/v1/predictions` async — POST creates job, poll `GET /v1/predictions/{id}`. No OpenAI shape. Tool calling per model-specific input schema. | Not implemented. Priority: low — mostly used for image/video models. A limited OpenAI proxy exists at `https://openai-proxy.replicate.com/v1` for a few LLMs; could add as Tier A instead. |
| **Gemini AI Studio native** | `/v1beta/models/{model}:generateContent`. Request body `{contents, tools, systemInstruction}` differs completely. | Use the OpenAI shim (Tier B) instead — strictly easier and adequate. |
| **Cohere v1** (`/v1/chat`) | Dead-end legacy; v2 adopted OpenAI-ish shape. | Skip entirely. Use v2 (Tier B). |

Dead providers (do not integrate):
- **OctoAI** — shut down Oct 31 2024 after NVIDIA acquisition.
- **AnyScale Endpoints** — shut down Jan 2024.

---

## Special cases

### Venice per-model tool-schema workaround
`venice-uncensored` rejects function-tools with a ZodError: `Invalid enum value. Expected 'web_search' | 'x_search'`. Other Venice models (e.g. `qwen3-coder-480b-a35b-instruct`) accept standard function tools. The bug isn't in Venice's function-calling support — it's that `venice-uncensored` is categorized as a chat-only model in their tool schema.

**Solution**: per-model `:tool-capable?` flag in registry; or at minimum a `:tool-incompatible-models` set. If caller requests tools on an incompatible model, drop `:tools` before POST with a warning.

### OpenRouter model catalog as a routing optimization
OpenRouter already fronts most Tier-A providers (openai, anthropic, google, deepseek, xai, moonshot, meta/llama, qwen, mistral). Adding the DIRECT providers makes sense for:
1. Lower latency (one fewer hop).
2. Different pricing tiers.
3. Features OpenRouter strips (Anthropic prompt caching, extended thinking, Gemini 2M context).

For 95% of lings, OpenRouter alone is sufficient. Direct providers are a power-user option.

### Anthropic-on-Vertex / Anthropic-on-Bedrock body-schema reuse
Both Vertex and Bedrock carry Anthropic's native schema inside their respective transports. A shared `anthropic-body-codec` reduces duplication — build once, use in:
- `hive-agent.llm.anthropic` (direct)
- `hive-agent.llm.vertex-anthropic` (Vertex transport)
- `hive-agent.llm.bedrock-anthropic` (Bedrock SigV4 transport)

---

## Model catalog (early 2026)

Grouped by tier of capability, with canonical ids (OpenRouter-style where applicable), hosting providers, tool-calling quality, context window, price tier.

### Frontier (premium reasoning/coding)

| Model | Canonical ID | Providers | Tool | Ctx | Price |
|---|---|---|---|---|---|
| Claude Opus 4.5 | `anthropic/claude-opus-4-5` | Anthropic, OpenRouter, Bedrock, Vertex | Excellent | 200K (1M beta) | $$$$ |
| Claude Sonnet 4.5 | `anthropic/claude-sonnet-4-5` | Anthropic, OpenRouter, Bedrock, Vertex | Excellent | 200K (1M beta) | $$$ |
| Claude Haiku 4.5 | `anthropic/claude-haiku-4-5` | Anthropic, OpenRouter, Bedrock | Excellent | 200K | $$ |
| GPT-5 | `openai/gpt-5` | OpenAI, OpenRouter, Azure | Excellent | ~400K | $$$$ |
| GPT-5 Codex | `openai/gpt-5-codex` | OpenAI, OpenRouter | Excellent | ~400K | $$$$ |
| Grok 4 | `x-ai/grok-4` | xAI, OpenRouter | Good | 256K | $$$ |
| Grok 4 Fast | `x-ai/grok-4-fast` | xAI, OpenRouter | Good | 2M | $$ |
| Gemini 2.5 Pro | `google/gemini-2.5-pro` | Google, Vertex, OpenRouter | Excellent | 2M | $$$ |
| Gemini 2.5 Flash | `google/gemini-2.5-flash` | Google, Vertex, OpenRouter | Excellent | 1M | $ |
| DeepSeek V3.2 | `deepseek/deepseek-v3.2` | DeepSeek, OpenRouter, Fireworks, Together | Good | 128K | $ |
| DeepSeek R1 | `deepseek/deepseek-r1` | DeepSeek, OpenRouter, Fireworks, Together, Groq | Flaky in think-mode | 128K | $ |

### Strong mid-tier (production workhorses)

| Model | Canonical ID | Providers | Tool | Ctx | Price |
|---|---|---|---|---|---|
| Qwen3 235B A22B Instruct | `qwen/qwen3-235b-a22b-instruct` | Alibaba, OpenRouter, Together, Fireworks | Good | 256K | $ |
| Qwen3 Coder 480B | `qwen/qwen3-coder` | Alibaba, OpenRouter, Fireworks | Excellent | 256K | $$ |
| Kimi K2 | `moonshotai/kimi-k2` | Moonshot, OpenRouter, Groq, Together | Excellent | 128K-256K | $ |
| Kimi K2.5 Turbo | `moonshotai/kimi-k2-turbo-preview` | Moonshot, OpenRouter, Groq | Excellent | 256K | $$ |
| GLM 4.6 | `z-ai/glm-4.6` | Z.ai, OpenRouter | Good | 200K | $ |
| GLM 4.5 Air | `z-ai/glm-4.5-air` | Z.ai, OpenRouter | Good | 128K | $ |
| MiniMax M2 | `minimax/minimax-m2` | MiniMax, OpenRouter | Good | 200K+ | $ |
| Llama 3.3 70B | `meta-llama/llama-3.3-70b-instruct` | Meta, Groq, Together, Fireworks, OpenRouter, SambaNova, Cerebras | Good | 128K | $ |
| Llama 4 Maverick | `meta-llama/llama-4-maverick` | Meta, Groq, Together, OpenRouter, Cerebras, Fireworks | Good | 1M | $$ |
| Llama 4 Scout | `meta-llama/llama-4-scout` | Meta, Groq, Together | Good | 10M (announced) | $ |
| Mistral Large 2 | `mistralai/mistral-large-2411` | Mistral, OpenRouter, Azure | Excellent | 128K | $$ |
| Codestral 25.xx | `mistralai/codestral-latest` | Mistral, OpenRouter | Good | 256K | $ |

### Small efficient (tool-using ling workhorses)

| Model | Canonical ID | Providers | Tool | Ctx | Price |
|---|---|---|---|---|---|
| GPT-5 Mini | `openai/gpt-5-mini` | OpenAI, OpenRouter, Azure | Excellent | 400K | $ |
| GPT-5 Nano | `openai/gpt-5-nano` | OpenAI, OpenRouter | Good | 400K | ¢ |
| Claude Haiku 4.5 | `anthropic/claude-haiku-4-5` | Anthropic, OpenRouter, Bedrock | Excellent | 200K | $ |
| Gemini 2.5 Flash Lite | `google/gemini-2.5-flash-lite` | Google, Vertex, OpenRouter | Good | 1M | ¢ |
| Mistral Small 3.2 | `mistralai/mistral-small-3.2-24b-instruct` | Mistral, OpenRouter, local | Good | 128K | $ |
| Ministral 8B | `mistralai/ministral-8b` | Mistral, OpenRouter | Good | 128K | ¢ |

### Open-weights coders (local ollama/vLLM)

| Model | Ollama ID | Tool | Ctx | Notes |
|---|---|---|---|---|
| Devstral Small 2507 | `devstral:24b` | Good | 128K | Mistral agentic coder |
| Qwen3 Coder 30B A3B | `qwen3-coder:30b` | Excellent | 256K | Sweet spot for local |
| Qwen3 Coder 480B A35B | `qwen3-coder:480b` | Excellent | 256K | Frontier; heavy |
| Qwen2.5 Coder 32B | `qwen2.5-coder:32b` | Good | 128K | Stable fallback |
| DeepSeek Coder V2 Lite | `deepseek-coder-v2:16b` | Good | 128K | MoE ~2.4B active |

---

## Function-calling hazard list

Never spawn tool-using lings on these:

- **Gemma 3** (any size) — no first-class tool schema, JSON convention drifts.
- **DeepSeek R1 in think-mode** — emits tool calls inside `<think>` block, parsers fail. Use DeepSeek V3.2 for tool lings.
- **Llama 3.2 3B** — hallucinates argument shapes under load.
- **Qwen3 thinking SKUs** — prefer the `instruct`/non-thinking variant.
- **`venice-uncensored`** — Venice categorizes as chat-only; rejects function tools with ZodError.
- **Any base (non-Instruct) model** — ever.
- **Grok 2 / Grok 3** — superseded; tool calling inferior to Grok 4.

---

## Routing guidance for ling spawner

- **Lowest latency agentic loop**: Groq (Kimi K2, Llama 3.3 70B, Llama 4) or Cerebras.
- **Best long-context ling**: Gemini 2.5 Pro (2M) or Claude Sonnet 4.5 (1M beta).
- **Cheapest reliable tool-calling ling**: `openai/gpt-5-nano`, `google/gemini-2.5-flash-lite`, `mistralai/ministral-8b`.
- **Best local ling**: `qwen3-coder:30b` via Ollama.
- **Highest ceiling single ling**: `anthropic/claude-opus-4-5` or `openai/gpt-5-codex`.
- **Best default ling**: `moonshotai/kimi-k2` via Groq for speed, or `deepseek/deepseek-chat` via OpenRouter for breadth.

---

## Implementation roadmap

### Phase 1 — Tier A expansion (small effort, big reach)
Extend `hive-agent.llm.openrouter/provider-registry` with 13 new entries: deepseek-direct, xai, moonshot, zai, nvidia, alibaba, deepinfra, cerebras, hyperbolic, lepton, friendli, sambanova, ai21, lambda. All pure config. Publish colon-prefix docs (`deepseek:deepseek-chat`, `groq:kimi-k2-instruct`, etc.). Update `hive-mcp.tools.consolidated.agent` spawn schema enum.

### Phase 2 — Tier B shim layer
Extend registry schema with optional quirk fields:
```clojure
{:api-url _ :api-key-env _ :default-model _
 :auth-header-name "Authorization" ;; or "api-key" for Azure
 :auth-scheme :bearer ;; or :raw / :api-key
 :url-template nil ;; for Azure :deployment, Runpod :endpoint-id
 :field-allowlist nil ;; for Mistral/Gemini strict-mode
 :tool-incompatible-models #{} ;; Venice per-model
 :response-extras-fn nil ;; for Perplexity :citations
}
```
Implementation: ~150 lines in `openrouter.clj`. Covers Azure, Perplexity, Mistral strict, Venice per-model, Novita, Baseten, Cerebras quirks, Runpod vLLM.

### Phase 3 — Tier C dedicated classes
Priority order:
1. **Gemini native** — useful for 2M context + Google AI Studio free tier. Use OpenAI shim first (Tier B), native only if shim loses features.
2. **Vertex AI** — enterprise GCP users. Requires google-auth-library-java dep.
3. **Bedrock** — enterprise AWS users. Requires aws-sdk-java or manual SigV4. Shared `anthropic-body-codec` with `hive-agent.llm.anthropic` pays off here.
4. **Replicate** — skip unless user explicitly asks. Use their OpenAI-compat shim for LLMs if needed.

### Phase 4 — Gemini + Anthropic-body codec unification
Factor `anthropic-body-codec` out of `hive-agent.llm.anthropic` so Bedrock + Vertex can reuse. Same for `gemini-body-codec` if Vertex native is added.

---

## Sources

Research agents (2026-04-15) based on knowledge cutoff 2025-05 + well-established early-2026 releases. Verification pending against live provider docs. Known unchecked: exact Q1 2026 model ids for Gemini 3, Grok 4 variants, DeepSeek V3.2 subpoints.
