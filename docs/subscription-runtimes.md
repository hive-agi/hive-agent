# Native subscription runtimes

The native CLI owns login and OAuth refresh. Hive passes tasks through the CLI's
supported transport; it does not export credential values to OpenClaw or Kubernetes.

Current layers:

- `runtime.rpc`: bounded JSONL request/response transport for Codex and Kimi.
- `runtime.event-stream`: bounded JSONL events for Claude.
- `runtime.process`: explicit executable/environment launch policy and an owner
  thread that remains alive through native process exit.
- `runtime.claude`, `runtime.codex`, `runtime.acp`, `runtime.kimi`: provider wire
  operations and restricted launch profiles.
- `runtime.worker/INativeExecution`: a provider executes one task, emits public
  messages synchronously, and stops its producer before returning an outcome.
- `runtime.claude-driver`, `runtime.codex-driver`, `runtime.kimi-driver`:
  implementations of that execution interface. RPC providers share request
  polling and process-exit handling through `runtime.rpc-driver`.
- `runtime.native-control`: the existing submit, observe, await, cancel and cleanup
  protocols backed by transcript-owning workers.
- `runtime.composed`: explicit adapter routing and IAddon extensions
  `:ag/run-control`, `:ag/run-catalog`, `:ag/run-submit`, `:ag/run-observe`,
  and `:ag/run-cancel`. A host-injected `:agent/transcript-reader` contributes
  `:ag/run-transcript`.

The worker uses the existing `loop.transcript.store/ITranscriptStore`. It serializes
writes, closes the writer before publishing a terminal cursor, and rejects late
events. An observation timeout does not resubmit. Cancellation requests stop the
same execution; it does not immediately publish a cancelled outcome. A store-open
or close fault cannot certify a terminal transcript.

`native-control/control` takes an adapter keyword, an `INativeExecution` and a
store factory of `agent-id -> Result<ITranscriptStore>`. Mount the resulting
control under the agent IAddon's `:agent/run-adapters` runtime port. The caller
supplies the transcript identity. Current controls reject resume cursors, limits
and arbitrary options explicitly; `:run/opts` admits only `:persona` and `:model`.

### Model selection

A wave member's `:model` travels through the OAuth backend as
`:run/opts {:model ...}`. A driver implementing `worker/IModelSelection` runs it:
Codex passes it to `thread/start` / `thread/resume`, Kimi sets it with ACP
`session/set_config_option` (`configId "model"`). A driver without that protocol
(Claude today) refuses the submit with `:run/model-unsupported`; a member with no
`:model` runs the profile's default.

Verified live 2026-09-24 on a ChatGPT subscription: `gpt-5.6-terra`,
`gpt-5.6-luna`, `gpt-6-luna`, `gpt-6-sol` (codex 0.156.1), and `kimi-code/k3`
(Kimi Code 2.1.1). An unknown model fails the run; it is not replaced.

### Direct-API subscription OAuth (the ECA approach)

Besides driving a vendor CLI in bwrap, a subscription can be used the way
[ECA](https://github.com/editor-code-assistant/eca) uses it: call the vendor's
HTTP API directly with the OAuth token the vendor's own login produced.

| Provider | Credential (read + refreshed in place) | Endpoint | Identity |
|---|---|---|---|
| `:anthropic` | `~/.claude/.credentials.json` `claudeAiOauth` | `api.anthropic.com/v1/messages` | `Bearer`, `anthropic-beta: oauth-2025-04-20`, system prefix "You are Claude Code, …" |
| `:chatgpt` | `$CODEX_HOME/auth.json` (`codex login`) | `chatgpt.com/backend-api/codex/responses` | `Bearer`, `ChatGPT-Account-ID`, `Originator: codex_cli_rs`, `User-Agent: codex_cli_rs/<ver>` |

Address the ChatGPT provider as `{:provider :chatgpt :model "gpt-6-luna"}` or
`:model "chatgpt:gpt-6-luna"`. The token is refreshed when within 60 s of expiry
(`auth.openai.com/oauth/token`, the codex CLI client id) under an OS lock beside
`auth.json`, and written back preserving every other key, so the codex CLI keeps
working on the same login. Responses Lite models (gpt-5.6-sol/terra/luna,
gpt-6-astra) get the Lite body. Kimi has no direct-API OAuth path; ECA has none
either (API key only).

Verified live 2026-09-24: gpt-6-luna and gpt-5.6-terra replies, a gpt-6-sol
tool-call round trip, streaming, and a forced refresh after which
`codex login status` still reported the ChatGPT login.

### Kimi region

A Kimi Code login is bound to a region, and its OAuth credential slot follows it.
Declare it on the `:kimi` subscription with `:region` — `:mainland-cn` (default,
`*.kimi.com`, slot `oauth/kimi-code`) or `:global` (`*.kimi.ai`, slot
`oauth/kimi-code-env-<sha256 of the endpoint pair, 16 hex>`). Seed the profile
with `(kimi/prepare-profile! mode region)` or `kimi/render-profile`. Validation and
every launch refuse a profile whose slot is not the region's
(`:runtime/kimi-profile-region`).

The operator must supply a durable, exclusively claimed transcript partition.
Process-local identity reservations prevent reuse after cleanup within one control;
they are **not** a durable submission journal and do not protect across restarts or
multiple control instances. Remote submission must use a durable owner/request
claim before provider effects, with fixed project/provider bindings.
`hive-claw.agent-requests` now provides this bridge over the existing receipt
journal, with a separate subscription key space and deterministic transcript
identity. A durable dispatch reservation precedes the function-port call;
ambiguous replies and resumed dispatch reservations cannot replay execution.
The remote authorization/binding layer fixes principal, project and provider
before exposing submission, status and transcript grants.

`runtime.archive/ports` creates a private archive root and supplies a store factory
and reader. An atomic per-agent directory allocation prevents a second writer,
including after reopening the archive. This uses the existing Datalevin store.
Reads validate identity/cursor/limit and reject missing or symlinked partitions.
Archive reopen/readback, duplicate allocation and traversal rejection were
verified with a real database in the isolated REPL.
