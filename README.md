<img src="doc/art/agent-banner.png" width="100%" alt="hive-agent: a bee in the loop of its tools, with smaller bees around it">

# hive-agent

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-agent.svg)](https://clojars.org/io.github.hive-agi/hive-agent)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-agent)](https://cljdoc.org/d/io.github.hive-agi/hive-agent/CURRENT)
[![CI](https://github.com/hive-agi/hive-agent/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-agent/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

Provider-agnostic, headless **agentic-loop runtime** for the hive ecosystem — the
engine behind *lings* (agentic-loop instances).
[hive-mcp](https://github.com/hive-agi/hive-mcp) defines the protocols and thin
stubs, hive-agent supplies the implementations, and the two meet at runtime
through `requiring-resolve`. hive-agent has no `-main`; it is consumed as a
library.

## Install

```clojure
io.github.hive-agi/hive-agent {:mvn/version "1.1.1"}
```

## Public contract

```clojure
(hive-agent.loop.core/run-agent
  {:task "…" :provider :hive-agent :model "…" :max-turns 50})
;; => {:result … :turns … :tool-calls-made … :kg-path … :kg-stats …
;;     :aborted? … :transcript-path … :cost … :sidechain …}
```

The loop keeps raw message history by default. Per-turn KG compression is
opt-in (`:kg-compress? true`, `:context-strategy "kg"`, or
`AGENT_KG_COMPRESS=true`); it lost to raw history in every measured arm.

## Run a loop offline (no auth, no network)

The bb-ling kernel drives a headless loop against any
`(fn [ctx state] response-map)`, where `response-map` is
`{:content "…"}` (final answer) or `{:tool_calls [...]}` (continue):

```clojure
(require '[hive-agent.loop.bb-ling :as bl]
         '[hive-agent.loop.bb-provider :as bp])

;; hand-rolled provider
(bl/run-bb-ling {:task "compute 2+2" :max-turns 5
                 :llm-fn (fn [_ctx state] {:content "done: 4"})})
;; => {:adt/variant :outcome/completed :turns 1 :result "done: 4"}

;; echo stub provider (script is a vector of response-maps)
(bl/run-bb-ling {:task "hi" :max-turns 3
                 :llm-fn (bp/provider->llm-fn (bp/->echo [{:content "hi"}])
                                              {:model "echo"})})
```

`run-bb-ling` returns a `LoopOutcome` ADT (`:outcome/completed | :aborted |
:error | :max-turns | :constraint-hit | :repeat-break`); use
`hive-agent.loop.outcomes/outcome->result-map` for the legacy result shape.

## Build / test

```
clojure -M:test      # run the full suite (kaocha)
clojure -X:test      # same, via :exec-fn
bb test              # babashka task wrapper
```

Test config lives in `tests.edn`. The suite is hermetic — providers/IO are
stubbed. The only live-provider e2e test is gated behind
`HIVE_E2E_ANTHROPIC=true` and is skipped by default.

## Sandboxed tools

A headless ling's loop and API key stay in the coordinator; with a sandbox,
its tool calls cross into a bubblewrap boundary instead of running in the
coordinator JVM.

| tool | unsandboxed | sandboxed |
|------|-------------|-----------|
| `bash`, `grep` | host process, any directory | bwrap: no network, host home replaced by an empty tmpfs, clean env, cwd below the root, wall timeout |
| `clojure_eval` | `eval` in the coordinator JVM | `cljw` inside bwrap, `CLJW_FS_ROOT` jail, time and heap budget |
| `read_file`, `glob_files` | any path | below the root (symlinks resolved) or a `:sandbox/read-only` path |
| `file_write` | any path | below the root |
| delegated host tools | executed | refused unless in `:sandbox/allow-tools` (default `#{"todo_write"}`) |

Inside, the only writable tree is the root (the spawn's cwd), plus a
worktree's git common dir with its `config` and `hooks` bound read-only, so a
ling can commit but cannot plant code the host runs later. System trees,
`/home/linuxbrew`, and `~/.m2/repository`, `~/.gitlibs`, `~/.deps.clj`,
`~/.clojure` are read-only; `~/.m2/settings.xml`, `~/.ssh`,
`~/.password-store` and `/run` (docker.sock) do not exist.

Turning it on, from strongest to weakest:

```clojure
;; a spawn (hive-mcp swarm spawn: sandbox true|false), or a spawn opts map
{:sandbox {:sandbox/allow-tools ["todo_write" "memory"] :sandbox/network :none}}

;; the host default for every headless spawn that does not say
;; ~/.config/hive-mcp/config.edn
{:services {:agent {:sandbox true}}}
```

`HIVE_AGENT_SANDBOX=1` is the env fallback. A spawn's own `false` beats the
default. A sandboxed spawn with no absolute cwd is refused, and a host where
bwrap does not work returns tool errors: a sandboxed agent never runs
unconfined. The policy is pure data (`hive-agent.sandbox.policy`); the OS
adapter implements `hive-agent.sandbox.port/ISandbox`, so another runtime is
another implementation. `test/hive_agent/sandbox/bwrap_test.clj` runs the real
boundary.

### Worker pods

`:sandbox/backend :k8s` runs `bash`, `grep` and `clojure_eval` in a Kubernetes
pod instead of bwrap, one pod per run, created by the first call and deleted
when the run ends. The coordinator and the pod must share the workspace, at the
same path, through a persistent volume claim:

```clojure
{:services
 {:agent
  {:sandbox
   {:sandbox/backend :k8s
    :sandbox/backend-opts
    {:namespace "hive-workers" :image "registry/toolchain@sha256:..."
     :cpu "2" :memory "3Gi" :user 1000 :group 1000 :ttl-ms 7200000
     :volumes [{:claim "hive-workspace" :path "/srv/work"}]
     :mounts  [{:claim "hive-workspace" :sub-path ".cache/m2"
                :mount-path "/srv/cache/m2" :read-only? true}]
     :scratch [{:mount-path "/tmp" :size "4Gi"}]}}}}}
```

The options are the worker spec of `hive-system.remote.k8s-job`, plus
`:volumes` (which claim holds which tree). The pod mounts the policy's own
paths and nothing else of the volume. `:sandbox/network` becomes the pod label
`hive-agent/network` (`none` or `host`); it confines nothing until the
namespace has network policies that select on it. A pod that cannot start
refuses the call; nothing falls back to bwrap or to the coordinator. A spawn
that says `true`, or names no backend, uses the host's configured backend.

## Dependencies

`deps.edn` pins every dependency by its Maven version.
Machine-local overrides (sibling `:local/root` checkouts) live in
`local.deps.edn`, which is **not committed** — pass it with
`clj -Sdeps "$(cat local.deps.edn)"`.

## Module map

Organized into DDD bounded contexts, decomposed by CPPB
(Collect → Promote → Pipeline → Boundary; effects only at the Boundary).

| Area | Namespace(s) | Status |
|---|---|---|
| Agentic loop kernel | `loop.bb-ling`, `loop.bb-agentic`, `loop.bb-provider`, `loop.core` | **shipped** |
| LLM provider layer | `llm.protocol` (`ILLMProvider`), `llm.router` (`LLMRouter`), `llm.anthropic`, `llm.openai-compat`, `llm.openrouter`, `llm.bedrock`, `llm.vertex`, `llm.errors` | **shipped** |
| Request FSM / retry | `llm.request-fsm`, `llm.retry`, `llm.resilience` | **shipped** |
| Auth | `auth.oauth`, `auth.credential-store` | **shipped** |
| Per-agent KG | `kg.*`, `compression.*` (KG-Compression FSM) | **shipped** |
| Events | `events.*` (re-frame-style dispatch + interceptors) | **shipped** |
| Lifecycle / IAddon | `addon`, `init`, `lifecycle.*` | **shipped** |
| Swarm capability ports | `ports.*` (`Broker`, `Claimer`, `Executor`, `Judge`, `Merger`, `Reporter`, `Spawner`) | **scaffolding** — protocol-only, no production implementer (T1) |
| CRDT substrate | `crdts.*` (`cdvcs`, `gset`, `lwwr`, `ormap`, `presence`, `transport`) | **stub** — replikativ integration pending (T7) |

The single central abstraction is `ILLMProvider` (2 methods); providers are
multiplexed by `LLMRouter` and adding one is a single registry entry. The loop
is a two-axis composition: a pure bb-runtime kernel (`run-bb-ling`) crossed with
any `ILLMProvider` via `bb-provider`, wrapped as hive-mcp's `IAgenticLoop` by
`bb-agentic` and adapted to `IHeadlessBackend` by `headless-adapter`. All wiring is driven by
`hive-agent.addon/HiveAgentAddon` `initialize!` / `shutdown!`.

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.
