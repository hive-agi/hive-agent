# Prompt caching

Every LLM call a ling makes re-sends the whole conversation. What that costs
depends entirely on how much of it the provider can serve from cache, and that
is decided by where `cache_control` markers sit. `hive-agent.llm.cache` is the
one place that decides; the Anthropic codec and the OpenAI-compatible body both
read it.

## The two kinds of breakpoint

| Breakpoint | Written | TTL | Why |
|---|---|---|---|
| tools | once per session | policy `:ttl` | first span of the prefix; a changed tool set invalidates everything after it |
| system head | once per session | policy `:ttl` | preset + task; byte-identical for the whole run, so it survives every rebuild |
| system tail | once per epoch | policy `:ttl` | the KG sections reconstruction rewrites at each boundary |
| tail | every turn | 5m | writes the turn that just happened, so the next call reads it at 0.1x |
| history | every turn | 5m | the previous completed exchange; the prefix the tail marker builds on |

Anthropic accepts at most **4** markers per request (BB-LING-400). The budget is
explicit: `cache/message-budget` reports what the stable prefix left over, and
`cache/mark-messages` never exceeds it. It reads `:system-markers`, what the
system array ACTUALLY carries, rather than assuming one: a split prompt takes
two, and the history breakpoint is what gives way.

## Why the system prompt is split in two

Epoch compression rebuilds the system prompt at every boundary. The preset and
the task never move; the KG status line, the file states, the reasoning chain
and the tool summaries move at every rebuild. In one string the moving part sits
behind the stable part in the same bytes, so a single breakpoint at the end of
the array covers a prefix that differs every epoch, and the whole prompt is
written at 1.25x each time.

`reconstructor/reconstruct-context` therefore emits TWO system messages. The
first carries `:cache/stable` and must stay byte-identical for the life of the
run; the second carries everything the KG rebuilds. The seam survives the hoist
to the Anthropic wire through `:system-texts` on the conversion result, which
keeps each part's stability where the joined `:system` string destroys it.

Per epoch of `T` turns, for a stable head `H` and a volatile tail `V`:

```
before:  1.25 x (H+V)  +  (T-1) x 0.1 x (H+V)
after:   0.1 x H  +  1.25 x V  +  (T-1) x 0.1 x (H+V)
```

The saving is `1.15 x H` per boundary, and it is paid for with one history
breakpoint. It is only collected when the head is still warm at the next
boundary, which for an epoch longer than five minutes means `:ttl :1h`.

Only the stable prefix honours `:ttl`. A rolling marker is superseded on the
next turn, and a 1h entry costs 2x to write against 1.25x for a 5m one, a
premium a marker that lives one turn can never earn back.

## Why the tail marker matters

Before it, the newest marker sat one exchange behind the end of the array. The
newest turn, where tool output lands, so usually the largest single span, was
therefore re-read at **full price on every later call**. With the tail marked,
that span is written once at 1.25x and read at 0.1x from the next turn onward.

Per call, for a turn delta of `D` tokens:

```
before:  0.1 x (prefix)  +  1.25 x D (the turn that just aged in)  +  1.0 x D (the newest turn)
after:   0.1 x (prefix)  +  1.25 x D (the newest turn)
```

## OpenAI-compatible providers

A gateway that fronts an Anthropic model forwards a `cache_control` block
marker unchanged. That is declared per provider, not sniffed:

```clojure
:openrouter {:cache-control :anthropic-style}
```

`pmodel/cache-control-style` answers `:anthropic-style` only for that entry AND
an Anthropic-family model; every other pair is left byte-identical to what it
was before. Without this, an Anthropic model reached through OpenRouter paid
full price for its system prompt on every turn of every loop.

The stable prefix on this wire is the LEADING RUN of system messages, not index 0
alone, and both ends of the run are marked: the head so a rewritten tail cannot
evict it, the tail so it is read rather than re-sent within an epoch. A single
system message marks exactly as it did before.

The TAIL of the array is marked whatever its role, `tool` messages included.
That used to be a caution about an undocumented translation, and the caution
turned out to be wrong: measured against OpenRouter on 2026-09-15, two arms
byte-identical but for the one marker cached 11024 of an 11041-token prompt with
it and 6172 without, so the marker DOES survive and the whole newest turn is
re-read at full price every turn without it. Both twins acted on that
measurement; on this wire the tail takes a breakpoint of its own instead of
waiting for some later user message to cover it, all within the existing
breakpoint budget.

## Operator knobs

```clojure
;; ~/.config/hive-mcp/config.edn
{:services {:agent {:cache-policy {:ttl :1h}}}}   ; or false to disable caching
```

`HIVE_AGENT_CACHE_TTL=1h` does the same thing. Reach for the 1h lifetime when
the loop's tool calls routinely outlast five minutes, a build, a full test
suite, because the stable prefix otherwise expires between turns and is
rewritten at 1.25x each time. `hive-agent.llm.anthropic` adds the
`extended-cache-ttl-2025-04-11` beta only when the policy actually asks for 1h.

A caller may also pass `:cache-policy` on the request params, which wins over
config.

## What invalidates a cached prefix

- **A changed tool set.** Tools are the first span; anything after them
  re-caches. `catalog/delegated-schemas` sorts by name so that only a genuinely
  changed SET, not a different registry iteration order, costs anything.
- **A rewritten history.** Marking never edits content: `compress/prune` stubs
  old tool results as a projection over an append-only history, and epoch
  compression rebuilds at a boundary rather than every turn, for this reason.
  See the measurement in `loop/context_strategy.clj`: a prompt rewritten every
  turn shares no prefix with the last one and cost 3.3x the tokens it saved.

## Measured, not derived

Everything above was arithmetic over a price list until `dev/cache_measure.clj`
drove the shipped provider against the real API and read back the `usage` the
response carries. Re-run it with:

```
cider spawn, project_dir this repo, aliases [dev]
cider eval  (require 'cache-measure) (cache-measure/-main)
```

From a REPL, not a shell `-e`: that is `:guard/dev-ns-not-shell-clojure-eval`,
and a cold JVM per run would also hide the behaviour being measured.

It costs real tokens and needs a live OAuth session, so no test runner reaches
it. Both tables below are one run against `claude-sonnet-4-6`, reported in base
input-token equivalents (`input` + 1.25 x `write` + 0.1 x `read`).

### A marked stable prefix

The same 7.4k-token request, three times:

| | call 1 | call 2 | call 3 | billed |
|---|---|---|---|---|
| `:enable-cache true` | write 7368 | read 7368 | read 7368 | **10698** |
| `:enable-cache false` | input 7375 | input 7375 | input 7375 | **22113** |

51.6% cheaper over three calls. The break-even is the second call: `1.25P`
against `2P`. Past that the ratio walks toward 0.1.

### The tail marker

A conversation gaining one exchange of roughly 1.5k tokens per turn, with the
stable prefix marked in BOTH arms, so the only difference is the tail:

| turn | `{:tail? true}` uncached input | `{:tail? false}` uncached input |
|---|---|---|
| 1 | 3 | 1515 |
| 2 | 3 | 1519 |
| 3 | 3 | 1519 |
| 4 | 3 | 1519 |

19895 against 23620 billed, 15.8% over four turns. The shape matters more than
the percentage: without the tail marker roughly 1500 tokens are billed at full
price on EVERY turn and that column never shrinks, because the newest turn is
the one span a history breakpoint cannot cover. With it, the uncached column is
a rounding error and the same span is instead written once at 1.25x and read at
0.1x forever after. That is the `1.25xD + 1.0xD` becoming `1.25xD` from the
per-call arithmetic above, observed rather than asserted.
