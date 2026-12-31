# Model reasoning

`hive-agent.llm.reasoning` owns model reasoning for every wire, the way
`hive-agent.llm.cache` owns prompt caching. An assistant message keeps two keys:

- `:reasoning`: readable reasoning text, for display only
- `:reasoning_details`: the replayable blocks, in the order the model produced
  them, each tagged with the `:format` of the wire it came from

Each wire replays only blocks in its own format, so a history that crosses
providers never sends one vendor's reasoning to another.

## What goes back, per wire

| Wire | Read from the response | Sent back |
|---|---|---|
| Anthropic (API key or Claude OAuth) | `thinking` / `redacted_thinking` blocks, streamed or not | the blocks, signed and unmodified, in their original place among the `tool_use` blocks |
| ChatGPT subscription (Responses) | `reasoning` output items, captured at `output_item.done` | the items, with `encrypted_content`, ahead of the output they preceded |
| OpenRouter | `reasoning` and `reasoning_details` | both, whole and in order |
| Moonshot / Kimi | `reasoning_content` | `reasoning_content` on every assistant message |
| any other OpenAI-compatible provider | whatever it returns | nothing: the keys are stripped so a strict provider does not reject them |

## Operator knobs

By default no reasoning option is sent, and each vendor's default applies
(Claude 5.x thinks with display `omitted`; ChatGPT gets `summary: auto`). To
choose, set per wire in `config.edn`:

```clojure
{:services {:agent {:reasoning {:anthropic     {:effort :high :display :summarized}
                                :responses     {:effort :medium}
                                :openai-compat {:effort :high}}}}}
```

A request's own `:reasoning` wins over the config, and `:reasoning nil` on a
request turns the configured options off for it.

| Wire | Option | Values |
|---|---|---|
| `:anthropic` | `:effort` | `low` `medium` `high` `xhigh` `max` |
| | `:display` | `omitted` `summarized` `updates` (adds beta `thinking-display-updates-2026-08-18`) |
| | `:on-prefix-mismatch` | `error` `drop` (adds beta `thinking-binding-controls-2026-08-01`) |
| `:responses` | `:effort` | `low` `medium` `high` `xhigh` `max` `ultra` |
| | `:summary` | `auto` `concise` `detailed` |
| `:openai-compat` | `:effort` | `minimal` `low` `medium` `high` `xhigh` `max` |

An option or value outside its wire's list is refused with `:reasoning/invalid`
before any request is sent. Values that the wire accepts but a given model does
not (ChatGPT's `ultra` exists only on some models) are refused by the provider.
On OpenRouter `:effort` is sent as `reasoning.effort`; on Moonshot and Kimi as
`reasoning_effort`.

## What was measured live (2026-09-24)

- Claude sonnet-5 thinks on most tool turns with no options set, and on a few
  it does not. The blocks it does return are replayed on the next request.
- `:display :summarized` without an effort often produced no thinking on easy
  turns. With `:effort :high` it thought before each tool call, and the
  summarized blocks replayed signed.
- A ChatGPT response can carry several reasoning items at once, and many turns
  carry none.

Re-run the check with `dev/live_harness.clj`: `drive!` a task on a model, then
`summary` shows per turn what reasoning arrived and what was replayed.
