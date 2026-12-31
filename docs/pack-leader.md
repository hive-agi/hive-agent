# Leading a pack

A lead is a ling that spawns lings of its own, its children. This page says how a
lead plans, claims, spawns, answers, collects and reports. The verbs are commands
of the `swarm`, `memory` and `project` tools.

## 1. Plan

- Work of one step needs no pack. Do it yourself.
- Write the plan as a `type=plan` memory in EDN. Each step has an id, a title, a
  description, `:depends-on` and `:files`.
- `kanban plan-to-kanban plan_id=<memory id>` turns the steps into cards. Today
  the guard refuses it for a ling (rule `guard/ling-no-kanban-create`). Shout the
  plan id to your coordinator, which converts it.

## 2. Claim

- `agent claim-cards task_ids=[..]` claims the cards for you, all or none.
- A refusal names the holder of each refused card and why.
- `take_from_parent=true` takes over cards that your parent holds, only in todo.
- `ok` tells what the last read found. Another agent can still change a card later.

## 3. Spawn

- Start one child per card with `agent spawn`. Pass `parent` (your own id),
  `kanban_task_id`, `cwd` and a `turn_budget`.
- Give each child its own worktree. Two children never write the same file.
- By default a tree is at most 3 levels deep, and a lead has at most 6 live
  children. The host's `config.edn` can change both.
- The host can also limit how many lings work at once. This is off by default.
  When it is on, a spawn may answer QUEUED: it starts by itself, do not repeat it.

## 4. Answer pleas

- A child that needs more turns or minutes sends a plea and keeps working. The
  plea appears on your next hive tool response.
- `ss reply to=<ask-id> message="grant 20"` answers it. Silence is a denial.
- A plea that you do not answer climbs to your own parent.
- `ss leases` shows the live leases: turns used, turns left and open pleas.
- `ss grant to=<child> turns=<n> message=<why>` extends a child before it asks.
  Only an ancestor of the child may do this.

## 5. Collect

- `ss wait` blocks until a child needs you, for at most 100 seconds per call.
  `ss drain` reads what is new without waiting.
- `ss pack` reads all your children at once and consumes nothing. Your children
  are the lings that name you as `parent`. Each is in exactly one group:

| Group | Meaning |
|---|---|
| completed | it finished its task |
| failed | an error, a timeout or a full context ended it |
| truncated | a limit stopped it: turns, time or budget |
| killed | somebody ended it on purpose |
| never-started | it gave no sign of life, or it waits in the spawn queue |
| parked | it waits for an event and will be resumed |
| running | it holds a live lease, or its pulse still beats |
| unknown | no end is on record, or it was heard after its last end. Look at it |

- The newest fact decides the group. Other ends are named after "earlier".
- "suspect" after completed means that it may have delivered nothing.
- A chain of resumed runs is one child. A failed run in it is named.
- "silent for N min" means no sign of life for more than 10 minutes. Look at it.
- A running child of an ended child is listed under you, with its parent's name.
- INCOMPLETE names a source that did not answer. Children can be missing then.
- Ends are remembered since the host started, so check your own list of spawns.
- Completed is what the child says. Check the commit or the PR yourself.

## 6. Report

- Before you end or park, no child may be running. Wait for it or kill it.
- Send one message up: the `text` of `ss pack`, then what you verified yourself
  and what is still open.
- Only completed children are left out of a long `text`, and it says how many.
