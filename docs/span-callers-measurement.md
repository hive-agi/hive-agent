# Span callers: stored edges vs live refs (2026-11-16)

## Question

The swarm claim signature-versus-caller rule (`span/overlap`) asks
`hive-agent.swarm.claim.graph/callers-fn`, which used to read only carto's stored
`:depends-on` edges (`hive-carto.cartography.q/callers`). How often do those edges
miss a real caller?

## Method

`carto refs :source both` for each qn. That command runs clj-kondo live over the
scope (alias, `:refer` and fully qualified references are resolved, and docstring
or comment mentions are excluded) and cross-checks the result against the stored
edges at call-site granularity (file, line, col, caller qn, target). Self-references
and top-level `:refer` rows are excluded, matching what the claim rule needs.
`carto callers` (the `q/callers` path that graph.clj used) was then queried for the
same qns, both before and after a forced full rescan of hive-agent.

## Results: the index as it was in service

| scope      | qns | live call sites | stored edges that agree | stored edges that are only in the KG |
|------------|-----|-----------------|-------------------------|--------------------------------------|
| hive-agent | 15  | 188             | 0                       | 0                                    |
| hive-mcp   | 8   | 87              | 0                       | 1 (stale: `agent.ling.spawn/Ling`)   |
| **total**  | 23  | **275**         | **0**                   | 1                                    |

`q/callers` answered 0 for every sampled qn. 22 of the 23 qns had at least one real
caller, so the edges missed a real call in **22/22 (100%)** of the cases where one
existed. The signature rule was inert.

hive-agent sample: `swarm.claim.span/{overlap,assess,span,conflicts,form-span}`,
`path/{canonical,normalize}`, `reason/{facts,conflicts}`, `waits/{graph,would-deadlock}`,
`schedule/plan`, `grant/decide`, `graph/{callers-fn,callers}`.
hive-mcp sample: `swarm.datascript.lings/{update-slave!,get-claim-info}`,
`swarm.registry/add-slave!`, `swarm.coordinator/queue-task!`,
`swarm.datascript.queries/get-all-slaves`, `swarm.logic/{release-claim-for-file!,add-task-file!}`,
`swarm.claim.registry/conflicts-for`. Two more live runs timed out and are not counted.

Spot checks of the live hits found real call sites, for example
`span/overlap` <- `span/conflicts?`, `schedule/collide`, `span/collisions`, and
`path/canonical` <- `span/span`.

## Results: after a forced full rescan of hive-agent

`carto scan :scope hive-agent :force true` took 483 s and produced 15986 forms and
776689 edges. After it, `q/callers` found **183 of the 188** hive-agent call sites
(97%). Three qns still missed some: `span/span` 29/32, `span/form-span` 49/50,
`path/normalize` 5/6. hive-mcp was not rescanned.

So most of the gap is edge staleness. The edges are only as good as the last full
scan, and the in-service index was far behind. A small residue (about 3%) persists
even after a fresh scan.

## Decision

Fix, not document. A rule that is correct only right after an 8-minute forced
rescan is inert in practice. `graph.clj` now has a `CallerSource` port with these
adapters:

- `edge-source`: the stored edges, as before.
- `refs-source`: live clj-kondo `:var-usages`, indexed per scope and rebuilt in the
  background when older than 60 s. A claim never waits on clj-kondo.
- `union-source`: the default, `[edge refs]`. A union only ever adds callers, so it
  reports at least as many conflicts as edges alone. A failing member contributes
  nothing.

Tests use `map-source` (a stub) behind the same port. The conformance suite runs the
same laws against the stub, the real refs adapter over a fixture corpus, and the
union. A fidelity test proves that the stub's graph equals what clj-kondo computes on
that corpus. There are no `with-redefs`; sources are installed with `set-source!`.

Remaining limits:

- The refs index of a scope is empty until its first background build lands
  (seconds), so a claim checked in that window under-reports, which is the safe
  direction.
- Calls that are not literal (`requiring-resolve`, dispatch through var maps) are
  invisible to both sources.
