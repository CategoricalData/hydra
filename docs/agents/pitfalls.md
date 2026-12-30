# Pitfalls and gotchas for agents

AGENTS.md keeps a short list of hard rules and mental models.
This page indexes concrete known-issue notes that don't belong in the top-level orientation.
Entries live next to the task they affect, so load only what you need.

Generic fleet-harness pitfalls (tmux quirks, build-slot contention, verify-before-concluding) live in
hydra-agents `docs/pitfalls.md` (`../../../external/agents/docs/pitfalls.md` from a worktree; fleet sessions only).
Several issues here apply to any developer, not just an agent.
The shipped, audience-neutral versions live in
[docs/troubleshooting.md](../troubleshooting.md),
[docs/recipes/code-generation.md](../recipes/code-generation.md#troubleshooting) and
[docs/recipes/maintenance.md](../recipes/maintenance.md); check those first.

| Area | Where |
|------|-------|
| Sync, build, bootstrap, caches, `dist/` | [sync skill references](../../.agents/skills/sync/references/pitfalls.md) |
| Primitives, definitions, DSL and kernel authoring | [hydra-modules skill references](../../.agents/skills/hydra-modules/references/pitfalls.md) |
| Writing a coder, host-specific gotchas | [pitfalls-coders-and-hosts.md](pitfalls-coders-and-hosts.md) |
| Tests and benchmarks | [test skill references](../../.agents/skills/test/references/pitfalls.md) |
| Shell, process and session dynamics | [pitfalls-sessions.md](pitfalls-sessions.md) |

## Maintaining these files

Add a new entry under the file for the matching area, not at the end of an unrelated file.
Keep each entry to its hard-won lesson: a sentence of symptom, a sentence of cause, a sentence of fix.

Entries decay: a "FIXED (date)" note or a "when #N lands / until then" promise becomes pure
history once the fix stabilizes or ships. Re-check and retire these during cleanup passes.
When an issue named in an entry closes, verify the entry still describes a live trap before keeping it.
General-developer gotchas should migrate over time to `docs/troubleshooting.md` or the relevant recipe.
