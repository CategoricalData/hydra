# LLM quickstart guide for Hydra

This document orients an LLM assistant (or human reader) to the Hydra project.
It provides just enough context to begin working, then links to detailed documentation.
Prefer consulting linked docs over relying on summaries here.

**Fleet session or external contributor?** Run `git rev-parse --git-common-dir`.
If it ends in `hydra.git`, you are a session in the maintainers' fleet (the bare repo plus worktrees layout):
everything below applies.
Otherwise you are in an ordinary clone, working for an external contributor: follow
[CONTRIBUTING.md](CONTRIBUTING.md), and skip [Session procedures](#session-procedures),
[Working with the fleet](#working-with-the-fleet), the hydra-agents rows of
[Where to look up X](#where-to-look-up-x), and the fleet-only skills `issues`, `save`, `save-and-compact` and `squash`.
The rest applies to you as written; read "the user" as your contributor, and leave the empty
`agents/` and `wiki/` submodules uninitialized.

## What is Hydra?

Hydra is a translingual programming language: a program written once in Hydra becomes ordinary source code
in numerous mainstream programming languages, held to the same behavior by a common test suite.
Graphs are how this is achieved: **programs are graphs, and graphs are programs** (the LambdaGraph approach;
the [specification](docs/specification/index.md) is the normative definition).
When writing user-facing text, follow [Describing Hydra](docs/documentation-style-guide.md#describing-hydra).

Hydra is self-hosting: the kernel is written in Hydra and code-generated into each host language.
The complete implementations are Java, Python, Scala, TypeScript, Haskell, and Lisp (Clojure, Common Lisp,
Emacs Lisp, Scheme — sharing one coder); the README Implementations table is the authoritative list.
All of them pass the hydra-kernel test suite as targets; who generates what is recorded in
[docs/bootstrap-matrix.md](docs/bootstrap-matrix.md) (Emacs Lisp is still maturing as a host).

The `hydra-kernel` modules are sourced from textual `.hydra` files (`packages/hydra-kernel/src/main/hydra/`) in Phase 1
(the whole kernel, including `hydra.core.lib.*`). Write **new** kernel code in `.hydra` only
(list such modules in `hydraAuthored` in `packages/hydra-kernel/package.json`).
Until the remaining Haskell DSL copies of `.hydra`-sourced modules are deleted, an edit to a module
that still has one must change **both** and keep them equal (`bin/verify-hydra-sources.sh` checks byte-identity).
The `.hydra` file is what the build reads, test modules included (`textualSources: all`); a change made only in the
twin never reaches the build. (`hydraAuthored` lists only the `.hydra`-only modules, which have no twin.)
See [Textual sources](docs/build-system.md#textual-hydra-sources).
**No new code in the Haskell DSL**, in any package: new modules, definitions, helpers and packages are written in
`.hydra`. The routine exceptions: mirroring a `.hydra` edit in an existing twin (above), including a new definition
that a shared definition calls, and the empty registration placeholder a `.hydra`-only module still needs
([Textual sources](docs/build-system.md#textual-hydra-sources)). Anything else needs the maintainer's approval first,
so ask the coordinator rather than writing it.

The Java, Python, and Scala coder DSL sources (`packages/hydra-{java,python,scala}/`), and
`packages/hydra-jvm/`, are authored host-native and are the **sole** source of truth (the Haskell
DSL copies are deleted); Phase 5 of the sync regenerates their `dist/json` and the
`hydra.{java,python,scala}.dsl.*` wrappers. The Java and Python drivers run against the
**published host** by default (`hydra.json` `hostVersion`), with `--local-host` and
`hostOverrides` as shims for backward-incompatible kernel changes; the Haskell host compiles the
kernel from the co-generated `dist/haskell/hydra-kernel`. See
[Consuming published hosts](docs/build-system.md#consuming-published-hosts) and
[Migration shims](docs/recipes/migration-shims.md) for the full model (per-host mechanics, the
Scala driver's local-only status, the probe gate).

A further target, Go (`hydra-go`, `heads/go/`), is a "head bud" — the kernel can be generated
to Go via `bin/sync-go.sh`, but the Go coder still has emission bugs and the head's
hand-written runtime is mostly placeholder. Go is not yet a complete implementation
and does not (yet) host the test suite.

Key use cases: graph construction (TinkerPop, RDF, SHACL, GQL), data integration
(coders for Protobuf, Avro, JSON, YAML, GraphQL, PDL, CSV/TSV, RDF), and computational
graphs with deep support for polymorphism.

## Where code lives

- **`packages/`** holds each package's module definitions (textual `.hydra` sources, or host-language DSLs), plus source-language helpers used to write them.
- **`heads/`** holds per-host runtimes that run those modules after translation to a target language.
- **`overlay/`** holds hand-written, language-specific source that is *copied onto* the generated
  distribution packages to make them complete. The governing equation:
  **`dist/<lang>/<pkg>/` = transform(`packages/<pkg>/`) + copy(`overlay/<lang>/<pkg>/`)** — a
  distribution package is generated modules plus copied overlay files. Two invariants: (1) **only the
  copy step reads `overlay/`** — nothing else may reference it; (2) **heads depend on `dist/`**, never on
  `overlay/` or on `heads/` for shipped runtime (generation drivers and a head's own test runners are not
  shipped and stay in `heads/`). Structure: `overlay/<lang>/<package>/src/...`. All ten hosts
  have `overlay/<lang>/hydra-kernel/` populated (Haskell also has the `overlay/haskell/hydra`
  umbrella). Downstream-package overlays exist only where host-specific code lives:
  `overlay/java/hydra-pg`, `overlay/python/hydra-pg`, `overlay/java/hydra-rdf`, `overlay/java/hydra-build`,
  `overlay/haskell/hydra-pg`, `overlay/haskell/hydra-typescript`. Extending
  downstream-package overlay coverage to other hosts is deferred (#434). Authored, not
  generated; never compiled in place. (#418, #434)
  Overlay source lives in dedicated, host-native overlay namespaces (`hydra.core.overlay.<lang>.*`,
  `hydra.<pkg>.overlay.<lang>.*`); see [docs/overlays.md § Namespace convention](docs/overlays.md#namespace-convention).
- **`dist/`** holds generated and copied artifacts. **Never manually edit**
  (unless doing a bootstrap patch, which must be overwritten by regeneration afterward).
- Host-specific third-party integrations (rdf4j, the Cypher/GQL parsers, TinkerPop) are overlay source
  under `overlay/<lang>/<pkg>/`, each with its own `build.json` (the former `bindings/` tree, #511);
  see [docs/overlays.md](docs/overlays.md#folding-host-specific-integrations-into-overlays).

The test for `packages/` vs `heads/`: does this code describe (or help describe) Hydra modules,
or does it run them after translation?
Description goes in `packages/`; running goes in `heads/`.
Hand-written source destined for a published distribution package (but not part of the head's own
compile) goes in `overlay/`.

The test for `packages/` vs `overlay/`: could this code be expressed in Hydra and generated
into every target language?
If yes, it belongs in `packages/` (translingual).
If it is inherently host-specific — primitive implementations, runtime data structures, platform
API calls, test bridges — it belongs in `overlay/`.
See [docs/overlays.md § What goes in packages/ vs overlay/](docs/overlays.md#what-goes-in-packages-vs-overlay).

Generated files have a header: "Note: this is an automatically generated file. Do not edit."

For the longer-form discussion, see [Code organization](https://github.com/CategoricalData/hydra/wiki/Code-organization).

---

## Session procedures

The generic procedures (worktree check, branch identification, the reply tag, the branch plan,
the inbox check, the `WIP:` commit workflow, shutdown) are defined once, in the hydra-agents
harness guide: [`../../external/agents/README.md` § Session procedures](../../external/agents/README.md#session-procedures).
**Read it at the start of every session and follow it.** Hydra adds the following.

### Startup additions

- **Worktree location.** A Hydra worktree is `hydra/worktrees/<branch>/`.
  If you are at `hydra/` itself, `hydra/hydra.git/`, or `hydra/wiki/`, stop and ask the user
  which worktree to operate in. Never run build or sync commands from outside a worktree.
- **Verify the hydra-agents harness is populated.** It is consumed as the git submodule `agents`,
  populated only in the local-only `external` worktree (`hydra/external/agents/`) and reached
  from any worktree as `../../external/agents/`. It floats on hydra-agents `main` (pulled
  deliberately; no pin, nothing to drift-check). Confirm it resolves:
  ```sh
  test -f ../../external/agents/bin/lib-config.sh \
    || echo "⚠ hydra-agents not populated — run 'git submodule update' in the external worktree"
  ```
  If it's missing, create/populate the `external` worktree (`git submodule update --init`);
  never clone hydra-agents by hand into a worktree.
- **Probe the toolchain on a fresh checkout**: run `bin/check-env.sh` (default `--triad`) and
  report missing tools before drafting the plan. Skip it if the environment is known to be
  provisioned (e.g. a recent `/sync` succeeded). See [docs/contributor-setup.md](docs/contributor-setup.md).
- **Branch plan**: for a `feature_NNN_*` / `bug_NNN_*` branch with no plan yet, fetch the
  GitHub issue and draft goal, approach and task checklist.
- **Inbox**: summarize new messages for the user and ask whether to act on them before
  doing anything else.
- **Discuss the plan with the user**, then consult [Where to look up X](#where-to-look-up-x) as needed.

### Commit additions

- No `Co-Authored-By` line. Example: `Regenerated hydra-haskell after kernel changes. For #137`.
- When ready to finalize, ask the user about squashing; see the `squash` skill ([`.agents/skills/squash/`](.agents/skills/squash/SKILL.md)).
- The staging loop gates `WIP:` leaks to `origin/main` (post-pull check, pre-push scan); see
  [Handling pulled WIP commits](../../external/agents/docs/branch-flow.md#handling-pulled-wip-commits).

### When waiting on long-running work

While a sync, bootstrap, or other long task is running, default to *waiting* —
schedule periodic check-ins (`/loop` or self-paced wakeups) rather than
spinning up unrelated work that may interfere with the running task.
Don't proactively run more sync/bootstrap commands; don't kick off other commits.
The user will redirect you if they want something else done in the meantime.

### Shutdown additions

Beyond updating the plan: note any documentation gaps you found (docs, recipes, READMEs,
this file) in the plan for follow-up, and summarize for the user what was done and what remains.

---

## Project structure

The Hydra repository uses a **bare repo plus worktrees** layout so that
multiple agent sessions (and humans) can work on different feature branches
in parallel without stepping on each other.
Top level: `hydra/hydra.git/` (bare repo), `hydra/worktrees/<branch>/` (one per active branch),
`hydra/wiki/` (separate Git repo for the GitHub wiki).
Your working directory is always one worktree.
Build artifacts (`.stack-work/`, `build/`, `.gradle/`) live per worktree and are not shared.

For the full layout and human-facing architecture, see the
[Code organization](https://github.com/CategoricalData/hydra/wiki/Code-organization) wiki page
and [docs/implementation.md](docs/implementation.md).

### Working with the fleet

The harness rules for worktrees, promotion, messaging and spawning are in hydra-agents
([§ Working with worktrees](../../external/agents/README.md#working-with-worktrees),
[branch-flow](../../external/agents/docs/branch-flow.md),
[cross-worktree-messages](../../external/agents/docs/cross-worktree-messages.md),
[coordinator-workflow](../../external/agents/docs/coordinator-workflow.md),
[agent-hierarchy](../../external/agents/docs/agent-hierarchy.md)). Hydra specifics:

- **`wiki/` may be edited** from any session, to keep user-facing docs in sync with the
  branch's work: the one exception (besides sibling inboxes) to "modify only your own worktree".
- **The staging cycle** is pull → `/sync` → `/test` → `/bootstrap` → push to `origin/main` →
  monitor CI, fixing failures and re-running the failing step until green. Staging's push is
  not user-gated (its charter); the guardrails are the pre-push `WIP:` scan, the cross-machine
  claim + read-before-push, and no force-push of a shared branch.

### Sync workflow

After modifying Haskell sources, regenerate downstream implementations.
Use `./bin/sync.sh --hosts <H1,H2,...> --targets <T1,T2,...>` (or
`--no-tests` to skip the Haskell-side `stack test` step).
For the default java/python matrix, `./bin/sync-default.sh` is shorthand. Haskell is opt-in
(pass it explicitly via `--hosts`/`--targets`), reserved for changes that specifically concern
Haskell-authoring source — see [docs/build-system.md](docs/build-system.md) for the policy.
Per-language wrappers (`bin/sync-java.sh`, `bin/sync-python.sh`, etc.) cover host == target.

`bin/sync.sh` regenerates code into every target language but does **not** run
the target-language test suites; only Haskell `stack test` is invoked
(via `sync-haskell.sh`'s Step 6). To validate a target's runtime,
run that head's own `bin/run-tests.sh` or `bin/test-distribution.sh`
(e.g. `heads/python/bin/test-distribution.sh hydra-kernel`,
`packages/hydra-lisp/bin/run-tests.sh scheme`). The bootstrap demo
(`bin/run-bootstrapping-demo.sh`) is a separate, heavier validation
that exercises cross-host code generation plus tests.

**CI runs `/sync` + `/test all`, but NOT `/bootstrap`.** GitHub CI (`.github/workflows/ci.yml`)
regenerates all-target dists (`bin/sync.sh --hosts all --targets all`) and **runs the hydra-kernel
test suite as a target on every host** — a dedicated job per host: Haskell `stack test`, Java
`./gradlew :hydra-java:test`, Python/Scala `test-distribution.sh`, TypeScript
`heads/typescript/bin/test-distribution.sh hydra-kernel`, and each Lisp dialect via
`packages/hydra-lisp/bin/run-tests.sh <dialect>` — plus the cold-clone sync and the `#535`
regression harnesses. So CI's coverage **equals the `/sync` + `/test all` surface** (kernel tests
on all nine hosts). **What CI does NOT run is `/bootstrap` (`run-bootstrapping-demo.sh`): the
cross-host generation matrix — each host generating every *other* target — is exercised ONLY by
`/bootstrap`, which runs ONLY in the staging cycle** (pull → `/sync` → `/test` → `/bootstrap` →
push), driven by the staging agent. So a green CI confirms per-host kernel tests but is **not** a
substitute for `/bootstrap`; "did you bootstrap?" is a staging-only gate CI can never satisfy —
never skip `/bootstrap` at a staging land on the assumption CI covers it.

See [docs/recipes/code-generation.md](docs/recipes/code-generation.md)
and [docs/troubleshooting.md](docs/troubleshooting.md) (for stale-dist and cache-hit issues).

---

## Where to look up X

Primary entry point — the doc most likely to answer the question by task:

| Task | Start here |
|------|------------|
| Set up a contributor environment (fresh checkout) | [docs/contributor-setup.md](docs/contributor-setup.md) — toolchain prerequisites tiered by scope; `bin/check-env.sh` probes what is installed |
| Use Hydra as a library (library user, not contributor) | [docs/getting-started.md](docs/getting-started.md) — dependency coordinates and minimal-program walk-throughs per host |
| Generate code from your own Hydra modules (downstream project) | [docs/recipes/downstream-codegen.md](docs/recipes/downstream-codegen.md) — supported entry points vs. Hydra's own multi-package orchestration |
| Understand the language and kernel API | [docs/specification/](docs/specification/index.md) — **the reference to read**: the normative definition, including every kernel type and primitive signature ([types/](docs/specification/types/), [primitives/](docs/specification/primitives/index.md)) |
| Understand the build/sync/cache system | [docs/build-system.md](docs/build-system.md) — pipeline phases, cache layers, what invalidates what, and the published-host consume model (#370) for all three hosts |
| Build when a published host can't (pin / local-host shim) | [docs/recipes/migration-shims.md](docs/recipes/migration-shims.md) — `hostOverrides` pinning vs `--local-host`; the per-host shims |
| Understand the JSON wire format | [docs/specification/json-format.md](docs/specification/json-format.md) — tagged-union duality, optional-field rules, IEEE sentinels, integer threshold |
| Understand architecture | [docs/implementation.md](docs/implementation.md) |
| Understand design rationale (the "why" for each major choice) | [Design wiki](https://github.com/CategoricalData/hydra/wiki/Design) |
| Understand type inference (HM + class constraints) | [Inference wiki](https://github.com/CategoricalData/hydra/wiki/Inference) |
| Understand type classes (`equality`/`numeric`/`ordering`; mapping to hosts without native type classes) | [Type classes wiki](https://github.com/CategoricalData/hydra/wiki/Type-classes) |
| Understand the validation framework (checks, profiles, constraint catalog) | [Validation wiki](https://github.com/CategoricalData/hydra/wiki/Validation) |
| Effects (`effect<t>`, effect libraries, effectful testing) | [Effects wiki](https://github.com/CategoricalData/hydra/wiki/Effects) |
| Textual syntax (reading/writing Hydra types and terms natively) | [Textual syntax by example wiki](https://github.com/CategoricalData/hydra/wiki/Textual-syntax-by-example) (learn by example) / [docs/specification/syntax.md](docs/specification/syntax.md) (formal spec) |
| Write Haskell / Java / Python / Scala DSL code | [docs/dsl-guide.md](docs/dsl-guide.md) / [-java.md](docs/dsl-guide-java.md) / [-python.md](docs/dsl-guide-python.md) / [-scala.md](docs/dsl-guide-scala.md) |
| Add a primitive | [docs/recipes/adding-primitives.md](docs/recipes/adding-primitives.md) |
| Promote Haskell to DSL | [docs/recipes/promoting-code.md](docs/recipes/promoting-code.md) |
| Extend core types/terms | [docs/recipes/extending-hydra-core.md](docs/recipes/extending-hydra-core.md) |
| Add or modify tests | [docs/recipes/extending-tests.md](docs/recipes/extending-tests.md) |
| Regenerate code | [docs/recipes/code-generation.md](docs/recipes/code-generation.md) |
| Debug test failures | [docs/troubleshooting.md](docs/troubleshooting.md) |
| Refactor modules/namespaces | [docs/recipes/refactoring.md](docs/recipes/refactoring.md) (includes namespace refactoring) |
| Clean up repo / find stale files | [docs/recipes/maintenance.md](docs/recipes/maintenance.md) |
| Run an audit (formal model, deep review, security, spec vs code, differential, round-trip, performance, mutation, warnings) | [docs/recipes/audits.md](docs/recipes/audits.md) |
| New target language | [docs/recipes/new-implementation.md](docs/recipes/new-implementation.md) |
| Target a non-GC language (Swift/Rust/C++/C): memory discipline + per-language verdict | [docs/nongc-memory-discipline.md](docs/nongc-memory-discipline.md) — structural tree-ownership; why GC hosts are clean and what the others need |
| Test suite structure | [docs/test-suite-architecture.md](docs/test-suite-architecture.md) |
| Coding style + import conventions | [Coding style wiki](https://github.com/CategoricalData/hydra/wiki/Coding-style) |
| Build/test commands per language | per-package READMEs under `packages/hydra-<lang>/README.md` |
| Concepts (System F, design) | [Concepts wiki](https://github.com/CategoricalData/hydra/wiki/Concepts) |
| Packaging model (packages, modules, definitions, entity metadata) | [Packaging wiki](https://github.com/CategoricalData/hydra/wiki/Packaging) |
| hydra-build package (Hydra's own build system, promoted into Hydra) | [hydra-build README](packages/hydra-build/README.md) |
| Property graphs | [Property graphs wiki](https://github.com/CategoricalData/hydra/wiki/Property-graphs) / [hydra-pg README](packages/hydra-pg/README.md) |
| RDF / SHACL | [RDF wiki](https://github.com/CategoricalData/hydra/wiki/RDF) / [hydra-rdf README](packages/hydra-rdf/README.md) |
| Inference benchmarks | [hydra-bench README](packages/hydra-bench/README.md) — synthetic workloads + `bin/run-inference-bench.sh` |
| Release policy + procedure | [Release policy wiki](https://github.com/CategoricalData/hydra/wiki/Release-policy) (policy); [docs/release-workflow.md](docs/release-workflow.md) (procedure) |
| Demos | [docs/demos.md](docs/demos.md) |
| Cross-generation status (which host generates which target, per-cell) | [docs/bootstrap-matrix.md](docs/bootstrap-matrix.md) — the durable N×N matrix (#409/#769); auto-updated by `/bootstrap` runs |
| Recipes index (full list) | [docs/recipes/index.md](docs/recipes/index.md) |
| Wiki index | [github.com/CategoricalData/hydra/wiki](https://github.com/CategoricalData/hydra/wiki) |
| Python-host perf history | [docs/history/python-host-perf-investigation.md](docs/history/python-host-perf-investigation.md) |
| Running benchmarks (kernel + inference) | [docs/recipes/running-benchmarks.md](docs/recipes/running-benchmarks.md) |
| Inference scaling analysis | [docs/history/inference-bench-complexity-analysis.md](docs/history/inference-bench-complexity-analysis.md) |
| Agent + issue hierarchy (roles, parentage, proposals, two homes, cross-machine staging) | [hydra-agents agent-hierarchy](../../external/agents/docs/agent-hierarchy.md) |
| Coordinate/spawn/finalize agents (coordinator responsibility) | [hydra-agents coordinator-workflow](../../external/agents/docs/coordinator-workflow.md) — spawn command, model policy, agent lifecycle; companion to [hydra-agents agent-handoff](../../external/agents/docs/agent-handoff.md) |
| Branch promotion + staging cycle | [hydra-agents branch-flow](../../external/agents/docs/branch-flow.md) |
| External/environmental alerts (resource watchdog) + preventive back-pressure | [hydra-agents external-alerts](../../external/agents/docs/external-alerts.md) |
| Recover the fleet after a machine crash (relaunch sessions, repair worktree corruption) | [hydra-agents crash-recovery](../../external/agents/docs/crash-recovery.md) |
| Sandbox permission bypass (why/how agents skip prompts on a sandbox, not a laptop) | [hydra-agents sandbox-permissions](../../external/agents/docs/sandbox-permissions.md) — `~/.hydra-sandbox` marker gates it |

---

## Skills

Project workflows are [Agent Skills](https://agentskills.io/specification) under
[.agents/skills/](.agents/skills/), one directory per skill with a `SKILL.md`.
Your agent may expose them as slash commands (e.g. `/sync`, `/bootstrap`), load them on request,
or require you to read the `SKILL.md` directly; the procedure is the same.
Each `SKILL.md` is authoritative for its own invocation, arguments, and output
handling — read it before running anything you're not familiar with.
`.claude/skills` is a symlink to `.agents/skills` for agents that read that path.

Common rules across all of them:

- **User-invoked only.** Do not run them on your own initiative; wait
  for the user to ask. The user may issue them inline ("now /sync" means: run the `sync` skill).
- **Worktree-root invocation.** Each command assumes the current
  directory is the worktree root (e.g. `hydra/worktrees/staging/`).
- **On failure, resume from the failing step.** Investigate and fix the
  root cause, then re-run the failing step and everything after it. Do
  not re-run steps that have already succeeded.
- **Long-running commands (sync, bootstrap, anything over a few minutes)
  need periodic status.** Give the user a brief update approximately
  every 10 minutes.

Current skills (the script each wraps is named in its `SKILL.md`):

- `bootstrap` — cross-host bootstrap demo (default: java/python 2x2 matrix,
  Haskell opt-in; modes include `all`, `others`, and arbitrary scoped lang lists)
- `hydra-modules` — write and validate `.hydra` modules (textual syntax, validation, idioms)
- `improve-docs` — end-of-session documentation pass
- `inference-bench` — cross-host inference benchmark
- `issues` — (fleet only) drain the pending issue-proposal queue with the user: present
  drafts, discuss, then file (+ usually spawn) or discard, per-item user-gated
- `lexicon` — regenerate `docs/hydra-lexicon.txt`
- `maintenance` — full maintenance pass
- `regenerate-spec` — regenerate the generated module-reference pages under
  `docs/specification/{primitives,types}/` (Java-host; #723 — contrast `lexicon`'s
  Haskell-host `regenerate-lexicon.sh`)
- `save` — (fleet only) record session state in the branch plan, pruning history that is
  no longer relevant so the plan stays a lean, complete handoff
- `save-and-compact` — (fleet only) `save`, then compact the conversation and re-read
  the trimmed plan (context switch between major tasks)
- `squash` — (fleet only) squash WIP commits to focused topic commits
- `sync` — `bin/sync.sh` host × target sync (default: all × all; opposite
  of `bootstrap`'s default — note the asymmetry). Per-language wrappers
  (`bin/sync-<lang>.sh`: haskell, java, python, scala, go, typescript, clojure, common-lisp,
  emacs-lisp, scheme), `bin/sync-default.sh` and `bin/sync-bench.sh` are covered in its `references/`.
- `test` — `bin/test.sh` target-language test validation (default: java/python; closes the
  `sync` ↔ CI gap where sync only runs Haskell `stack test`)

## Coding style (read the full guide!)

Before writing any Hydra code, read the
[Coding style](https://github.com/CategoricalData/hydra/wiki/Coding-style) wiki page.
Key rules:

- **Alphabetical ordering**: All definitions in the `definitions` list and their
  corresponding function implementations must be in alphabetical order. No exceptions.
  (This governs *definition* order only — fields within a record and variants within a
  union are ordered meaningfully, not alphabetically.)
- **Fail immediately on errors**: Never silently return defaults or swallow failures.
- **Consistent imports**: Copy the import block from an existing module of the same kind.
  Use the standard aliases (`Lists`, `Maps`, `Core`, `Graph`, etc.).
- **No post-generation patches**: see [Hard rules](#hard-rules) 3.

## Hard rules

The hydra-agents [hard rules](../../external/agents/README.md#hard-rules) apply to every session:
never proceed with failures or stop to ask whether to fix one; never touch shared/outward state
without authorization; never kill processes you do not own; never disclose non-public project
details publicly; never cross the project boundary between agent sessions; never name a
consumer in hydra-agents. Hydra adds, or sharpens:

1. **Fixing is not optional, however costly.** A failure being *pre-existing, not a regression,
   not CI-gated, "deep," multi-layer, or hours of work* is **not** a reason to stop or to ask
   "fix vs. defer / land anyway / good enough?" — of the user or of a spawned agent. Keep the
   work moving (armed loop / detached run) until it is green; never park overnight waiting on
   "permission to fix." Depth and scope estimates set your check-in cadence, never whether to
   proceed.
2. **Haskell must pass first, for changes that touch it.** Whenever a change edits
   Haskell-authoring source (`packages/*/src/main/haskell/`, `heads/haskell/`), ensure
   `stack test` passes in `heads/haskell` before syncing downstream implementations — a
   downstream failure traced to a Haskell-side bug burns hours of cross-host
   investigation that the Haskell test would have caught in seconds. For ordinary
   changes that do NOT touch Haskell source, Haskell is opt-in, not a default step:
   `/sync`, `/test`, and `/bootstrap` default to a Java/Python matrix, and the shared
   `~/.hydra-stack-slot.lock`-gated Haskell build should not be invoked or waited on
   just "to be safe." CI's own Haskell job still runs on every push regardless (that's
   fine — it's centralized, not per-worktree) but per-worktree local iteration should
   not pay that cost by default. See [docs/build-system.md](docs/build-system.md).
3. **Never edit generated files, and no post-generation patches.** Nothing under `dist/` is
   edited by hand, and a `sed_inplace` call in a sync script that rewrites a generated file is an
   edit too; if generated output is wrong, fix the generator. Sync scripts routinely accumulate
   such patches under pressure, and hand-written files land in `dist/` because a test needs them
   "right there": both are violations. A hand-written file a test imports from `dist/` keeps its
   canonical copy in `heads/` and is copied in by a sync script. The one exception is a
   deliberate bootstrap patch that the next regeneration overwrites; a patch that runs on every
   sync is not one. See [Checking for design violations](docs/recipes/maintenance.md#checking-for-design-violations).
4. **GitHub writes need an approved draft.** Show the full draft of any issue, PR, comment,
   label or close and wait; "draft it" means *show me*.
5. **Process hygiene.** Never find processes to kill with broad `pgrep -f` patterns (`sync-all`,
   `sync-haskell`, `stack`, ...); scope by CWD or absolute path, prefer background tasks you
   spawned, tracked by task ID.

## Mental models

Useful framing when approaching a Hydra problem.

- **Three DSL levels.** Term-level, meta-level (phantom-typed), and generated DSL.
  Mixing levels is a common source of errors.
  See [docs/dsl-guide.md](docs/dsl-guide.md).
- **Reason by analogy.** Hydra is characterized by a core set of problems solved
  differently across host and target languages.
  Often the best way forward is to look at how the same problem was solved elsewhere.
- **The bootstrap problem.** Extending core types creates a circular dependency:
  manually patch generated files, rebuild, then regenerate to overwrite patches.
  See [docs/recipes/extending-hydra-core.md](docs/recipes/extending-hydra-core.md).

## Specific gotchas

For known one-off issues (primitive registration, FP test portability, bash heredoc
hangs, `Too many open files`, stale-dist regen, `struct-compat.lisp` regen, etc.)
see [docs/agents/pitfalls.md](docs/agents/pitfalls.md); gotchas specific to one task live in that skill's `references/`.

---

## Scope of user documentation

"User documentation" includes all of the following:
- READMEs: top-level, demo, and per-package/implementation READMEs
- Everything in the `docs/` directory that is checked in (ignore unstaged/temporary files)
- Everything in the wiki (separate Git repo; see [project structure](#project-structure))
- Code comments, to the extent they document public APIs or non-obvious behavior
  (you are not expected to scan all source files on every documentation review)

## Writing style for documentation

When writing or editing any user documentation, follow
[docs/documentation-style-guide.md](docs/documentation-style-guide.md).
Quick reminders: lines < 120 chars (one sentence per line), sentence-case headings,
relative links for internal docs, backticks for code, active voice.

## Maintaining this file

This file is loaded into every agent session, so its size directly impacts
context usage. Keep it lean by following these principles:

- **Link, don't duplicate.** If information exists in a README, recipe, wiki page,
  or `docs/agents/` doc, link to it with a one-line summary. Don't copy the content here.
- **Prioritize what's unique to orientation.** Session procedures, the
  "Where to look up X" table, hard rules, and mental models belong here.
  Build commands, DSL syntax, architecture details, full protocols (e.g. messaging),
  and specific gotchas belong in their respective docs.
- **Three-tier separation.**
  - **AGENTS.md** (this file): orientation + entry points, always loaded.
  - **`.agents/skills/`** and **`docs/agents/`**: task procedures, protocols and gotchas for agents,
    loaded on demand. Keep them vendor-neutral.
  - **`docs/`** + wiki + READMEs: human-facing documentation. Don't mix agent-specific
    content into `docs/` outside `docs/agents/`.
- **Within human-facing docs, partition by audience and altitude.**
  - **Wiki**: user-facing documentation explaining Hydra's design *as it is* — conceptual
    framing (translingual programming, graphs as programs, type system), property-graph and RDF design, release policy.
    Nothing provisional belongs here.
  - **`docs/`**: contributor-facing procedural and implementation-level material — how to
    extend the kernel, regenerate code, debug a failing build, understand the build/cache
    system. Describes shipped behavior.
  - **`docs/history/`**: **actual** retrospective records only — post-mortems
    of solved problems, one-shot investigations whose findings won't be revised.
    Content must be settled, not in-flight.
  - **Outside the public documentation surface** (GitHub issues, branch plans,
    commit messages): sketches, in-flight proposals, exploration.
- **Do NOT check provisional thinking into `docs/history/`.** A recurring
  failure mode is drafting a 400-line survey mid-branch and committing it to
  `docs/history/`, which freezes half-baked analysis into the repository
  forever and makes it look authoritative to future readers. The right homes
  for provisional thinking are: the ephemeral branch plan
  (`<branch>-plan.md`, gitignored), a comment on the driving GitHub issue,
  or the commit message that embodies the decision. `docs/history/` is for
  retrospectives — after the fact, not during.
- **Organize `docs/history/` by feature, with linkable headers.** A history entry retrospects on a
  feature (or a solved problem, or an abandoned approach), so name and structure it so other user docs
  can deep-link to it. Give each entry a clear feature-scoped title, name the issue(s)/PR(s) it
  retrospects on, and use stable, descriptive section headings that a README or recipe can link to
  (`docs/history/<file>.md#<heading>`). The bar for adding one is a *rich, settled* record — real design
  discussion in commits and closed issues, not a thin or speculative sketch. If the record is too thin to
  write a real retrospective, don't manufacture one; that re-creates the dumping-ground problem.
- **Add to other docs first.** When new guidance is needed, put it in the most specific
  applicable document and add a link here only if the topic is common enough.
- **Review before expanding.** Before adding content, check whether it's already reachable
  via an existing link. Two hops (AGENTS.md → doc → section) is acceptable.
