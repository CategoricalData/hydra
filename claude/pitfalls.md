# Pitfalls and gotchas (extended)

> **Generic agent-ops pitfalls moved to hydra-agents.** The framework-level session/process/
> coordination gotchas (heredoc hangs, background exit-code masking, tmux quirks, build-slot
> contention, verify-before-concluding, etc.) now live in `../../external/agents/docs/pitfalls.md`
> (`../../external/agents/docs/pitfalls.md`; pinned rev 4857d95;
> https://github.com/CategoricalData/hydra-agents/blob/main/docs/pitfalls.md). **This file keeps
> Hydra's own build/codegen/DSL-specific pitfalls below** — those stay Hydra-side. Check both.

CLAUDE.md keeps a short list of hard rules and a short list of mental models.
This page covers specific gotchas — concrete known-issue notes that don't belong
in the top-level orientation.

> **Reader.** This file is primarily Claude-facing. Several issues here would
> apply to any developer, not just an LLM session — the public, audience-neutral
> versions live in `docs/troubleshooting.md`,
> `docs/recipes/code-generation.md#troubleshooting`, and
> `docs/recipes/maintenance.md`. Check those first if you're looking for the
> shipped form of a workaround. The entries here describe Claude-specific
> session dynamics (shell snapshot heredoc behavior, cross-worktree
> contention, "is this process mine to kill," `pgrep` interpretation, etc.)
> or are scratch-pad notes pending promotion.

## Maintaining this file

Entries are grouped by subsystem (below); add a new one under the matching `##` section
rather than appending to the end. Keep each entry to its hard-won lesson — a sentence of
symptom, a sentence of cause, a sentence of fix.

Entries decay: a "FIXED (date)" note or a "when #N lands / until then" promise becomes pure
history once the fix stabilizes or ships — re-check and **retire** these during cleanup passes
(don't just accumulate them). When an issue named in an entry closes, verify the entry still
describes a *live* trap before keeping it.

Scope: distinctively **Claude-facing** gotchas (shell/process/session dynamics) belong here.
General-developer gotchas ideally migrate over time to `docs/troubleshooting.md` or the relevant
recipe — this file is the Claude-specific layer, not a second copy of the public docs.

## Build & sync pipeline

### Stale `dist/haskell` artifacts after non-baseline edits

`bin/sync-haskell.sh` regenerates the JSON for every package and the
*baseline* Haskell packages (`hydra-kernel`, `hydra-haskell`) but does not
by default re-run the per-package `assemble-distribution.sh` for any other
package. Every coder package is non-baseline: `hydra-java`, `hydra-python`,
`hydra-scala`, `hydra-lisp`, `hydra-go`, `hydra-pg`, `hydra-rdf`, `hydra-rocq`,
`hydra-typescript`, `hydra-wasm`, `hydra-ext`, `hydra-bench`.

Note that `hydra-bench` is also opt-in for the JSON regen: `bin/sync-bench.sh` (or
`bin/update-json.sh --package hydra-bench`) regenerates it with the Java driver from its constructed-module
generators (#958; there is no `--include-bench` any more). The default `bin/sync.sh` and `bin/update-json.sh` do not regenerate it.

A common surprise: editing a Lisp-coder DSL source under
`packages/hydra-lisp/src/main/haskell/Hydra/Sources/Lisp/Coder.hs` and running
`sync-haskell.sh` regenerates the JSON correctly but leaves
`dist/haskell/hydra-lisp/.../Coder.hs` at its old contents. The runtime Lisp
codegen is loaded from `dist/haskell/hydra-lisp/`, so subsequent
`bin/sync-packages.sh hydra-kernel --targets clojure` runs use the *old* coder
and produce the *old* output. Symptom: source-level fix appears not to take
effect. (This trap no longer applies to the Java/Python/Scala coders: their
Haskell DSL copies were deleted — #346/#509 — and the native
`packages/hydra-{java,python,scala}/src/main/{java,python,scala}/...` sources
are now the sole source of truth; see the Phase-5 entry below.)

If you've edited a DSL source under any non-baseline package and the
corresponding `dist/haskell/<pkg>/` file hasn't picked up your change, run
`bin/sync-packages.sh <pkg> --targets haskell` (or
`heads/haskell/bin/assemble-distribution.sh <pkg>` directly).

Cache hits can also mask edits.
A coarse "make me clean" sequence:

```sh
rm -rf dist/json/build dist/json/*/build dist/haskell/*/build
rm -f heads/haskell/.stack-work/bootstrap-from-json-cache.txt
rm -f heads/haskell/.stack-work/verify-json-kernel-cache.txt
heads/haskell/bin/sync-haskell.sh --no-tests
bin/sync-packages.sh <pkg> --targets haskell --no-tests
```

The `dist/**/build/` subtree is gitignored cache state (see #379), so
wiping it is always safe and never affects shared history.

Then sync forward into whatever target language consumes the regenerated coder.

### A stale untracked `dist/haskell` blocks every sync after a breaking kernel change

`dist/haskell` is **untracked by design** (#376): it is regenerated from `dist/json` and never
checked in. In a long-lived worktree (`staging`, a feature branch you return to after weeks) it can
therefore sit at whatever a *previous* sync produced. After a breaking kernel change lands — a
primitive rename, a removal — that tree is pre-rename, and the Haskell host compiles it **before**
anything regenerates it. The compile fails, so the regeneration step is never reached: a
self-blocking deadlock.

**Why it misleads.** The errors name exactly the renamed symbols, so they read as a *generator*
bug — as if the coder never learned the rename, or a published host is emitting old code. During
the 0.17.6 pre-release this produced 55 `Not in scope` errors (`Literals.show*` #691,
`{Lists,Sets,Maps,Strings}.null` #682, `{Lists,Optionals}.pure` #687) across 14 files, and cost two
full failed sync runs chasing a published-host theory. Re-running with `--local-host` reproduced
byte-identical errors, which is the tell that the *host* is not the variable.

**Diagnose before theorizing** — check whether the failing file was actually just generated:

```sh
ls -la dist/haskell/hydra-kernel/src/main/haskell/Hydra/Sorting.hs   # mtime: today, or weeks old?
git ls-files --error-unmatch <that file>                             # tracked, or untracked orphan?
```

An old mtime on an untracked file means a **stale orphan**, not a generator bug. Corroborate by
confirming the source layers are already correct — the rename is present in `dist/json`
(`grep -c 'lib\.lists\.isEmpty' -r dist/json`) and in `overlay/haskell/`. Correct inputs plus wrong
output means the "output" predates the inputs.

**Fix.** Confirm nothing tracked or hand-written lives there (`git ls-files dist/haskell | wc -l`
must be `0`; the tree should be all `.hs`), then wipe and re-sync:

```sh
tar czf /tmp/dist-haskell-backup.tar.gz dist/haskell   # optional, cheap insurance
rm -rf dist/haskell
bin/sync.sh --hosts all --targets all
```

Sync detects the missing tree and invokes the **#703 Java-host cold-seed** to rebuild it from
`dist/json` — the data-driven path that is immune to breaking core-type changes. Do **not** reach
for `--local-host`; it addresses an unrelated problem and changes nothing here.

**A rebase or merge that pulls in kernel-type changes invalidates the generated trees exactly
like a fresh breaking change does.** Clear them as *part of* the rebase, not after the failure.
This bit the 0.17.6 prep twice: once on the breaking batch, and again after rebasing onto a tip
carrying #716's `hydra.paths` rewrite — `Hydra/Dsl/Paths.hs` in `dist/haskell` still predated the
rewrite, so `Rewriting.hs` failed with 20+ `Not in scope: 'Paths.subtermStep*'`.

**Do not survey staleness by a tree's newest mtime** — that hides one stale file inside an
otherwise-fresh tree, which is precisely the case above. Compare each file against the point you
rebased from:

```sh
# files older than the rebase/merge you just did
find dist/<lang> -type f ! -path '*/build/*' ! -newermt "<rebase timestamp>" | wc -l
```

**A second trap in the same failure:** the missing names lived in a *generated* DSL module
(`Hydra.Dsl.Paths`, emitted into `dist/haskell`), not in the same-named `packages/.../Types/Paths.hs`.
Diffing the `packages/` file "proves" upstream is broken when it is not. Check the **import** to see
which module actually supplies a name before concluding anything about upstream, and treat *the last
green CI commit showing the same apparent mismatch* as proof that your reading is wrong.

**Fresh release worktrees never hit this**, since they have no `dist/haskell` at all — one of the
concrete reasons the release procedure mandates a from-scratch worktree
([docs/release-workflow.md](../docs/release-workflow.md)).

### Native (Java/Python) coder edits and the Phase-5-runs-last ordering

The above is about the *legacy Haskell* coder DSL. The **native** coders
(`packages/hydra-{java,python}/src/main/{java,python}/.../Coder.{java,py}`) are
regenerated in **Phase 5 — the last phase**. A single `bin/sync.sh` runs Phase 2 (build
`dist/haskell/hydra-<lang>` from the *current* `coder.json`) and Phase 3/4 (emit
`dist/<target>` via the binary compiled from it) *before* Phase 5 overwrites
`dist/json/hydra-<lang>/coder.json` with the native output. So in the interim dual-write
state (Phase 1 writes `coder.json` from the legacy Haskell DSL, Phase 5 overwrites it from
the native sources), an edit to `Coder.java`/`Coder.py` would reach `coder.json` this pass
but not `dist/haskell/hydra-<lang>/` (what `bootstrap-from-json` compiles) until the next
pass.

Two separate things used to make this worse; both are fixed:

- **The input digest was incomplete (#400, now fixed).** It hashed only the
  `hydra.dsl.<lang>.*` modules, not the native-owned `hydra.<lang>.*` ones (including
  `hydra.<lang>.coder`), so the freshness gate couldn't even see a native coder change.
  `Hydra.Digest.discoverModuleNameFiles` now also scans the native `.java`/`.py` sources,
  and the per-package input digest hashes the unfiltered universe, so a native edit
  correctly invalidates `dist/json/hydra-<lang>/build/main/digest.json`. (Regression test:
  `heads/haskell/src/test/haskell/Hydra/DigestSpec.hs`.)
- **The one-pass lag.** `bin/sync.sh`'s Phase 5 re-assembles `dist/haskell/hydra-<lang>`
  from the just-written native JSON and re-runs `stack build`, so the binary embeds the new
  coder in the same pass. This re-assemble now flows through the *normal* freshness gate
  (the input digest is honest after the #400 fix) — no output-digest force-drop. The old
  `rm -f dist/haskell/hydra-<lang>/build/main/digest.json` hack has been removed.

`dist/<target>/` (e.g. `dist/java`) is gitignored and regenerated downstream, so it is not
part of the consistency gate and lagging it one pass is harmless.

**Kernel renames trip the same ordering from the other side.** Rename a kernel *element*
(e.g. the type `hydra.util.Namespaces` → `hydra.util.ModuleNames`) and the *committed*
`dist/json/hydra-python/*.json` still references the old name — but that native-owned JSON is
only refreshed in Phase 5, so **Phase 2 fails first** with
`bootstrap-from-json: ... resolution error: no such element: hydra.util.Namespaces` while
assembling `dist/haskell/hydra-python`. The native regen can't run to fix it because Phase 2
aborts the sync before Phase 5. Break the deadlock by getting correct JSON in place *before*
Phase 2 reads it: regenerate the native package's JSON out-of-band
(`bin/generate-hydra-python-from-python.sh`, which first builds the Python host), or — if that
cascades through not-yet-built self-host runtime layers — apply a targeted JSON patch renaming
only the stale *kernel* element refs in the 3–4 affected files (leave the package's own
`hydra.python.*` symbols alone), then re-run `/sync` (Phase 5 overwrites the patch identically).
Only `hydra-python` is usually affected; `hydra-java`'s JSON happened not to reference the
renamed kernel symbol — check with `grep -rl '<old.qualified.name>' dist/json`.

**The inverse gap: `coder.json` changed but the native source didn't.** The #400 fix keys the
per-package input digest for `hydra.<lang>.coder` on `sha256` of the *native* source
(`Coder.java`/`Coder.py`) — that source is the digest's authoritative owner of `hydra.<lang>.*`.
That correctly catches a native edit, but it is *blind* to a `coder.json` content change that
arrives by any other route. The route that bit #372: the legacy `Coder.hs` was fixed
(`259eae45e0`) but the committed `dist/json/hydra-java/.../coder.json` was never re-exported,
so it stayed stale for weeks. A cold-start re-export (`HYDRA_INCLUDE_JAVA_PYTHON=1` with the
`coder.json` sentinel deleted) finally refreshed it — but Phase 2 still cache-hit and kept the
old `dist/haskell/hydra-java/Coder.hs`, because `Coder.java` (the digest key) hadn't changed
between runs. To force the refresh through every layer in this situation, clear **all** of:
`dist/json/hydra-{java,python}/src/main/json/.../coder.json` (sentinels → triggers cold-start),
`heads/haskell/.stack-work/phase1-input-cache.txt` (Phase-1 short-circuit), and the per-package
**output** digests `dist/{haskell,java}/hydra-{java,python,kernel}/build/{main,test}/digest.json`.
Tell-tale: `grep needsThunking dist/json/hydra-java/.../java/coder.json` — if a known-fixed
symbol is still absent/old in the JSON, it's stale regardless of source state. (A standing fix —
making a `coder.json` change invalidate downstream digests even without a native-source edit —
is worth a follow-up issue; the bug_406_stale_json Phase-1.5 auto-heal does not cover this case.)

**Post-deletion cleanup (now unblocked, not yet done):** the legacy Haskell DSL copies for
hydra-java/hydra-python *have* been deleted (#346; hydra-scala via #509), so the native
generators are already the sole writers of `dist/json/hydra-<lang>/`. The interim dual-write
state this entry describes no longer exists. The promised simplification — moving the native
DSL→JSON step *ahead* of Phase 2 and deleting the Phase-5 re-assemble block entirely — is now
unblocked but has **not** been done: `bin/sync.sh` still runs Phase 5 last and still carries the
dual-write comments (around lines 712–715) as if the deletion were pending. That cleanup wants a
tracking issue.

### Scoped `bin/sync.sh --hosts X --targets X` is narrow — cross-language dists are not populated

Every per-host sync wrapper (`bin/sync-java.sh`, `bin/sync-python.sh`,
`bin/sync-scala.sh`, the four Lisp dialects, `bin/sync-typescript.sh`,
`bin/sync-go.sh`) just delegates to `bin/sync.sh --hosts X --targets X`.
That scoped invocation populates only:

- **Phase 3** — `dist/X/{hydra-kernel, hydra-pg, hydra-rdf}/`
- **Phase 4** — `dist/X/hydra-X/` (X's own coder in X)

It does **not** populate `dist/X/hydra-{the other languages}/`. So any
downstream consumer that needs the cross-language coder dists for X
will fail until a broader sync has run. To fully populate `dist/X/`,
use one of:

```bash
bin/sync.sh --hosts X --targets all        # every coder dist under dist/X/
bin/sync.sh                                # full all × all (most thorough)
heads/<lang>/bin/assemble-distribution.sh hydra-<other>   # per-package
```

Downstream consumers that trip on this:

- **Java rollup** (`packages/hydra-java/build.gradle`). Both `main` and
  `headsExtras` source sets import `hydra.{haskell,python,scala,lisp,typescript}.*`
  directly. Symptom: `compileHeadsExtrasJava FAILED` with many
  `package hydra.lisp.syntax does not exist` errors.
- **Scala sbt** (`packages/hydra-scala/build.sbt`). Declares
  `unmanagedSourceDirectories` over
  `dist/scala/hydra-{kernel,haskell,java,python,scala,lisp}/...`.
  Symptom: `sbt compile` reports `Type Mismatch Error: Found (Unit =>
  String), Required: String` (or similar) in a generated
  `dist/scala/hydra-<lang>/.../*.scala` file whose mtime predates a
  recent kernel-type change.
- **Layer 2.5 testers** (`heads/<lang>/bin/test-distribution.sh`) for
  any language whose build references cross-target dists, e.g.
  `heads/scala/bin/test-distribution.sh hydra-kernel` triggers the
  Scala sbt issue above.
- **Java/Python Phase 5 native DSL → JSON** (`bin/generate-hydra-{java,python}-from-{java,python}.sh`).
  The Phase 5 driver compiles the gradle rollup before running
  UpdateJavaJson, so it hits the Java rollup issue.

User-callable wrapper scripts that compile cross-language code
(`bin/generate-hydra-java-from-java.sh`,
`heads/java/bin/inference-bench.sh`) **self-heal** — they call
`bin/sync.sh` themselves before invoking gradle, gated by
`HYDRA_IN_SYNC` to avoid recursion. See the next entry for the
convention. Warm-cache full sync is ~3 minutes; cold-cache is whatever
a real first build takes.

> The `/test X` skill (#387, shipped) owns the right pre-sync scope
> automatically. When invoking the sync yourself, prefer
> `bin/sync.sh --hosts X --targets all` over the host-only wrapper
> whenever the downstream consumer compiles or tests cross-language
> code.

### Local `/sync` + `/bootstrap` don't run every CI step — green locally can still fail CI

CI's gating "Haskell tests (JSON build + consistency check)" job runs steps that a plain local
`bin/sync.sh` does **not**, so a clean local sync + green bootstrap is not proof CI will pass:

- **On-demand package regen** — CI runs `bin/sync-packages.sh hydra-pg/rdf/ext --targets java,python`
  (via `transform-haskell-dsl-to-json`), a separate executable with a *narrower* universe than
  `update-json-main`. A full `bin/sync.sh` never invokes it.
- **#469 consistency guards** — CI force-regenerates and diffs `dist/haskell/hydra-{java,python}`,
  and runs the JSON-content-invalidates-render gate. Local sync doesn't.

Three CI-red cycles in one session (poly-wrapper drift, `commentsFromFieldType`, `escapeJavaString`)
all hid in these CI-only steps and passed every local check first. When validating before a push:

- Reproduce the on-demand step locally: `bin/sync-packages.sh hydra-pg --targets java --no-tests`
  (then `hydra-rdf`, `hydra-ext`, both `java` and `python`) — fast on a warm tree.
- A `no such binding: hydra.java.serde.escapeJavaString` from `transform-haskell-dsl-to-json` means
  the native packages weren't loaded into that exe's inference universe (see
  `Hydra.Generation.loadNativePackageModules`).
- Symptom pattern: each fix tends to unblock CI to the *next* latent CI-only step, so a passing
  fix that makes CI run *longer* before failing is progress, not a new regression. Read the
  *active step* (`gh run view <id> --json jobs` → `steps[]`) to see how far it got.

### Wrapper scripts auto-sync; testers don't

Convention: any **user-callable wrapper script** that invokes a build
step requiring cross-language `dist/<lang>/hydra-*` trees must call
`bin/sync.sh` (or the narrowest sufficient `sync-*.sh`) itself, gated
by the env var `HYDRA_IN_SYNC`. `bin/sync.sh` exports `HYDRA_IN_SYNC=1`
around its own Phase 5 calls so those wrappers don't recurse.

**Testers** (`heads/<lang>/bin/test-distribution.sh`, anything labeled
"layer 2.5") deliberately do **not** self-sync — their contract is "the
distribution is already assembled". Sync responsibility belongs to the
calling layer.

Scripts following this convention today:

| Script | Prereq sync | Reason |
|---|---|---|
| `bin/generate-hydra-java-from-java.sh` | full `bin/sync.sh` | gradle build imports every per-language `dist/java/hydra-*` |
| `bin/generate-hydra-python-from-python.sh` | `bin/sync-python.sh` | self-host driver only reads `dist/python/hydra-{kernel,python}` |
| `heads/java/bin/inference-bench.sh` | full `bin/sync.sh` | same gradle task as the Java generator |
| `bin/sync.sh` itself | n/a | sets `HYDRA_IN_SYNC=1` around its Phase 5 calls |
| `demos/bootstrapping/bin/bootstrap-all.sh` | scoped `bin/sync.sh` | pre-sync derived from `--hosts`/`--targets` |
| `bin/run-inference-bench.sh` | `bin/sync-bench.sh` | hydra-bench is opt-in; not part of default sync |

When adding a new wrapper that compiles cross-language code, follow the
same pattern. When in doubt, prefer a full `bin/sync.sh` call over a
scoped one — warm-cache sync is cheap and being too narrow is what made
this bug class possible in the first place.

### Verify "pre-existing" claims against the fork point

When a change surfaces a test failure, do not call it pre-existing
without reproducing it on the fork point. The test for pre-existing
is *can the unchanged baseline reproduce the failure?* — not *does
the failure look unrelated to my changes?*. A change that exposes a
previously-hidden failure (e.g. by loading tests that were silently
skipped before) registers as a regression at the
`bin/sync-packages.sh` exit-code level, even when the underlying bug
is older.

### Cross-worktree sync contention can multiply sync time 10×+

Two worktrees running `bin/sync.sh` simultaneously share GHC, Stack, the
machine's CPU, and (transiently) the same `.stack` global cache. A sync
that completes in a few minutes solo can stretch to an hour or more with
a sibling sync competing — and worse, two concurrent `stack build`s can
race the shared package DB and fail at link with no clear error, or drive
the box into OOM. **As of #730 this is now serialized automatically** by the
`bin/with-stack-slot.sh` `flock` mutex (see the next section): the second
Haskell build simply *blocks* on the slot until the first releases, instead
of racing. You no longer need to hand-scan for sibling syncs before starting
one — just run it and it queues. (Non-Haskell work — Java/Gradle, Python,
TypeScript — does not take the slot and still runs concurrently, which was
the point.)

### The shared `~/.stack` build slot (#730)

Every worktree shares one `~/.stack` (`STACK_ROOT` is unset), so concurrent
`stack build`s race on the global package DB. `bin/with-stack-slot.sh`
serializes them: it holds an exclusive `flock(2)` on `~/.hydra-stack-slot.lock`
for the whole child process tree (fd 9 is inherited), so a build three wrappers
deep still holds one slot end-to-end, and the slot **auto-releases the instant
the holder tree dies** — the key win over the old `pgrep`-based monitor, which
could neither prevent two agents both reading "clear" nor free a slot when a
holder crashed.

- **How builds acquire it:** the Haskell-building entry points self-re-exec
  through the wrapper via a guard at the top
  (`if [ -z "${HYDRA_STACK_SLOT_HELD:-}" ]; then exec .../with-stack-slot.sh -- "$0" "$@"; fi`).
  Wrapped: `sync.sh`, `sync-haskell.sh`, `test.sh`, `test-distribution.sh`,
  `run-bootstrapping-demo.sh`, the `test-*` regression harnesses, and the
  occasional `prepare-release.sh` / `regenerate-lexicon.sh` / `run-inference-bench.sh`
  / `sync-bench.sh`. INTERNAL scripts (`transform-json-to-target.sh`,
  `assemble-*`, `cold-seed-*`, `verify-*`, `update-json-*`) need NO guard — they
  inherit the slot from the wrapped parent.
- **Reentrancy:** the exported `HYDRA_STACK_SLOT_HELD` marker makes a wrapped
  parent calling a wrapped child pass straight through instead of self-deadlocking
  on a second `flock`. Wrapping both an entry point and an inner step it calls is
  therefore safe.
- **Who holds it:** `cat ~/.hydra-stack-slot.lock.holder` (pid + worktree + label
  + cmd). A blocked caller prints this automatically.
- **Queue order:** first come, first served, with a priority tier (`--priority`, `--boost`, `--pin`) that is
  itself first come, first served (#672). Waiters hold tickets in `~/.hydra-stack-slot.lock.queue.d`; a crashed or
  killed waiter's ticket is pruned by the next scan. `bin/with-stack-slot.sh --lanes` lists each lane's queue in
  the order the slot will be granted. Waiters running a pre-queue copy of the script (an unrebased worktree) are
  placed by start time; old *priority* waiters can still win a race until those copies are gone.
  `bin/test-stack-slot-queue.sh` tests the ordering.
- **Force-break a wedged holder** (coordinator override): `fuser -k ~/.hydra-stack-slot.lock`
  kills whoever holds it — use with care; a live-but-slow build is not wedged
  (sample %CPU before killing).
- **Escape hatch:** `HYDRA_STACK_SLOT_BYPASS=1 <cmd>` runs without the lock (logs a
  warning). For one-off local runs only; never in the fleet.
- **Bounded wait:** `--timeout N` returns 124 on timeout (mirrors coreutils
  `timeout`); the default blocks indefinitely.
- **CI is unaffected:** each CI runner has its own `~/.stack` (a fleet-of-one), so
  the first acquire succeeds instantly.

### Phase 5 Java self-host wedging at "typed-so-far" — fixed in #372, but watch for regression

[#372](https://github.com/CategoricalData/hydra/issues/372) is fixed: Phase 5's
`[hydra-java] 8 write / 8 infer / 142 typed-so-far` step now completes in ~24s. If you see
it pinned at ~100% CPU for *tens of minutes* again, the cause is a regression in the Java
coder's laziness emission (eager `let`-bound `cases` defaults defeating thunking), not the
old latent cost — investigate the coder, don't wait it out.

A change that touches no java/python *coder* source does not need Phase 5 to re-run. Phase 5's
output is a pure function of the `hydra.{java,python}.*` coder sources; a kernel or
`hydra.core.lib.*` edit leaves that output identical to the prior green sync, so the committed
`coder.json` already *is* the validated Phase-5 result. Validate such a change with
`bin/test.sh` (which compiles/runs generated target code, not the slow self-host inference)
rather than fighting a Phase-5 wedge.

### Bootstrap "Could not find module" early in compile is usually transient

When `/bootstrap` reports a path failing at module 1-of-N with
`Could not find module 'Hydra.Core.Model'` or similar dep-not-built errors
on generated files that clearly exist on disk, the cause is almost
always transient: parallel stack lock contention or OOM from
concurrent host syncs (Java/Python/Haskell building at once). Re-run
that single path with
`bin/run-bootstrapping-demo.sh --hosts <H> --targets <T> --tag retry`.
Don't dig into the generated source first.

### Stage 7 freshness filter is defeated by per-package assemblers

`bootstrap-from-json`'s Stage 7 reads the per-target digest at
`<outBase>/<pkg>/src/<sourceSet>/digest.json` to skip re-inferring fresh
modules. But every per-package `assemble-distribution.sh` runs
`rm -f "$OUTPUT_DIGEST_MAIN"` (and the test analog) immediately before
invoking bootstrap-from-json, so Stage 7 always sees an empty digest and
keeps all modules. Stage 7 only delivers its speedup to direct callers like
`heads/haskell/bin/sync-haskell.sh`. If you're trying to make a per-package
sync faster by leaning on Stage 7, you're chasing a ghost — fix the digest
ordering or the upstream cache instead.

### `dist/` is mixed generated + hand-written content

Three categories of files coexist under `dist/<lang>/<pkg>/src/{main,test}/<lang>/`:

1. Generator output from `bootstrap-from-json` (most files).
2. Hand-written runtime support **overlaid in** from the top-level `overlay/<lang>/<pkg>/`
   tree (#418): for Haskell by `sync-haskell.sh`, for Java/Python by `copy-kernel-runtime.sh`
   (Step 0 of `assemble-distribution.sh hydra-kernel`). E.g. Java `hydra/core/overlay/java/Adapters.java`,
   `hydra/core/overlay/java/{util,dsl}/...`; Haskell `Hydra/Settings.hs`, `Hydra/Core/Overlay/Haskell/Lib/*`.
   Canonical edit point is `overlay/<lang>/`, NOT `dist/` (and no longer `heads/<lang>/src`
   for the big three). TypeScript still copies from `heads/typescript/src` pending migration.
   NOTE: every `dist/<lang>/` tree is gitignored, so the overlaid copies never show up as tracked.
3. Hand-written skip-emit stubs whose namespace appears in
   `testSkipEmitModuleNames` (currently `hydra.core.test.testEnv`): `dist/haskell/.../Hydra/Core/Test/TestEnv.hs`
   and each other host's `test_env`/`testEnv` equivalent. The generator deliberately does NOT write
   these; they're hand-written bridge modules that the generated test_graph imports. Canonical source
   for each lives under `overlay/<lang>/`, overlaid into the gitignored `dist/<lang>/` on each sync —
   same pattern as category 2 above.

Any pass that walks the dist tree (prune, manifest, copy) has to keep all
three categories alive. The mechanism for protecting (2) is the
`--keep-paths-from` manifest emitted by `copy-kernel-runtime.sh --manifest`;
the mechanism for (3) is to include skip-emit namespaces in the keep set
(via the pre-filter `testModsForKeep` in bootstrap-from-json).

### The head must NOT compile the overlay runtime directly (#418)

The hand-written kernel runtime for the big three lives in `overlay/<lang>/hydra-kernel/`
and is overlaid into `dist/<lang>/hydra-kernel/` by sync. **A head must compile that runtime
from exactly one place — the `dist/` copy — never also from `overlay/`.** Two consequences if
you forget:

- **Double-compile now.** The Haskell head's `package.yaml` already lists
  `../../dist/haskell/hydra-kernel/src/main/haskell`. Adding `overlay/haskell/hydra-kernel/...`
  as a *second* source-dir makes GHC see every runtime module twice ("module appears in multiple
  files"). hpack source-dirs are **directory-granular** (no per-file include/exclude), which is
  exactly why the runtime had to be relocated into a dedicated `overlay/` tree rather than
  excluded in place — the trick Java/Python use (Gradle/hatch file-level `include` lists in the
  rollup) does not translate to hpack.
- **Dependency conflict later.** When a head switches to a versioned `hydra-kernel-0.16.x`
  package dependency (#370), that dependency *provides* `Hydra.Settings`, `Hydra.Core.Overlay.Haskell.Lib.*`,
  etc. If the head also compiled a local copy, you get a multiple-provider clash. Compiling only
  from the dist copy keeps the switchover conflict-free.

Corollary for the **bootstrap** (`demos/bootstrapping/bin/setup-<lang>-target.sh`): these stitch
a flat single-tree build, so they must overlay the runtime from `overlay/<lang>/hydra-kernel/`
(not from `heads/<lang>/src`, which no longer holds it for the big three). Forgetting this is a
silent "Could not find module Hydra.Settings / hydra.core.lib.* not found" at bootstrap compile time.

Corollary for a **bare `stack build`**: because the overlaid `dist/haskell/.../Hydra/Core/Overlay/Haskell/Lib/*`
copies are *gitignored*, a freshly-checked-out (or freshly-synced-elsewhere) worktree may not have
them on disk yet. A direct `stack build` then fails with `Could not find module
'Hydra.Core.Overlay.Haskell.Lib.Strings'` (often surfacing first in a downstream consumer like
`dist/haskell/hydra-ext/.../Yaml/Serde.hs`, not the kernel). This is **not** a code error — run
`heads/haskell/bin/overlay-kernel-runtime.sh` first (the sync scripts run it for you; a bare
`stack build` does not). Prefer `/sync-haskell` over a raw `stack build` when in doubt.

### `moduleFilePaths` is target-specific; Java is not 1-to-1

`Hydra.TargetFilePaths.moduleFilePaths target m` returns the paths a coder
would write for module `m`. Most targets (haskell, python, scala, go, all
lisp dialects) emit one file per module name via `Names.moduleNameToFilePath`
with a target-specific case convention. **Java is the outlier:** it emits
one file per top-level definition that passes `Predicates.isNominalType`
(filtering out type-only aliases) plus an `<Module>Elements` interface file
when the module has any term defs. Code that needs the path set for a
module — prune, manifest generation, future cache work — has to either call
`moduleFilePaths` or replicate this filter. Don't assume one path per
module.
### Cross-host C3-style renames: places to sweep beyond the schema

When a kernel type or field renames (Namespace→ModuleName,
Module.namespace→name, Projection.field→fieldName, etc.), the Haskell
compile catches the kernel-side and Java-side breakage cleanly. But
Python and Scala are looser — and bin/ scripts and string-literal
projection sites slip past the type checker. After updating the schema
and sync passes Phase 1, expect a second wave of issues in:

- **DSL bodies with stringly-typed projection paths.** Calls like
  `project("hydra.core.model.Projection", "field")` (Java),
  `_proj("hydra.core.model.Projection", "field", "proj")` (Python), and
  `Testing.java`'s `project("hydra.core.packaging.Module", "namespace")`
  encode the OLD field name as a literal. Inference fails late with
  `NoMatchingFieldError(field_name=Name(value='field'))`.
- **`[ModuleDependency]` lists with stray bare `ModuleName` entries.**
  e.g. `[LEXICAL_NS] + KERNEL_TYPES_NAMESPACES` after the C3 rename
  builds a list of mixed types; Python silently accepts it and inference
  later barfs with `'ModuleName' object has no attribute 'module'`. The
  fix is to wrap with `unqualified_dep(LEXICAL_NS)` — and to add the
  helper import. Two patches in `language.py` (only file affected for
  hydra-python).
- **`QualifiedName.namespace` accessors on host code.** Only the *type*
  renamed to `ModuleName`; the *field* on `QualifiedName` is
  `module_name` (Python) / `moduleName` (Haskell/Java/Scala). Code like
  `qname.namespace` in `phantoms.py` and equivalents needs the field
  rename, not the type rename.
- **`Packaging.un_namespace` / `Packaging.unNamespace` accessors.** Now
  `un_module_name` / `unModuleName`. Easy to miss in host runtime code.
- **`m.name.startsWith(...)` in Scala.** `ModuleName` is a wrapper, not
  a `String`. Needs `m.name.value.startsWith(...)`.
- **Regex literals in bin/ scripts.** `bin/lib/check-dsl-fresh.py` has
  patterns like `r'ns\s*=\s*Namespace\s*"..."'` that need updating to
  match the new type name. Any rename to a type that appears in a
  source-file regex anywhere under `bin/` is a candidate.
- **Heads runtime accessors.** `heads/python/src/main/python/hydra/`
  contains hand-written helpers like `generation.py:228` (filter on
  `m.namespace.value`) and `bootstrap.py` that all need the field
  rename — these are checked at *use* time, not import time, so they
  pass Python import but break Phase 1. (Since #418 the hand-written
  kernel *runtime* — `hydra/{lib,dsl,sources}`, `tools.py` — lives in
  `overlay/python/hydra-kernel/`, not `heads/python/src`; grep both.)

The full sync cycle for cross-host C3 took ~10 iterations before all
runtime callsites were caught; each iteration was a 15-minute sync
exposing the next callsite. After the schema-side sync passes Phase 1,
proactively grep across `packages/hydra-{java,python,scala}/src/`,
`heads/{java,python,scala}/`, `overlay/{java,python,haskell}/` (the relocated
hand-written kernel runtime, #418), and `bin/` for the OLD field/type name
before relying on sync to surface it.

A separate chicken-and-egg surfaces on **warm trees** after the rename
partially propagates: `dist/json/hydra-{java,python}/.../<lang>/*.json`
is owned by Phase 5 (#344), but Phase 2 reads those JSONs early to
assemble the Haskell dist for hydra-java / hydra-python. If the JSON
references the OLD type name but the kernel has the new one, Phase 2
fails with `bootstrap-from-json: ... no such element:
hydra.packaging.Namespace` before Phase 5 ever runs to refresh the JSON.

As of [#406](https://github.com/CategoricalData/hydra/issues/406) `bin/sync.sh`
**auto-heals** this: a Phase 1.5 gate (`bin/lib/check-java-python-json-fresh.py`,
keyed on the just-regenerated `dist/json/hydra-kernel/**.json`) runs between
Phase 1 and Phase 2, and on a staleness miss re-exports the coder JSON via
`update-json-main --include-java-python` before Phase 2 consumes it. So the
manual recovery below should rarely be needed now; keep it as a fallback (e.g.
if the gate's cache was hand-deleted or the executable is unbuilt):

1. Delete the cold-start sentinels:
   `rm dist/json/hydra-{java,python}/src/main/json/hydra/{java,python}/*.json`
2. Bust the Phase 1 freshness gate (otherwise Phase 1 short-circuits):
   `rm heads/haskell/.stack-work/phase1-input-cache.txt`
3. Re-run `bin/sync.sh`. Phase 1 sees the missing sentinels, sets
   `HYDRA_INCLUDE_JAVA_PYTHON=1`, regenerates the JSON from the Haskell
   DSL (which is the up-to-date source for the rename). Phases 2-4 then
   succeed; Phase 5 overwrites with the native generators' output.

Background: the trap (fixed by the #406 Phase 1.5 gate above) was that the freshness gate
keyed on file *existence*, not source digest, so a kernel rename could pass Phase 1 (Haskell
`stack test` green) yet deterministically break Phase 2. If the auto-heal gate is ever
bypassed, exporting `HYDRA_INCLUDE_JAVA_PYTHON=1` for the run is the direct manual lever (no
need to delete sentinels if you also drop `dist/json/hydra-{java,python}/build/main/digest.json`).

Stale `dist/<lang>/hydra-kernel/<old-type>.{java,py,...}` files are a
sibling symptom: `--prune-stale` in `assemble-distribution.sh` does NOT
detect renamed kernel types as stale (it only prunes files no longer
referenced *anywhere* in the manifest, and the file's basename is the
type name not a path). Manual `rm` is required; safe because the next
assemble regenerates the new-named file.

### Reordering record fields is a breaking change, and "same-set" records still fail to unify

Reordering the fields of a kernel record (e.g. `PrimitiveDefinition`,
`TermDefinition` in #369) is NOT cosmetic. Hydra's inference treats record
types as **order-sensitive**: `update-json` fails with `cannot unify
record{...} with record{...}` where both sides list the *identical* field
set, merely permuted. The culprit is a DSL-Term-literal *decoder* (in
`dist/.../Sources/Decode/*.hs`) that constructs the `Core.Record`
field-by-field in the old order — reorder those field blocks to match the new
schema. Encoders are safe (they `project` by name). Separately, every
*positional* constructor call breaks: the generated `Dsl.Packaging` builder
*function* (`termDefinition name metadata signature body`) and the 12
hand-written `PrimitiveDefinition`/`TermDefinition` sites
(`reference_primitivedefinition_handwritten_sites`) — Haskell flags these as
type errors, looser hosts don't. Full playbook + the `CaseStatement.cases ::
[Field] → [CaseAlternative]` new-carrier-type variant are in
[docs/recipes/extending-hydra-core.md](../docs/recipes/extending-hydra-core.md)
under "Reordering fields…" / "Introducing a new carrier type…".

### Deleting a `dist/json/<pkg>/build/main/digest.json` (Phase 2 missing-input handling)

Fixed in #414. Previously, `assemble_refresh_digest` in `bin/lib/assemble-common.sh`
was gated by `[ -f "$input_digest" ] && (cd ... && stack exec digest-check refresh ...)`.
Under `set -e`, a missing input digest made `[ -f ]` return 1, the whole `&& (...)`
return 1, and the calling `assemble-distribution.sh` died *silently* — no stderr, no
banner, no further packages. The symptom was `bin/sync.sh` Phase 2 exiting EXIT=1 after
the first package with no error and no Phase 3 banner.

`assemble_refresh_digest` now uses an explicit `if [ ! -f "$input_digest" ]; then
<named error>; return 1; fi`, so a missing input digest at refresh time aborts loudly
naming the missing path (it is a genuine upstream inconsistency at that point —
generation just consumed the input). `assemble_check_fresh` likewise pre-checks
explicitly and no longer `2>/dev/null`-suppresses digest-check's own cause-naming output.

Recovery is unchanged: when you nuke a `dist/json/<pkg>/build/main/digest.json` to force
regen, also nuke `heads/haskell/.stack-work/phase1-input-cache.txt` so the Phase 1 cache
miss regenerates the json digest via `update-json-manifest`. The difference post-#414 is
that a forgotten input digest now surfaces as a named error instead of a silent exit.

Documented in the build-system cache model
([docs/build-system.md §Cache files are not tracked](../docs/build-system.md#cache-files-are-not-tracked)).

### Post-merge bootstrap patches when cached binaries expect old field shapes

When merging a branch that renames a generated record field into a target
branch with a stale `.stack-work/` cache, source DSL changes propagate
cleanly but the cached `update-json-main` / `bootstrap-from-json` /
`digest-check` binaries still encode the *old* field shape. Running `/sync`
then fails in Phase 1 because the binaries can't decode the new JSON.

Two options:
- **Rebuild the binaries.** `stack build` from `heads/haskell/` is the
  clean fix, but it can be 20+ minutes and may itself fail if the kernel
  is mid-migration.
- **Bootstrap-patch the generated Haskell.** Edit
  `dist/haskell/hydra-kernel/.../Encode/<Type>.hs`,
  `Decode/<Type>.hs`, and any `Inference.hs` call sites so the binary's
  expected field names match. The patch is overwritten by the next clean
  regeneration once the kernel is stable, so it's bootstrap-safe.

During the #368 merge the second path was needed because every patch
attempt to rebuild triggered another wave of kernel-source changes. Trace
the binary's expected shape by reading the relevant
`Sources/Encode/<Type>.hs` and `Sources/Decode/<Type>.hs` at the merge base.

### Stale per-module export cache can serve old-format JSON after a merge

`verify-json-kernel`'s **per-module** cache
(`heads/haskell/.stack-work/verify-json-kernel-per-module-cache.json`) is distinct from the
universe-wide step cache (`verify-json-kernel-cache.txt`). After merging a branch that changed
the JSON *format* (e.g. #520's compact unit-variant form), this per-module cache can register a
high hit rate (e.g. "97 hits / 98 modules") and **skip regenerating** the decode/encode modules,
leaving the committed `dist/json` in the old format. The Step 3 verify then triggers a reconcile
(`update-json-kernel`) that re-infers in a narrow scope against that stale JSON and fails with a
misleading `Type inference failed: no such binding: hydra.<module>.<name>` (seen:
`hydra.decode.core.type`) — even though the binding genuinely exists. This is the rare case where a
stale cache *does* surface as a correctness-looking failure, not a clean miss.

Fix: clear the stale export/verify caches and re-sync so all modules regenerate honestly —
`rm -f heads/haskell/.stack-work/{verify-json-kernel-per-module-cache.json,verify-json-kernel-cache.txt,java-python-json-cache.txt,bootstrap-from-json-cache.txt}`
plus the `dist/json/**/build` digests. Keep `haskell-test-cache.txt` (the test build stays valid and
is slow to rebuild). The full Step 2 export's success (it writes the JSON before Step 3 verify) is
the tell that inference itself is fine and the failure is in the cache-skipped reconcile path.

### `stack build` may relink stale executables even with fresh `.hi` files

Editing a file in `dist/.../Hydra/<Mod>.hs` and running `stack build`
sometimes recompiles the module (fresh `.hi` mtime) but does *not* relink
downstream executables. The executable in
`.stack-work/install/.../bin/<exe>` keeps its old behavior even though the
.hi files have changed. Symptom seen on this branch: a patched
`Hydra/Show/Errors.error` was not visible to `update-json-kernel` after a
clean `stack build`; the old "inference error" message kept appearing.

Fix: `find .stack-work -name <exe> -type f -delete && stack build`. The
forced relink restores the expected behavior. Suspect this any time a
binary's behavior contradicts source you know you edited.

### A version bump forces a full `.stack-work` recompile on the next sync

Bumping the version (now `hydra.json:currentVersion` → propagated by
`bin/bump-version.sh` into `heads/haskell/package.yaml`) changes the
`hydra-N.N.N` package id, which invalidates the entire `.stack-work` build:
the next `/sync-haskell` or `/sync` recompiles all ~782 modules from scratch
(20–30+ min on a cold tree), even though no Haskell source changed. This is
expected, not a regression — the log shows `hydra-0.16.0: unregistering` /
`Configuring hydra-0.16.1...` at Step 1. Budget for it when verifying a
version-touching branch; a no-op sync after the bump still pays the full
compile once, then warms.

### Version state lives in `hydra.json`, not a `VERSION` file (#347)

The standalone `VERSION` file was retired in #347. `hydra.json` now holds
`currentVersion` (the release version, propagated by `bin/bump-version.sh`)
and `hostVersion` (the published-host version the build cache keys off, bumped
by `bin/bump-host-version.sh`; optional per-host `hostOverrides`). Read
either via `bin/lib/hydra-packages.py current-version` / `host-version <pkg>`.
The per-target generator stamp's `component_identity` returns `host:<pkg>:<ver>`
for published hosts (so local source edits don't bust the Layer-2 cache) and a
content hash otherwise (the migration shim). See `docs/build-system.md`.

### The full-matrix `/bootstrap all` has expected-fail cells — don't read them as regressions

`bin/run-bootstrapping-demo.sh --hosts all --targets all` is a **9 hosts × 9 targets** matrix
(every language ships an `invoke-<host>-host.sh`: haskell, java, python, scala, typescript, and the
four Lisp dialects — clojure, common-lisp, emacs-lisp, scheme; Emacs Lisp is still maturing as a
host). As of 2026-05, roughly a third of the cells fail **by design**, for reasons unrelated
to whatever change you are verifying:

- **Common-Lisp column (every host → common-lisp):** the `validate.packaging` cluster (~32 fails, all
  `validate.packaging` + one `inferModulesGiven`), tracked separately (was `bug_407`). Stale
  `struct-compat.lisp`-style packaging state, not your change.
- **`java-to-{scala,clojure,scheme,common-lisp,emacs-lisp}`:** the Java host coder either bails with
  `Unknown target: <lang>` (no emitter for that target) or crashes in `writeLispDialect`
  (`Generation.java`, a `ClassCastException`). Pre-existing Java-host emitter gaps.
- **`scala-to-{everything but scala}`:** the Scala host's cross-target emitters are immature —
  `Unknown target`, GHC "Could not find module" (emits coder DSL modules outside the kernel universe),
  or wholesale broken Java/Python (1000+ fails via a corrupt generated `TestSuiteRunner`). Scala
  self-hosts fine (`scala-to-scala` is green); only its *cross-emission* is broken.
- **`{haskell,java,python}-to-typescript`:** ~45 `common inference` type-class/collection failures —
  the TypeScript head-bud inference gap (#126). Zero primitive-level failures.

The reliable signal is the **diagonal-ish core**: every host → haskell/java/python/scala is green, and
haskell+python → the Lisp targets are green. When verifying a kernel/coder change, compare a failing
cell's *failure set* against this list; only a **new** failure category — or a failure in a green cell —
is a real regression. To attribute a suspicious cell, confirm it consumes `dist/json` via the named
host coder (so source edits to a *different* host's runtime cannot reach it), and grep the path's log
for the specific test families your change touches rather than the raw red/green status.

### Memory for code generation

`stack ghci` for Hydra DSL generation needs a larger heap than the default.
Use `stack ghci --ghci-options='+RTS -K256M -A32M -RTS'`,
or let the sync scripts handle it.

### `Too many open files` in user's local sync

`digest-check` opens every generated file to hash it.
On macOS, the default per-process FD limit is often 256, which `digest-check`
exceeds during a full sync.
If the user reports this error, recommend `ulimit -n 65536` before re-running.
The kernel limits (`kern.maxfilesperproc` ~ 245760) are far higher; only the
shell's `ulimit` blocks.

### Stale `dist/haskell` after a rebase over a kernel type change

`dist/haskell` is gitignored, so a rebase does not update it. After rebasing over a kernel type
change (for example #857's `Parameter` shape), `print-hydra-sources.sh` and any `stack build` fail
deep in GHC on missing or changed types, after the lane is already held. Before queueing, run
`python3 bin/lib/check-haskell-seed.py stale . <pkg>...` from the worktree root (no slot needed; it
prints one line per stale package); if it lists packages, reseed them
with `heads/java/bin/seed-dist-haskell.sh --packages <pkg,...>` (a flag, not a positional
argument) and re-apply the overlays, as `bin/sync.sh`'s seed block does. Put the check at the top
of any build script so a stale seed fails in seconds. (#850, #901, 2026-12-14.)

## Writing a coder / new target language

### Lazy primitives: detect head through TypeApplication erasure

When adding a new target-language coder, you'll need to wrap the lazy positions
of `ifElse`/`cases`/`maybe`/`fromMaybe`/`fromLeft`/`fromRight`/`findWithDefault`
in nullary thunks at call sites (see [Lazy evaluation and thunking](../docs/recipes/new-implementation.md#lazy-evaluation-and-thunking)).
To do that, your coder needs to identify the primitive being called by walking
the application spine and asking "is the head a `Term_variable` with one of these names?"

The catch: polymorphic primitives are wrapped in `Term_typeApplication` (and
sometimes `Term_annotated`) layers in the kernel JSON. A naive `Term_variable`-only
matcher will skip nearly every kernel call to `ifElse` (which is `forall a. Bool ->
a -> a -> a`) because the head is actually `TypeApp(Var "ifElse", T)`, not
`Var "ifElse"`. Your head-finder must erase those wrappers. Symptom if you forget:
debug markers show `name=NONAME argc=3` for every ifElse call and zero LAZY wrappings
get emitted, even though detection "works" for monomorphic functions like
`hydra.core.inference.inferTypeOfTerm`.

### Porting `hydra.core.lib.math.range` to a new host: it's inclusive

Haskell's `[a..b]` is **inclusive on both ends** and Hydra's `math.range`
follows that: `range 1 3 = [1, 2, 3]`, `range 1 1 = [1]`, `range 2 1 = []`.
The natural JS/Python loop `for i in a..<b` produces the exclusive variant,
which silently breaks anything that depends on it. The biggest surprise: the
kernel's `etaExpandTypedTerm` uses `range(1)(needed)` to generate fresh
variable names — an exclusive impl makes eta expansion a no-op for partial
applications, which in turn fails ~25 eta-expansion tests and any downstream
reduction that depends on canonical forms. Always derive the loop bound from
`<= b`, not `< b`.

### Porting CanonMap/CanonSet: `toList` must sort by original key, not by canonical string

The CanonMap/CanonSet trick stores entries keyed by a string canonicalization
(JSON-stringified). When implementing `toList`/`keys`/`values`, the temptation
is to sort entries by their canonical string for stability. This is wrong for
numeric keys: lex-sorting `"n:10"` and `"n:2"` puts `10` before `2`. Sort by
the original key (numeric for numbers, lex for strings) and only fall back to
the canonical string for object/structural keys. Symptom: topological sort
output and any `Map<Int, _>` test fixture comes out in lex order instead of
numeric order; downstream algorithms (SCC, eta expansion) that consume `keys`
also produce subtly wrong output.

### `binary` is represented differently in every host — match the coder, not a uniform buffer

When porting a primitive that takes or returns the `binary` type, the native impl
must use the representation that *that host's coder* emits, or file/byte I/O
silently produces empty/wrong results (no compile error). Confirmed: Haskell
`ByteString`, Java `byte[]`, Scala base64-`String`, Python `bytes`, Clojure
vector-of-ints `[65 66]`, Scheme vector `#(65 66)` (not a bytevector), Common
Lisp `#(65 66)`, Emacs Lisp `[65 66]`. Verify against a generated test that
passes a `binary` literal, or the host's `hydra.core.lib.literals` runtime
(`binaryToBytes`/`base64ToBinary`). Full table + the new-type-constructor
checklist (coder `encodeType` case for transparent wrappers, all type-walkers,
the adapter, `--local-host`, coder cache-busting) live in
[docs/recipes/adding-primitives.md](../docs/recipes/adding-primitives.md). This
is how `effect<t>` + `hydra.core.lib.{effects,files}` were added across all eight
hosts (#494).

### Primitive type schemes must carry class constraints

The kernel inference reads `typeScheme.constraints :: Maybe (Map TypeVariable
ConstraintSet)` for each primitive and threads those constraints through
unification. Built-in primitives like `hydra.core.lib.maps.lookup` carry
`(ordering k) =>`; `hydra.core.lib.lists.sort` carries `(ordering a) =>`;
`hydra.core.lib.equality.equal` carries `(equality a) =>`. Omit them (`constraints:
{tag: "nothing"}`) and inference still *runs*, but emits the wrong scheme
(no constraints) for downstream uses — tests like `(forall t0. (ordering t0)
=> ...)` fail because the actual scheme is missing the constraint clause. See
`overlay/java/hydra-kernel/src/main/java/hydra/core/overlay/java/dsl/Types.java` (`ORD`, `EQ`, `NONE`,
`constrained1..4`, `schemeOrd`, `schemeEq`) for the canonical per-primitive
constraint assignments to mirror.

### Kernel-loaded TypeSchemes encode polymorphism in the body, not the variables list

When loading TypeSchemes from `dist/json/hydra-kernel/`, polymorphic types
like `hydra.core.coders.Coder` arrive as `{variables: [], body: annotated(forall t0.
forall t1. record {...})}`. Inference reads `ts.variables` to know how many
type vars to instantiate, so a `variables: []` scheme is treated as
monomorphic and downstream nominal-type lookups fail with confusing errors.
At load time, walk `ts.body` through `annotated`/`forall` layers and promote
any forall-bound parameters up to `ts.variables`. Python does this via
`f_type_to_type_scheme`; TypeScript via `testEnv.collectForallVars`. Without
this step you'll see `<<inference error>>` for any term that case-matches on
a kernel union type (CoderDirection, etc.).

### Coder `encodeLiteral` must cover all six Literal arms

A `Literal` has six arms: `binary`, `boolean`, `decimal`, `float`, `integer`,
`string`. When writing a new target-language coder's `encodeLiteral`, you
must handle all of them (or at minimum, set the default to something that
crashes loudly rather than emitting a sentinel like `null` or `0`). The
binary and decimal arms are the easy ones to forget — most test fixtures use
strings/ints/floats. Symptom: source emission silently drops binary content
or decimal precision, and the runtime sees `value: null` (or `0`) instead of
the actual literal. Round-trip tests like `binaryToBase64 (binary "hello")`
fail with empty output. The TypeScript coder shipped this bug initially —
see commit `8a91da78e` for the fix template.

### Test runner should honor the `disabled` tag

The Hydra test fixtures include several inference tests intentionally tagged
`{value: "disabled"}` because they exercise unresolved upstream limitations
(let-polymorphism over-generalization, Y-combinator typing, etc.). A naive
test runner reports these as failures, masking real regressions. The Python
runner skips them via `is_disabled(tcase)`; new heads should mirror that
behavior.

### Adapter `cases` over a removed variant: keep remaining cases concrete

When removing a variant from a union (e.g., dropping `bigfloat` from
`FloatType`/`FloatValue`), an adapter like `prepareFloatType` that uses
`prepareSame` as a default needs explicit concrete cases for the
*remaining* variants — not `Nothing`. Without concrete arms, DSL
inference makes the rep function polymorphic (`forall t. t -> t`),
and Java codegen emits `Function<T0, T0>` which doesn't unify with
concrete `FloatValue` callsites. Symptom:
`incompatible types: Object cannot be converted to FloatValue` at the
adapter callsite. Fix: list each remaining variant with an explicit
`inject _Variant _variant_name` identity arm.

### Union-arm record names can collide with sum-ctor names after rename

Hydra generates two top-level Haskell names per union arm pointing at a record:
the sum-ctor `<Parent><ArmCamel>` (no underscore) and the arm's referenced
record type, named verbatim from the DSL source. If the DSL author chose a
record name like `Data_Apply` to keep it distinct from `DataApply` (the auto-generated
sum-ctor), stripping the underscore (`Data_Apply` → `DataApply`) causes GHC
"Multiple declarations" errors. Workaround: rename arm records using the
arm-then-parent convention (`Data_Apply` → `ApplyData`), matching the existing
Haskell/Java model style (`ApplicationExpression`, `RecordConstructor`).

### Hydra Core name collisions in target-language coder aliases

Target-language coder modules (e.g. `Hydra.Sources.Scala.Coder`) often re-export
arm constants via local aliases like `_FunctionType = Scala._FunctionType`. If a
local alias shadows a `Hydra.Kernel` export of the same name — and Hydra Core
exports many `_TypeFoo` / `_ExpressionBar` constants — GHC reports
"Ambiguous occurrence." Affected constants include `_FunctionType`,
`_LambdaType`, and (after renames in #297) `_Type_function`. Fix: drop the
local alias and qualify references with `Scala.` at use sites.

### Synthesized TermDefinitions must carry a TypeScheme

`moduleToSourceModule` and any other site that synthesizes a
`TermDefinition` wrapping a statically-typed term (e.g. `encoderFor _T @@ m`
of type `T`) must populate `termDefinitionTypeScheme` with that type, not
`Nothing`. If left as `Nothing`, downstream code that loads the module
(notably `bootstrap-from-json`'s synthesis pass) is forced to call
`inferModulesIO` to derive the type from a large encoded term, which on a
16 GB CI runner OOMs after Phase 3 ("Synthesized N encoder source modules")
with no log output before the watchdog kill.

Symptom: silent SIGKILL during the Haskell CI job's step 5 in the
post-synthesizer phase, ~15-25 min in. Fix: annotate at synthesis time
(see `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Terms/Generation.hs:583-591`
for the canonical pattern), and skip the downstream `inferModulesIO` call
since the type is already known. Bug #367 (#367's CI hang) was this.

## Kernel & DSL authoring

### Primitive registration

A primitive class can exist but be invisible at runtime if it isn't registered
in `Libraries.java` / `Libraries.hs` / `libraries.py` /
`Libraries.scala` / `libraries.clj`.

Two-tier check (post-#156): the **canonical registry** is the
`PrimitiveDefinition` in `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Lib/<Sub>.hs`.
The **host-side registries** (e.g. `Libraries.hs` `hydraLib<Sub>` lists)
pair each primitive's universal metadata with a native impl. A primitive
is "unknown" if either:
- The canonical `PrimitiveDefinition` is missing (validator-time error during sync).
- The host registry doesn't bind the name to a native impl (runtime "unknown primitive").

Always check both layers when debugging.

### Primitive definition list alphabetical-order trap

The kernel validator (`hydra.core.validate.packaging`) requires the
`definitions` list in each `Hydra/Sources/Kernel/Lib/<Sub>.hs` module to be
in lexical alphabetical order by primitive name. Numeric suffixes
sort lexically, not numerically: `bigintToInt16` < `bigintToInt32` <
`bigintToInt64` < `bigintToInt8` (because `'1' < '3' < '6' < '8'`).

The validator fails with `definitions out of order: <X> precedes <Y>`.

### Empty `description` field fails the documentation validator

`hydra.core.validate.packaging`'s documentation rule (`checkDefinitionDocumentation`)
flags any `PrimitiveDefinition` whose `description` is the empty string. The
description is a required field on the type but the validator treats `""` as
"undocumented". When using `toPrimitive` or `primNoDef`, always pass a
non-empty description.

### Definition.primitive arm: every Definition consumer needs updating

When adding `DefinitionPrimitive` to the `Definition` union, every site
that does `cases _Definition (var "def") Nothing [...]` with a missing
arm becomes a runtime crash (non-exhaustive pattern). Even with a
`(Just default)` fall-through, semantics are usually wrong for the
primitive arm. Sites to audit in `packages/hydra-kernel/src/main/haskell/Hydra/Sources/`:
`Analysis.hs`, `Environment.hs`, `Generation.hs`, `Validate/Packaging.hs`,
plus `Sources/Test/Generation.hs`. The original kernel migration left
these incomplete and surfaced as a `Non-exhaustive patterns in case`
crash inside `Validate/Packaging.hs:definitionName` during the first
sync after adding the first `hydra.lib.<sub>` module that emitted
primitives.

### `tryIncrementalInference` dirty set must be filtered by `targetMods`

`Hydra.Generation.tryIncrementalInference` takes two `[Module]` arguments:
`universeMods` (full type-resolution context) and `targetMods` (the
modules the caller is authorized to write). The two are not the same —
`update-json-main` deliberately excludes native-owned namespaces from
`targetMods` (currently `hydra.java.*` and `hydra.python.*` per #344;
those are produced by native generators under `bin/generate-hydra-{java,
python}-from-{java,python}.sh`, not by the Haskell DSL).

When extending the dirty-detection logic in `tryIncrementalInference`,
intersect the final dirty set with `targetMods` before partitioning. The
transitive-closure walk over `moduleDependencies` (added in #347) runs
on `universeMods` for correctness — modules outside `targetMods` can be
upstream of dirty modules — but only modules in both the closure *and*
`targetMods` should be re-inferred and re-written. Without this filter,
the legacy Haskell-DSL copies of native-owned packages clobber the
native generators' canonical JSON output on disk.

The `cleanMods` set (modules whose typed JSON is loaded for inference
context) should still span `universeMods \\ dirtyMods` — wider than
`targetMods` — so cross-package type references resolve.

### Schema-extending `hydra.core.packaging.Module` or `Package` ramifies into DSL term sources

`dist/haskell/hydra-kernel/.../Sources/Decode/Packaging.hs` and
`Sources/Encode/Packaging.hs` contain 1500–2000 line nested-AST Hydra
*Term* representations of the per-type encoders and decoders, generated
during a prior `bootstrap-from-json --synthesize-sources` run. They are
imported by `Hydra.Sources.Kernel.Terms.All` as `DecodeModule`/
`EncodeModule` and are part of `kernelTermsModules`, so `update-json-kernel`
infers them every run.

Adding a field to `Module` or `Package` (or reordering) is therefore
*not* a localized change: the new field must be threaded through the
DSL term AST in both files, with carefully-matched paren counts. Worse,
`update-json-kernel` may report success while emitting JSON that doesn't
match the on-disk source schema, because the term-DSL files encode their
own (now-stale) view of the schema.

The `comments`/`metadata` fields were added this way under #402 (now closed), in the
sequence: (1) reorder existing fields, (2) add the field, (3) populate. The takeaway for the
next such change: don't attempt it as a sidecar to unrelated work — the regen pipeline (the
term-DSL Encode/Decode sources above) must be updated in tandem.

### Lazy `readFile` keeps the handle open across a subsequent `writeFile`

Standard Haskell pitfall, but it specifically bit `readPerPackageDigest`
during #347: `readFile` returns a lazy String backed by an open handle,
which isn't closed until the string is fully consumed. If the caller
then immediately calls `writeFile` on the same path, the write fails
with "resource busy (file is locked)".

Fix: force evaluation of the read content before returning, e.g.
`length s \`seq\` return (parse s)`. The `parse` call alone is not
enough — laziness in the parser means the underlying string may not
be fully consumed even after parsing nominally completes.

Affects any `readDigest`/`readPerPackageDigest`/`readDigestV2`-style
function in `Hydra.Digest` that might be followed by `writeFile` to
the same path during a single `update-json-main` run.

## Host-specific (Java, Python, Scala, Lisp, TypeScript)

### Java rollup needs matching DSL exclude when target syntax is excluded

When `packages/hydra-java/build.gradle`'s `compileJava` block excludes a
generated subtree like `**/hydra/scala/**` because its types don't
type-check standalone, the matching `**/hydra/dsl/<lang>/**` must also
be excluded. After #297's `5032f8038` (regenerate
`Hydra/Dsl/<lang>/Syntax.hs` for every coder package), each coder package
emits a DSL wrapper at `dist/java/hydra-<lang>/src/main/java/hydra/dsl/<lang>/Syntax.java`
that imports `hydra.<lang>.syntax.*`. If the target syntax is excluded,
the DSL wrapper compile fails with "package hydra.<lang>.syntax does not
exist".

No language triggers this today: the `hydra/scala/**` exclude was removed in #409/#421 once the
Scala coder's Java emission type-checked standalone. Since #729 the DSL wrappers live under
`hydra/<lang>/dsl/` (namespace `hydra.<lang>.dsl.*`), so a future `hydra/<lang>/**` exclude
covers the wrapper as well.

### Stale per-dialect Lisp `struct-compat.lisp`

`heads/lisp/common-lisp/src/main/common-lisp/hydra/struct-compat.lisp` is
hand-generated by `gen-compat.sh` from the current `dist/common-lisp/...` tree.
After kernel-level renames (e.g., merging two Module fields into one),
re-run `heads/lisp/common-lisp/src/main/common-lisp/hydra/gen-compat.sh`,
or the loader's `hydra-defstruct` macro will short-circuit on the old constructor's
`fboundp` and skip defining the new accessor — leading to "function FOO undefined"
errors at test time.

`gen-compat.sh` is **not** run by `bin/sync.sh`, so a stale shim is invisible to a fully
green sync (which only runs Haskell `stack test`) — it surfaces only under the per-target
Lisp suites. When a field is *reshaped* (e.g. #402 collapsing `Module.description` into a
`metadata` record), the symptom is a runtime type error rather than "undefined": the
alist accessors still key the old field, so a `Maybe` value reaches list-typed code as
`EXCEPTION: The value :JUST is not of type LIST` in the `validate.packaging` tests.
Always run `bin/test.sh --no-sync clojure,common-lisp,scheme,emacs-lisp` after a
`PrimitiveDefinition`/`Module`/`Package` field-shape change. The same change must also
hand-update the per-dialect `prims.*` registries (now under
`overlay/<dialect>/hydra-kernel/`) and the `test_runner.*` registries (still under
`heads/lisp/`), which construct these records positionally and break the same way.

### Emacs Lisp regex needs `case-fold-search` bound to nil

Emacs' default `case-fold-search` is `t` in batch mode, which makes
character classes like `[a-z]` case-insensitive — `[a-z]` then matches `H`.
Hydra follows POSIX-ERE case-sensitive semantics. Every regex primitive
in `overlay/emacs-lisp/hydra-kernel/src/main/emacs-lisp/hydra/core/overlay/emacs_lisp/lib/regex.el` binds
`case-fold-search` to `nil` in its `let*`. New EL regex primitives must
do the same.

### Hand-written overlay runtime files clobber generated kernel
### modules with the same name

`heads/typescript/bin/copy-kernel-runtime.sh` copies the hand-written
overlay runtime `overlay/typescript/hydra-kernel/src/main/typescript/hydra/*.ts`
into `dist/typescript/hydra-kernel/src/main/typescript/hydra/`. If the
overlay tree contains a file whose name matches a generated kernel
module (e.g. `core.ts`), the copy SILENTLY OVERWRITES the generated
file. Symptoms: cascading TS2305 "Module 'X' has no exported member
'Term'/'Type'/…" at every site that imports kernel types from
`./core.js`, plus runtime "Cannot read .tag of undefined" because the
runtime's structural shape no longer matches what the kernel emits.

Fix: rename the hand-written file. In #126 the hand-written
`hydra/core.ts` was renamed to `runtime.ts`
(now `overlay/typescript/hydra-kernel/src/main/typescript/hydra/core/runtime.ts`);
the corresponding `copy-kernel-runtime.sh` loop was
updated. Any future head should pick a name that cannot collide with
the kernel's namespace (e.g. `hydra.<lang>.core`, `hydra.<lang>.context`,
etc.).

### dist trees need a `package.json` with `"type": "module"` for NodeNext

When a generated dist tree under `dist/typescript/hydra-kernel/` is
checked by `tsc --moduleResolution nodenext`, tsc walks up looking for
the nearest `package.json` to decide whether `.ts` files compile as
ESM or CommonJS. Without a `package.json` in the dist subtree, tsc
walks past the worktree root and lands on `/Users/<you>/package.json`
or fails entirely — at which point any `import.meta` reference fails
with TS1470 ("not allowed in files which will build into CommonJS
output"), and the runtime imports are treated as CJS.

`heads/typescript/bin/copy-kernel-runtime.sh` writes a minimal
`{"name":"hydra-kernel-dist","private":true,"type":"module"}` into
`dist/typescript/hydra-kernel/` for exactly this reason. Other heads
that grow a similar dist subtree need the same.

### TS coder: hand-edit the dist Syntax.hs to bootstrap a new AST node

Adding a new variant to a TS Syntax binding (e.g. `Expression_asExpression`
for #126) follows the standard Hydra bootstrap pattern but is non-obvious:

1. Add the variant to `packages/hydra-typescript/src/main/haskell/Hydra/Sources/TypeScript/Syntax.hs`.
2. Add the matching constructor + `_X` Name to
   `dist/haskell/hydra-typescript/src/main/haskell/Hydra/TypeScript/Syntax.hs`
   by hand (the dist file is generated, but stack-built coder/serde code
   that *uses* the new variant won't compile until the dist Haskell
   declares it).
3. `stack build hydra:lib` — compiles the coder/serde code.
4. `bin/sync-typescript.sh` — regenerates the dist Syntax.hs, overwriting
   the hand-edit. This step is required to keep the JSON canonical.

Step 2 will be reverted on every sync, so it's a per-edit ritual, not
a permanent patch. See [Extending Hydra core](../docs/recipes/extending-hydra-core.md)
for the general bootstrap pattern; the TS-specific wrinkle is just
that the AST lives in `Syntax.hs`, not the kernel.

### TS coder: `TypeEffect` is stripped by adaptation — use `isPure` to detect effectful primitives

The TypeScript language adapter strips `TypeEffect` wrappers during type adaptation:
`effect<map<K,V>>` becomes `map<K,V>`. Any attempt inside the TS coder to detect
effectful primitives by pattern-matching on `TypeEffect` on the adapted type will always
return `False`. The reliable signal is `primitiveDefinitionIsPure prim == False` (preserved
through adaptation). This matters when deciding whether to emit `f()` vs `f` for zero-arity
primitives: zero-arity pure primitives like `maps.empty` are values; zero-arity impure ones
like `getEnvironment`/`getTime`/`getWorkingDirectory` are thunks and must be called. The
check in `encodeTerm`'s `TermVariable` case is:
`Logic.and (primitiveArity prim == 0) (not (primitiveDefinitionIsPure (primitiveDefinition prim)))`.

### TS overlay: numeric type encoding — `uint32`/`int64` map to `bigint`

In TypeScript, Hydra's integer types encode as: `int32` → `number`, but `uint32`, `int64`,
`uint64` → `bigint`. When writing hand-coded overlay runtime files (e.g. `system.ts`),
use BigInt arithmetic for fields typed as `uint32` or larger. The generated `Timespec` type
has `nanoseconds: bigint` (uint32 in Hydra), so `getTime()` must return
`nanoseconds = nanosTotal % 1_000_000_000n`, not `Number(nanosTotal % 1_000_000_000n)`.
Mixing produces a `TypeError: Do not know how to serialize a BigInt` at comparison time in
`equality.ts`'s `JSON.stringify` fallback.

### TS `standardPrimitives()` must enumerate every primitive family

`overlay/typescript/hydra-kernel/src/main/typescript/hydra/core/overlay/typescript/lib/libraries.ts`'s
`standardPrimitives()` must include all primitive category functions (e.g.
`effectsPrimitives()`, `filesPrimitives()`, `systemPrimitives()`). If a category is
missing, the inference engine fails with "INFERENCE ERROR: failed" for any term that
references one of those primitives, because `Lexical.lookupPrimitive` cannot find the
name in the graph's primitive map. Symptom: 15+ common-suite inference failures for a new
primitive family with no other code errors.

### TS overlay lib files: relative import depth after #501 namespace rename

After #501 moved the overlay TS lib files from `overlay/typescript/hydra-kernel/src/main/typescript/hydra/lib/`
to `overlay/typescript/hydra-kernel/src/main/typescript/hydra/overlay/typescript/lib/`, all relative
imports inside those files need 3 levels of `../` to reach `hydra/`, not 1:

- `"../runtime.js"` resolves from old `hydra/lib/` to `hydra/runtime.js` ✓
- `"../runtime.js"` resolves from new `hydra/overlay/typescript/lib/` to `hydra/overlay/typescript/runtime.js` ✗ (doesn't exist)
- `"../../../runtime.js"` resolves from new path to `hydra/runtime.js` ✓

Similarly, `libraries.ts` imports of generated kernel modules (`core.js`, `graph.js`, etc.) that used
`"../"` (relative to the old `hydra/lib/` location, reaching `hydra/`) now need `"../../../"`.

Path arithmetic from `hydra/overlay/typescript/lib/`: `../` = `typescript/`, `../../` = `overlay/`, `../../../` = `hydra/`.

Since #729 the lib files live at `hydra/core/overlay/typescript/lib/`, and `runtime.ts` plus the
generated kernel modules (`model.js`, `graph.js`, ...) live in `hydra/core/`, so `"../../../"` now
reaches `hydra/core/` and the depth is unchanged.

Also: `copy-kernel-runtime.sh` must include `overlay` in its subpackage copy loop so the
`hydra/overlay/` subtree lands in `dist/typescript/hydra-kernel/`. Without it, `bootstrap.ts`
fails to resolve `./overlay/typescript/lib/maps.js`. And `setup-typescript-target.sh` must
copy `$HYDRA_TS_DIST/hydra/overlay/` into the bootstrap output dir alongside `hydra/lib/`.

### TS effectful test runner is reverted on every `origin/main` merge

`heads/typescript/src/test/typescript/test-suite-runner.test.ts` was extended in commit
`c74fe91b81` (#503) to support the `"effectful"` test-case variant (file I/O tests). However,
commit `7a20149da2` (the #501 overlay namespace rename, which landed in origin/main) accidentally
reverted this file to the 91-line version without effectful support. Because `7a20149da2` is in
origin/main's ancestry, every `git merge origin/main` will auto-resolve this file to the old
91-line version (Git picks the "merged" result from origin/main's perspective).

After every merge from origin/main, verify the runner has effectful support:
```
wc -l heads/typescript/src/test/typescript/test-suite-runner.test.ts
```
It should be 122 lines. If it's 91, restore from `c74fe91b81`:
```
git show c74fe91b81:heads/typescript/src/test/typescript/test-suite-runner.test.ts \
  > heads/typescript/src/test/typescript/test-suite-runner.test.ts
```
Then commit the restore. Without it, all effectful (file I/O) test cases fail because the
runner doesn't handle `tc.tag === "effectful"`.

## Testing & benchmarks

### `run-benchmark-tests.sh` Python leg needs `.venv`

`bin/run-benchmark-tests.sh` invokes `heads/python/.venv/bin/python -m
pytest` if that interpreter exists and falls back to bare `python3`
otherwise. The fallback usually lacks `pytest`, so every Python rep
exits with `No module named pytest` and writes a stub JSON — the
script then proceeds to other hosts and the wrapper still reports
exit code 0. Run `cd heads/python && uv sync` once before benching so
the venv exists.

### `bin/benchmark-dashboard.py` throws `KeyError: 'path'`

The per-host kernel-test JSON written by `run-benchmark-tests.sh` has
heterogeneous schema: Haskell only populates `summary.totalTimeMs`;
Python populates per-group `totalTimeMs`; Common-Lisp leaves most
fields zero. The dashboard assumes every group entry has a `path`
field and crashes mid-render. Until that bug is fixed, capture wall
time directly with a small driver script rather than relying on the
dashboard rollup.

### Sibling-worktree builds skew bench numbers

A heavy `stack`, `ghc`, `update-json`, `bootstrap-from-json`,
`UpdateJavaJson`, or `pypy3 -m hydra.bootstrap` running in any
other worktree easily takes load average from ~3 to 10+ on a
10-core machine. Haskell numbers in particular are very sensitive
because the bench step does its own `stack test` build. Before
running `bin/run-benchmark-tests.sh`, `bin/run-inference-bench.sh`,
or `bin/run-bootstrapping-demo.sh`: check `uptime` and
`ps aux | grep -iE 'update-json|ghc-9|bootstrap-from-json|stack
build|JavaSelfHost|hydra.bootstrap'` across all worktrees, and
either wait for sibling activity to clear or warn the user that
numbers will be pessimistic.

### No `/usr/bin/time` on the build machine

GNU `time` is not installed (no `/usr/bin/time`), so `/usr/bin/time -v` fails with rc 127, and a
lane hold that reaches it after a long build is lost. For a Haskell executable, use the GHC runtime's
own report (`+RTS -s`, which prints max residency, GC time and elapsed time); otherwise use the bash
`time` keyword, or Python's `resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss` for peak memory.
Check every tool a lane script calls with `command -v` at its top, before the first build step.

## Claude session dynamics

### Bash heredoc hangs in Claude shell snapshot

If a sync or other script hangs at a `cat >> file <<HEREDOC`-style construct
with a self-loop pipe (one bash process holding both ends),
the cause is usually `set -o onecmd` inherited from Claude's shell snapshot —
not a real bash bug.
Tests this way: run the same script directly from the user's terminal.
If it works there, the issue is the agent's shell environment, not the script.
Don't patch the script as a workaround;
ask the user to run the command from their own shell.

A second, intermittent form was seen on marvin7 during the 0.18.0 release, in a detached run (not the
agent shell): `verify-distribution.sh` hung writing a ~600-byte heredoc, and `sample <pid>` showed bash
blocked in `heredoc_write` → `write` on its own heredoc pipe. The same heredoc and sizes up to 21 KB did
not reproduce afterwards, so it looks load-related (pipe-buffer pressure on a busy machine). If a step
stalls with no CPU and no children, `sample` the bash process; if it is in `heredoc_write`, kill that
subshell (yours) and re-run the step. Prefer writing multi-line content to a file with the editor tool
over shell heredocs in agent commands.

### Background `stack build` exit code is masked by trailing pipes

Running `stack build ...; echo "EXIT=$?"` inside a `run_in_background:true`
Bash call returns `0` from the wrapper as long as the *final* command in the
chain succeeds — even if stack itself failed. The task-notification's "exit
code 0" reflects the wrapper, not stack. Always capture stack's exit into a
variable before any subsequent command (`stack build ... > /tmp/log; STACK_EXIT=$?; echo "STACK_EXIT=$STACK_EXIT"`),
then read the variable from the task output. Otherwise red builds look green.

### `pgrep` + frozen log doesn't mean `bin/sync.sh` died

During Phase 2's stack builds the parent `sync.sh` shell is blocked in
`wait` on a `stack exec ...` child, and stdout is buffered inside
GHC's runtime. The result: `pgrep -fl "<branch>.*sync"` can return
empty (the matching process at that moment is a child not matching
your filter) and `/tmp/<log>` can sit unmodified for many minutes,
while the sync is still happily compiling. Don't relaunch in panic;
that just produces a second contending sync. The authoritative "is it
still running" signal is the background-task completion notification.
If you must check directly, `pgrep -fl "stack\\|sync.sh\\|update-json"`
under your worktree CWD is more reliable than filtering on the branch
name.

### Bash CWD drifts across foreground `cd` and into background tasks

Documented in memory but worth surfacing here too:
- Foreground `cd /path && cmd` does *not* change CWD for the next
  foreground Bash call. The next call still runs in the worktree root
  (or wherever the shell snapshot left it).
- A foreground `cd` does *not* propagate to a `run_in_background: true`
  Bash invocation either.
- This bites `git`, `stack`, and any path-relative tool.

Default to absolute paths in Bash invocations. If you must `cd`, do it
inside the same single Bash invocation as the work it sets up for.

### `git reset --soft` after the user ran their own git commands

If you've been committing across a session, your mental model of HEAD
can lag behind reality. Common case: the user runs `git pull` (or
`git merge`) between your turns. Their merge commit becomes the new
HEAD, and `git reset --soft HEAD~` now undoes *their* merge, not the
commit you intended to amend.

Before any `git reset --soft HEAD~` (or `HEAD~N`), check `git log
-1 --oneline` and `git reflog | head -5`. If the most recent commit
isn't yours, stop and ask. Recovery is straightforward via the
reflog (`git reset --soft <sha-of-the-merge>`) provided you notice
quickly — but the safer rule is "verify before reset," not "recover
after reset."

### `tee /dev/stderr` truncates a log that stderr points to

`tee /dev/stderr` reopens `/dev/stderr` by path. When stderr is redirected to a file, that reopen
uses `O_TRUNC`, so it wipes everything already written, including the slot wrapper's queue and
holder lines. Combined with `set -o pipefail`, a `grep` that matches nothing (exit 1) in the same
pipeline then ends the script silently. Write diagnostics with `>&2`, or append to a separate file;
guard optional matches with `|| true`. (#849, 2026-12-14.)

### GNU `tar --exclude` wildcards match `/`

By default `*` in a `tar --exclude` pattern crosses `/`, so `--exclude='dist/java/*/build'` also
drops real source such as `dist/java/hydra-build/src/main/java/hydra/build/`. Use
`tar --anchored --no-wildcards-match-slash`. Before handing a bundle to anyone, extract it into a
scratch directory and compare per-tree file counts with the source, and check for absolute
(`find -lname '/*'`) and dangling (`find -xtype l`) symlinks: the TypeScript `dist` trees symlink the
kernel's `.ts` files with absolute paths, and `publish-npm.sh` relies on them being symlinks.
(0.18.2 publish bundle, 2026-12-14.)

### A hold-on-failure trap leaves a lane idle

A build script that keeps its lane on failure (so the author can fix and rerun inside the hold)
blocks every waiter until someone notices. Three lanes sat idle for 25-60 minutes this way on
2026-12-12/14. Either release on the first failure (the default), or arm a watcher (a Monitor on
the log) that fires within minutes on the hold line.
