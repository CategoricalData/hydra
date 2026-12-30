# Sync, build and bootstrap pitfalls

Known traps in the sync/build/bootstrap pipeline (stale `dist/`, scoped syncs, build slot, cache invalidation). See also [docs/agents/pitfalls.md](../../../../docs/agents/pitfalls.md).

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
([docs/release-workflow.md](../../../../docs/release-workflow.md)).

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
[docs/recipes/extending-hydra-core.md](../../../../docs/recipes/extending-hydra-core.md)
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
([docs/build-system.md §Cache files are not tracked](../../../../docs/build-system.md#cache-files-are-not-tracked)).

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
