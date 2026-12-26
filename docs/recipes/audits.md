# Audits

Hydra runs audits as a standing practice, in parallel with feature work: independent passes that look for defects
in what already exists, rather than adding to it.
They are part of production readiness.
Each kind below has found real bugs; most were found by someone not looking for that particular bug.

This page lists the kinds, how to run one, and what happens to its findings.

## Kinds of audit

| Audit | What it does | What it tends to find |
|-------|--------------|-----------------------|
| Formal modeling | Models Hydra's semantics in a proof assistant (Lean, Rocq) and tries to prove the spec's claims | unsound rules, missing side conditions, claims the code doesn't meet |
| Deep code review | Reviews one area end to end (a coder, a host runtime, the build) with a strong model | wrong edge cases, unchecked errors, host divergences |
| Security review | A dedicated pass over input handling, file and process access, untrusted data, secrets and permissions | injection, path traversal, unsafe defaults |
| Spec versus code | Lists what the code does that the specification doesn't say, and where the two contradict | spec gaps, and bugs where the code is wrong |
| Cross-host differential | Feeds the same edge-case inputs to every host's implementation of the same primitive or pass | divergences: wrong answers, exceptions where a value is required |
| Round-trip and idempotence | Checks properties over the real corpus in `dist/json` and the `.hydra` sources: print then parse, decode then encode, re-inference, re-running a pass | printer and parser bugs, non-idempotent passes |
| Performance review | Profiles the critical paths (JSON, inference, code generation, host primitives, the build) | super-linear algorithms, and correctness bugs along the way |
| Mutation testing | Injects small bugs into kernel functions and counts how many the kernel test suite catches | untested functions and branches, and real bugs found while writing the missing tests |
| Scaling | Times each primitive operation on every host at n and 4n, and flags exponents above the operation's expected complexity | per-operation copying and other super-linear costs the kernel's small inputs hide |
| Compiler and linter warnings | Runs each host's strictest checks (`ghc -Wall`, `scalac`, `javac -Xlint:all`, `tsc`, ruff, the Lisp compilers) over the generated code | non-exhaustive `case` expressions in kernel source, dead code, coder hazards |

General reviews catch security issues incidentally, but they're no substitute for the dedicated security pass.

## Running an audit

An audit is read-only, and it stays cheap:

- Audit workers never edit, commit, build or sync, and never run anything inside a worktree: a stray write such as a
  `__pycache__` file breaks other jobs.
  They copy what they need into their own scratch directory, and run Python with `python3 -I -B`.
- Every run finishes in minutes, on small inputs.
  A kernel-scale cost is extrapolated from small runs and labelled as an estimate, never measured with an hours-long
  job.
- Each audit gets its own brief: the area, what was already reviewed (so it isn't repeated), and the deliverables.

Practical points that made past rounds work:

- **Brief each worker with what earlier reviews found**, as a list, and say "skip these unless you find new reach";
  pointing at a folder is not enough.
- **Measure rather than read** for performance and denial-of-service claims: time a copied function at n, 2n and 4n,
  under a memory cap, and report the exponent.
- **Verify every cited file and line** with a fresh look at the source before ranking a finding.
- **Write each proposed test as an executable check** against an unmodified copy of the kernel before drafting it in
  `.hydra`; a check that never reaches the code it targets is caught at once.
- **Get tools from existing caches**, not by building: `ghc -fno-code` against a read-only stack snapshot checks the
  whole Haskell kernel in about 2 minutes.
  Under a memory cap, JVM compilers need `MALLOC_ARENA_MAX=2` and `-XX:+UseSerialGC`.
- **Watch shared state:** the kernel's file and system test groups share `/tmp/hydra-testing`, so never run them in
  parallel.
- **Re-justify documented trade-offs.** A comment saying a cost is deliberate records a past decision, often made
  for a prototype. Note its date and purpose, and check it against the current bar (Hydra is approaching 1.0)
  rather than accepting it.
- **Test asymptotics, not just today's workloads.** The kernel's own inputs are small, so a profile of them can hide an
  O(n) step per operation. Time each operation at n and 4n on every host, independent of how the kernel uses it.
- **Kill only by explicit PID**; a `pkill -f` pattern that matches your own command line kills your own shell.

The deliverables are a ranked report, with file and line evidence for each finding, and a set of issue drafts.

## Findings

- **Few issues.**
  Findings are grouped into as few issues as sensible, one per body of code that a single agent would fix in one
  worktree with one validation build.
  Each issue goes to the maintainer for approval separately, with its full draft.
- **Fixes come with tests.**
  Every fix lands with a test that fails before it and passes after; a cross-host finding becomes a kernel test case,
  so every host checks it from then on.
- **Security findings** are fixed quietly first.
  The public issue is filed after the fix lands, and the release notes name it as a security fix.

## When to run them

Any time, alongside other work.
On a fleet with a subscription quota, the last day or two before the weekly reset is the natural window for an audit
round, since that is when the unused quota is largest; see the hydra-agents
[quota pacing](https://github.com/CategoricalData/hydra-agents/blob/main/docs/quota-pacing.md#audits-the-standing-use-of-surplus-near-the-reset)
guide.
