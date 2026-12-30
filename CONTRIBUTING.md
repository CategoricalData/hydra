# Contributing to Hydra

Thank you for your interest in contributing to Hydra.
This file exists so GitHub can surface the contribution entry point when someone opens an issue or pull request.

For the full contributor guide, see the
[Hydra wiki: Contributing](https://github.com/CategoricalData/hydra/wiki/Contributing).

Quick links:

- [Contributor setup](docs/contributor-setup.md) — install the toolchain tier you need.
- [Developer recipes](docs/recipes/index.md) — task-oriented guides for changing Hydra.
- [Build system](docs/build-system.md) — sync phases, generated artifacts, and caches.
- [Coding style](https://github.com/CategoricalData/hydra/wiki/Coding-style) — required conventions.
- [Textual kernel sources](docs/build-system.md#textual-sources-for-hydra-kernel-837) — the kernel is authored as `.hydra` files;
  edit the DSL twin too and run `heads/haskell/bin/print-hydra-sources.sh`.
- [Troubleshooting](docs/troubleshooting.md) — common build, sync, and test failures.
- [Governance](GOVERNANCE.md) — how decisions are made and how contributors earn more responsibility.
- [Code of Conduct](CODE_OF_CONDUCT.md) — expected standards of behavior in all project spaces.

Core expectations:

- Do not edit generated files under `dist/` by hand.
- Write new kernel code in `.hydra` only.
  If a module still has a Haskell DSL twin, edit both together (see `bin/verify-hydra-sources.sh`).
- If generated code is wrong, fix the generator or source DSL.
- Do not proceed past failing tests; investigate and fix the failure first.
- Keep changes focused, explain how they were tested, and follow the coding style.
- AI-assisted contributions must meet the same review, testing, and provenance standards as any other change.

## Picking an issue

Issues labelled `good first issue` or `help wanted` are open to external contributors.
Issues in a later release cycle than the current one are usually safe to take,
because the maintainers' agents work on the current cycle.
Comment on the issue before you start, so that nobody else duplicates your work.

You are welcome to open new issues.
A maintainer triages each one; it becomes part of a release when a maintainer assigns it a release milestone.
Until then it is a proposal, whatever its title or body says.

## Building and testing your change

Install the toolchain tier you need ([Contributor setup](docs/contributor-setup.md)),
then check what is present with `bin/check-env.sh`.
Or use the repository's devcontainer, which provisions the toolchain for you
([Devcontainers and Codespaces](docs/contributor-setup.md#devcontainers-and-codespaces)).

1. Run `bin/test.sh`.
   It regenerates the Java and Python distributions and runs their test suites.
   This is the minimum for every change.
   It needs the Haskell toolchain as well as Java and Python, because regeneration runs through Haskell.
   The first run in a fresh clone builds everything from scratch: expect about three hours and 10 GB of disk.
   Later runs reuse the caches and regenerate only what your change affects.
2. If you changed Haskell source (`packages/*/src/main/haskell/`, `heads/haskell/`),
   also run `stack test` in `heads/haskell/`, and do that first.
   In a fresh clone, run `bin/sync.sh --hosts haskell --targets haskell` instead:
   `stack test` alone fails there, because the generated `dist/haskell/` it compiles is not checked in.
3. If you changed a particular host or target, add it: for example `bin/test.sh java,python,scala`.

Pull-request CI runs the kernel test suite on every complete host.
For a first-time contributor, a maintainer must approve the CI run before it starts.
You do not need the full multi-host toolchain locally.

The empty `agents/` and `wiki/` directories are maintainer-only submodules.
Leave them uninitialized; the build does not need them.

## How pull requests land

Maintainers do not merge pull requests directly into `main`.
After review, a maintainer stages your pull request, often batched with others,
and runs the full validation cycle, including cross-host generation (`/bootstrap`), which CI does not run.
The batch then lands on `main` with your commits and authorship preserved.
If staging finds a problem, the maintainer reports it on your pull request.

## Working with an AI agent

Hydra is set up for AI coding agents.
[AGENTS.md](AGENTS.md) orients an agent to the codebase and links to the docs it needs.
Much of it also describes the maintainers' own agent fleet, which you do not have.
AGENTS.md tells the agent which parts to skip when it is working in an ordinary clone.

Point your agent at the issue and at this file.
The standards above apply to agent-written changes exactly as to any other:
the tests in [Building and testing your change](#building-and-testing-your-change) must pass,
generated files under `dist/` are never edited by hand,
and the pull request must say how the change was tested.
Do not change agent configuration (`AGENTS.md`, `CLAUDE.md`, `.agents/`, `.claude/`, `hydra-agents.json`) in a feature pull request;
propose such changes in an issue.
