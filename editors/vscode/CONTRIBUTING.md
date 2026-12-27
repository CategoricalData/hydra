# Contributing to the Hydra VS Code extension

User-facing documentation is in [README.md](README.md).

## Development

```sh
npm install
npm run typecheck      # tsc --noEmit
npm run compile        # bundle the extension host into out/extension.js (esbuild)
npm run bundle:server  # bundle the generated hydra-lsp server into out/server.cjs (needs dist/typescript/hydra-lsp)
npm run test:server    # LSP stdio smoke test against out/server.cjs
npm run test:grammar   # scope-assertion tests (tests/scopes/*.hydra)
npm run test:corpus    # snapshot tests against the kernel's own .hydra sources
npm run test:legacy    # snapshot tests against the frozen 0.18.1-syntax fixtures
npm run test:samples   # snapshot test of samples/tour.hydra
npm run test:activation # package a .vsix, unpack it without node_modules, activate it against a stub vscode
npm run test:guard     # formatting safety guard (comments, unprintable forms)
npm test               # all of the above except test:server
npm run package         # produce a .vsix
```

### Grammar tests

Three layers:

- **`tests/scopes/*.hydra`** — hand-authored `vscode-tmgrammar-test` scope assertions, the
  stable unit suite. Each file is itself valid `.hydra` (assertions ride on `#` comment
  lines). Covers forms the kernel corpus does not exercise: suffixed/binary/decimal
  literals, `let … in`, `case`, nominal sugar (`Name{…}` / `Name[…]`, #809), and the
  #811 operator sugar.
- **`tests/corpus/*.hydra` + `*.snap`** — snapshot tests run against a flat copy of every
  `.hydra` file found recursively under `packages/hydra-kernel/src/main/hydra/` (each module
  sits at the path spelled by its namespace). `npm run test:corpus:refresh` re-copies the
  sources and regenerates the snapshots; CI re-runs it and fails if they drift. This is the
  intended coupling: a change to `syntax.md` / the kernel sources breaks the grammar tests
  until the grammar catches up.
- **`tests/legacy-0181/*.hydra` + `*.snap`**: five kernel modules frozen at tag `0.18.1`, so the older notation
  (backticked reserved words, `λx.body`) keeps highlighting. `npm run test:legacy` checks them.

The grammar is the **single source of truth** for Hydra highlighting. The IntelliJ plugin,
the docs site (e.g. via Shiki) and a future GitHub Linguist entry can all reuse
`syntaxes/hydra.tmLanguage.json`.

## Publishing

Targets both the VS Code Marketplace and [Open VSX](https://open-vsx.org/) (which serves
VSCodium, Cursor and other editors). The extension has its own version number in
`package.json` (`bin/bump-version.sh` keeps it equal to Hydra's, 0.19.0). Publisher ID, display name and icon are pending the Hydra branding issue
([#495](https://github.com/CategoricalData/hydra/issues/495)).
