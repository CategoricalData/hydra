# Hydra language support for VS Code

Syntax highlighting and basic editing support for [Hydra](https://github.com/CategoricalData/hydra)
textual-syntax files (`.hydra`) — the neutral notation produced by the kernel's
`hydra.core.print.*` functions and specified in
[`docs/specification/syntax.md`](../../docs/specification/syntax.md).

Hydra is a translingual programming language: write a program once, and use it as ordinary source code in numerous mainstream programming languages.
Its own kernel sources now live in `.hydra` files, so this extension exists to give that
source — and any `.hydra` you write — proper highlighting on first contact.

## Features

- **Syntax highlighting** via a TextMate grammar (`source.hydra`), derived directly from
  `syntax.md` §2–§3 (lexical structure, terms, types, type schemes) and §6 (module grammar):
  line comments (`#`) and structured doc comments (`##`, with `@key` metadata directives);
  JSON-style strings and escapes; backticked names; width/precision-suffixed literals
  (`42:int32`, `0.42:float32`, `NaN:float64`, `"…":binary`) and unsuffixed decimals; the
  reserved words of §2.7; the Unicode operators `λ Λ ∀ → ⇒ ⟨ ⟩` and their ASCII spellings
  `\x.` `/\t.` `forall` `->` `=>` `f.<T>`, plus the tokens `:= = : @`; and greedily-read qualified
  names, including the special dot handling in binder heads. The 0.18 forms (#857) are
  covered too: `case T x {variant binder = …}`, projection paths `Person/name` and unwrap
  `Length/`, construction `Person {…}` with or without a space, `map{…}` / `set{…}`, type
  parameters `type Pair a b`, curried primitive signatures with a trailing `where` (class names and
  their type variables are scoped), annotation maps `@{key = value}`, the `# hydra-syntax: 2` marker, reserved
  words as bare field names, name literals `&name` and unquotes `$x` / `$(…)` (#847).
- **Editing support** via `language-configuration.json`: `#` line-comment toggling, bracket
  matching and auto-closing for `()`, `⟨⟩`, `{}`, `[]`, `<>`, and auto-closing quotes and
  backticks.
- **Unicode input** (see below): type `\lambda`, `\to`, `\forall`, … and accept the
  completion to insert `λ`, `→`, `∀`. Snippets for the common forms (module header,
  definition, lambda, `let … in`, `case`) are included too.

Language intelligence comes from the Hydra language server
([#808](https://github.com/CategoricalData/hydra/issues/808)), whose first increment
([#836](https://github.com/CategoricalData/hydra/issues/836)) the extension starts over stdio when the
bundled server (`out/server.cjs`) is present.
Today the server implements **document formatting** (canonical form, via `Format Document`);
diagnostics are wired but not yet produced (they follow the module source-span work in #834).
Go-to-definition, hover and name completion are later increments.
Without the bundle the extension still provides highlighting, snippets and Unicode input.

## Unicode input

Every Unicode operator has an ASCII spelling (`\x.`, `/\t.`, `forall`, `->`, `=>`, `f.<T>`;
#857), but the canonical printer writes the Unicode forms. Two ways to type them:

1. **Abbreviation completion.** Type a backslash followed by a name and accept the
   suggestion:

   | Type | Inserts | | Type | Inserts |
   |------|---------|-|------|---------|
   | `\lambda` or `\l` | `λ` | | `\to` or `\r` | `→` |
   | `\Lambda` or `\L` | `Λ` | | `\Rightarrow` or `\R` | `⇒` |
   | `\forall` or `\all` | `∀` | | `\langle` / `\<` | `⟨` |
   | | | | `\rangle` / `\>` | `⟩` |

2. **Snippets.** The same prefixes are also available as plain snippets, plus structural
   snippets: `module`, `import`, `type`, `term`, `primitive`, `lambda`, `typelambda`,
   `let`, `case` (also offered under `cases`). They write the 0.18.2 canonical forms.

## The `.hydra` file-association clash

The `.hydra` extension is also used by the [hydra-synth](https://hydra.ojack.xyz/)
live-coding community for JavaScript sketches, and at least one VS Code extension associates
`*.hydra` with JavaScript. If your `.hydra` files open as JavaScript (or vice versa), pin the
association explicitly in your settings.

To treat `.hydra` as **Hydra** (this extension):

```jsonc
// .vscode/settings.json or user settings
"files.associations": {
  "*.hydra": "hydra"
}
```

To treat `.hydra` as **JavaScript** (hydra-synth) while this extension is installed:

```jsonc
"files.associations": {
  "*.hydra": "javascript"
}
```

Per-folder settings (`.vscode/settings.json`) override user settings, so you can keep Hydra
globally and opt a hydra-synth project back to JavaScript, or the reverse.

## Trying it out

The extension is not yet published (see [Publishing](#publishing)). To try it:

1. Install it. Either download the `hydra-language-vsix` artifact from a green "VS Code extension" CI run and
   run **Extensions: Install from VSIX…** in VS Code, or build it locally with `npm run compile && npm run package`.
   In IntelliJ, the TextMate Bundles plugin can load this folder (`editors/vscode`) directly.
2. Open [`samples/tour.hydra`](samples/tour.hydra), which uses every form the grammar highlights, and any kernel
   module, e.g. `packages/hydra-kernel/src/main/hydra/hydra/core/lib/maps.hydra`.
3. Check that:
   - type names, including type arguments such as `map k v`, have the type colour;
   - field names, union variants and `case` variants have the member colour, and branch binders the parameter colour;
   - literals with width suffixes (`42:int32`, `NaN:float64`), `where ordering k`, `@{…}` annotation maps, name
     literals (`&name`) and the `# hydra-syntax: 2` marker are picked out;
   - `\lambda` followed by Tab inserts `λ`, and the `module`, `case` and `primitive` snippets expand.

### Known limitations

A TextMate grammar sees one line at a time and knows nothing about types, so a few forms are approximate:

- A type variable outside a type keyword's arguments, as in `(x: x)`, has the plain variable colour.
- `map{f x = 1}` is coloured like a `case` branch.
- The braces after `case T x` and in `record{…}` / `union{…}` have no bracket colour.
- Hover, go-to-definition, diagnostics and name completion belong to the language server
  ([#808](https://github.com/CategoricalData/hydra/issues/808)), not this extension.

## Development

```sh
npm install
npm run compile        # typecheck + build the extension host (out/)
npm run bundle:server  # bundle the generated hydra-lsp server into out/server.cjs (needs dist/typescript/hydra-lsp)
npm run test:server    # LSP stdio smoke test against out/server.cjs
npm run test:grammar   # scope-assertion tests (tests/scopes/*.hydra)
npm run test:corpus    # snapshot tests against the kernel's own .hydra sources
npm run test:legacy    # snapshot tests against the frozen 0.18.1-syntax fixtures
npm run test:samples   # snapshot test of samples/tour.hydra
npm test               # both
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
`package.json` (it is not yet bumped by `bin/bump-version.sh`). Publisher ID, display name and icon are pending the Hydra branding issue
([#495](https://github.com/CategoricalData/hydra/issues/495)).

## License

Apache-2.0, matching the Hydra project.
