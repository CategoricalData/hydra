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
  matching and auto-closing for `()`, `⟨⟩`, `{}`, `[]`, and auto-closing quotes and backticks
  (`<` and `>` are comparison operators, so they are not treated as brackets).
- **Unicode input** (see below): type `\lambda`, `\to`, `\forall`, … and accept the
  completion to insert `λ`, `→`, `∀`. Snippets for the common forms (module header,
  definition, lambda, `let … in`, `case`) are included too.

### Language server: off by default

This release ships as a **highlighting and editing extension**; the language server is **disabled by default**
and is not included in the packaged `.vsix`.
Its only feature today is document formatting, which is still experimental
([#836](https://github.com/CategoricalData/hydra/issues/836), tracked in
[#1047](https://github.com/CategoricalData/hydra/issues/1047)).
A development build that bundles the server starts it only when you set `hydra.languageServer.enabled` to `true`
(reload the window afterwards).
Formatting then **refuses**, with a message saying why, to touch a document that contains `#` comments, unknown
`## @key` lines, or the forms the printer cannot reproduce (`quote`, `&name`, `>>`, `|>`), because formatting would
silently delete or rewrite them.
Diagnostics, go-to-definition, hover and name completion are later increments
([#808](https://github.com/CategoricalData/hydra/issues/808)).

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

The extension is not yet published; publishing waits for the maintainer's review and a final name
([#495](https://github.com/CategoricalData/hydra/issues/495)). To try it:

1. Install it. Either download the `hydra-language-vsix` artifact from a green "VS Code extension" CI run and
   run **Extensions: Install from VSIX…** in VS Code, or build it locally (see [CONTRIBUTING.md](CONTRIBUTING.md)).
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
- Hover, go-to-definition, diagnostics and name completion are not provided yet
  ([#808](https://github.com/CategoricalData/hydra/issues/808)).

## License

Apache-2.0, matching the Hydra project.
