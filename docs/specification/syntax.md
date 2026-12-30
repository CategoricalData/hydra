# Hydra textual syntax

**Status: Draft** · Part of the [Hydra specification](https://github.com/CategoricalData/hydra/issues/579) ·
Specification half of [#497](https://github.com/CategoricalData/hydra/issues/497)
(the parser and printer are implemented in the `hydra.core.parse` and `hydra.core.print` modules, under #497)

This document specifies the Hydra textual notation for terms, types, literals, and type schemes:
the presentation syntax used throughout the specification,
produced by the `hydra.core.print.*` kernel functions and consumed by `hydra.core.parse.*`
(term-level parsing, plus module-level syntax in §6; package-level syntax is out of scope — see
[#497](https://github.com/CategoricalData/hydra/issues/497)).
The grammar is unambiguous, with stated precedence, and is normative for both directions:
a conforming printer MUST emit text matching the canonical form (§4),
and a conforming parser MUST accept every production of the grammar (§3).

The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Named **provisions** (`HYDRA-SYN-…`, shown in bold at the head of a claim) follow the provisions
convention in [index.md](index.md#provisions).

## 1. The round-trip contract

**[HYDRA-SYN-ROUND-TRIP]** Every expression round-trips: parsing printed text recovers the original
term or type exactly, with everything semantically significant intact — including annotations. Only
non-significant surface may change on a round trip: whitespace, parenthesization, and comments.

Consequences:

- **[HYDRA-SYN-PRINTER-FAITHFUL]** The printer is always faithful: there is no lossy printer mode. If a
  term has annotations, the printed text shows them, and parsing recovers them.
  Display-oriented simplification (for example, stripping annotations for readability)
  is performed by transforming the term *before* printing — never by a lossy printer mode.
- Stacked annotations are structure: they print as nested and parse back as nested.
  The "outermost wins" aggregate view of annotation maps is a reader-side convention
  with no syntactic footprint.
- Binary literals carry their full payload (base64; see §2.6).
- **[HYDRA-SYN-SOURCE-SPANS]** Source spans are surface trivia, like comments: they are exempt from the
  round-trip contract. `parseTermWithSpans` wraps each parsed term node in a span-only annotation layer
  (reserved key `sourceSpan`, value a pair of `int32` codepoint offsets `(start, end)`, half-open) recording the
  text it was parsed from; the span excludes surrounding whitespace and comments. `parseTerm` returns the
  same term with these layers removed (`hydra.core.positions.stripSpans`), so `parse . print = id` is
  unaffected. A `SubtermPath` computed on the span-free term resolves against the span-annotated one
  (`hydra.core.positions.spanAtPath`), skipping span layers; if the node itself has no span, the nearest
  enclosing node's span is returned. `hydra.core.positions.offsetToPosition` converts an offset to a
  zero-based line and a UTF-16 column (Language Server Protocol convention; lines end at LF, CR, or CR LF).
  Types are covered the same way: `parseTypeWithSpans` wraps each parsed type node (atoms, postfix-annotated types,
  type applications, function types) in a span-only layer under the same reserved key, with function and application
  types spanning their first part through their last. `parseType` strips them
  (`hydra.core.positions.stripTypeSpans`), and `stripSpans` also strips spans inside the types a term embeds (lambda
  domains, type-application payloads, binding type schemes), so `parseTerm` leaves no span layers anywhere.
  A `SubtypePath` resolves against a span-annotated type with `hydra.core.positions.spanAtTypePath`, with the same
  nearest-enclosing-span fallback as `spanAtPath`. Type schemes and term signatures parsed at module level are
  span-free, and module-level parsing does not yet record spans.

## 2. Lexical structure

### 2.1 Whitespace

Whitespace between tokens is insignificant.
Terminal symbols never include leading or trailing whitespace.
Canonical spacing is specified in §4.

### 2.2 Comments

`#` begins a line comment, which extends to the end of the line.
`#` is only special outside string literals and backticked names.
Comments are whitespace-class:
the printer never emits them, and they are lost on a round trip,
exactly like non-canonical whitespace.

### 2.3 Operators and tokens

Every non-ASCII token has an ASCII spelling, and the parser accepts both spellings everywhere the token
may appear (#857 R9); the ASCII spellings are permanent, not deprecated.
The canonical printer emits the Unicode spelling of each structural token, with one exception: a
quantifier inside a type (`Type.forall`) prints as `forall`.
The grammar in §3 and §6 writes each token in its printed spelling; read it as accepting either column below,
except for the bare `typeScheme` header described under the quantifier.

| Unicode | ASCII | Role | Printer emits |
|---|---|---|---|
| `λ` | `\` | term-level lambda binder | `λ` |
| `Λ` | `/\` | term-level type-lambda (System F) binder | `Λ` |
| `∀` | `forall` | universal quantifier (see below) | `∀` in a scheme header, `forall` in a type |
| `→` | `->` | function types and signature arrows; also kind arrows (reserved) | `→` |
| `⇒` | `=>` | constraint arrow of a scheme header | not printed: constraints print as a trailing `where` clause |
| `⟨T⟩` | `.<T>` | term-level type application; the ASCII `.<` must abut the term | `⟨T⟩` |
| `¬` | `!` | boolean negation (operator sugar, below) | the prefix form `logic.not x` |

**The quantifier.** `∀` and `forall` are two spellings of one token, and position decides what it builds:

- At the head of a term signature (`term f : ∀a. …`) or a primitive signature, it opens the scheme header,
  whose variables become the signature's type parameters.
- In a `type` definition, a leading `∀a, b.` or `forall a, b.` and declared parameters (`type Pair a b = …`)
  all build the same nested `Type.forall` chain, so the three spellings define the same type (#857).
  The definition's scheme carries no variables of its own.
- Anywhere else inside a type (`list (∀a. a → a)`), it is `Type.forall`.
- In a bare `typeScheme` (a let binding's `: (…)` ascription), only `∀` opens the header; `forall` there
  starts a `Type.forall` body.
  This keeps the round trip exact, because the printer writes a scheme with no variables and a `Type.forall`
  body as `forall a. …`.

The **term-level infix/prefix operator sugar**
(§3; arithmetic, comparison, boolean, pipeline — an abbreviation over
`hydra.core.lib.*` primitive applications) uses conventional ASCII tokens, since those operators
have no established Unicode spelling and an ASCII-free arithmetic/logic notation would be hostile to
authors. (`!` additionally admits the Unicode synonym `¬`.) The printer emits the arithmetic, comparison and boolean
operators, but never the pipeline `|>` (it parses to a plain application, so a printed application cannot be told from a pipeline).

| Token | Role |
|---|---|
| `@` | annotation marker |
| `/` | abutting projection path (`Person/name`) and postfix unwrap (`Meters/`); see §3 |
| `&` | name literal (§3); a single `&` is never an infix operator (only `&&` is, #811) |
| `$` | unquote, inside a quote only (§3) |
| `:=` | let bindings |
| `=` | fields and map entries |
| `:` | type ascription (lambda domains, literal suffixes, type fields) |
| `` ` `` | name escaping |
| `#` | comment start |
| `+` `-` `*` `/` | arithmetic operator sugar (§3; over `math.add`/`sub`/`mul`/`divide`) |
| `<` `<=` `==` `>=` `>` | comparison operator sugar (§3; over `ordering.*`/`equality.equal`) |
| `&&` `\|\|` `!` (`¬`) | boolean operator sugar (§3; over `logic.and`/`or`/`not`) |
| `\|>` | pipeline operator sugar (§3; `x \|> f` = `f x`) |
| `>>` | forward-composition operator sugar (§3; `f >> g` = `functions.compose g f`, #949) |

**Typing the Unicode operators.**
The ASCII spellings above are always accepted, but the printer writes `λ`, `Λ`, `∀`, `→`, `⟨`, and `⟩`,
none of which are on a standard keyboard.
The Hydra VS Code extension ([#806](https://github.com/CategoricalData/hydra/issues/806)) supplies
them through a Lean/Agda-style abbreviation: type a backslash followed by a name and accept the
completion — `\lambda` or `\l` inserts `λ`, `\Lambda` / `\L` inserts `Λ`, `\forall` / `\all` inserts
`∀`, `\to` / `\r` inserts `→`, `\Rightarrow` / `\R` inserts `⇒`, and `\langle` / `\rangle`
(or `\<` / `\>`) insert `⟨` / `⟩`.
The same prefixes are also available as plain snippets.
The extension's TextMate grammar (`source.hydra`) is the single source of truth for highlighting,
and is intended to be reused by the IntelliJ plugin, the documentation site, and a future GitHub
Linguist entry; editors without the extension can still enter these characters by any system input
method, since the operators are ordinary Unicode code points.

### 2.4 Names

A *bare* name is a nonempty sequence of dot-separated segments of alphanumeric characters,
each segment beginning with a letter other than `λ` or `Λ`
(so that a bare name never reads as a numeric literal, a lambda or a type lambda).
Outside binder heads, bare dotted names are read greedily as qualified names
(`hydra.core.model.Term` is one name).

A name may also be written in *backticked* form — `` ` `` … `` ` `` — using the escape set of §2.5
for its content, plus `` \` `` for a backtick.
The printer escapes a backtick and a backslash, but not `"`; the parser accepts every §2.5 escape.
The backticked form admits any name, including names that cannot be written bare.

**The general escaping rule: the natural structural reading always wins,
and a name is backtick-escaped exactly when its bare spelling would interfere with that reading.**
`λv:t0. body` binds `v` of type `t0` in `body`, with no marks.
The interference cases, and therefore the situations in which the canonical printer escapes a name, are:

1. the name contains characters outside the bare alphabet, or a segment that does not begin with a letter
   or that begins with `λ` or `Λ`;
2. the name is a reserved word (§2.7), outside a field position (§2.7);
3. the name contains a dot in a position where the dot is structural.

Case 3 concerns *binder heads*: the region between a binder (`λ`, `Λ`, `forall`, `∀`)
and the dot that terminates it.
Within a binder head, at bracket depth zero, dots are structural
and bare names are single dot-free segments.
A dotted name there must be escaped: ``λx:`hydra.core.model.Term`.body``.
Inside nested delimiters — `<…>`, `(…)`, or backticks — dotted names read greedily as usual:
`λx:list<hydra.core.model.Term>.body` needs no escaping.

> **Implementation note.** The current parser does not yet implement this binder-head rule for a lambda's domain
> type: it reads the domain as an ordinary type, with dotted names read greedily, so `λv:t0.body` reads `t0.body`
> as one name and fails. Until it does, a domain that ends in a name needs a space after the binder's final dot,
> `λv:t0. body`, which is how the printer writes every binder.

### 2.5 Strings

String literals use the JSON string syntax and escape rules,
exactly as specified in the [JSON wire format](json-format.md#string-escapes):
`\"` and `\\` always escaped; the five shortcut escapes `\b` `\f` `\n` `\r` `\t`;
`\u00xx` (lowercase hex) for remaining control characters;
all other characters emitted as literal UTF-8, with no `\/` and no surrogate pairs.
The same kernel code SHOULD serve JSON and textual printing and parsing of strings.

### 2.6 Literals

- **Booleans**: `true`, `false`.
- **Integers**: decimal digits with a mandatory width suffix — `42:int32`, `-7:int64`.
  Widths: `bigint`, `int8`, `int16`, `int32`, `int64`, `uint8`, `uint16`, `uint32`, `uint64`.
- **Floats**: digits with a mandatory precision suffix — `0.42:float32`, `2.5e10:float64`.
  Digit strings follow the JSON wire format's float rule:
  the shortest decimal representation that parses back at the value's precision
  to the exact IEEE 754 bit pattern; the printer never tidies its input.
  The non-finite sentinels are bare suffixed tokens: `NaN:float64`, `Infinity:float32`,
  `-Infinity:float64`; negative zero is written directly as `-0.0`.
- **Decimals** (arbitrary precision): a bare numeric literal with no suffix — `3.14`.
  The lexical form is exactly JSON's number grammar:
  an optional sign, integer digits, an optional fraction part, and an optional exponent part
  (`123`, `3.14`, `-0.5`, `1.2e9`, `6.02e-23`).
  An unsuffixed numeric literal is always a decimal;
  integer and float literals always carry a `:width` suffix.
  The canonical digit string is defined by the `printDecimal` primitive, which is
  **representation-faithful**: decimal values are scale-distinct (an integer coefficient
  plus a scale, so `1.10` and `1.1` are distinct values), coefficient digits are
  preserved exactly — trailing zeros included — and zero prints per its scale
  (`0`, `0.0`, `0.00`).
  Layout follows the ECMAScript `Number::toString` (§6.1.6.1.20) / RFC 8785 (JCS)
  thresholds and spellings:
  with `a` the adjusted exponent (decimal position of the leading significant digit),
  positional form when `−6 ≤ a < 21`,
  and exponent form otherwise (one digit before the point, lowercase `e`, always-signed
  exponent, coefficient digits preserved: `1.10e+30`, `6.02e-23`).
  `parseDecimal` is scale-preserving (`"1.10"` and `"1.1"` parse to distinct values) and
  accepts the full number grammar above.
  The JSON wire format's decimal encoding is this same form:
  the JSON printer and parser call `printDecimal`/`parseDecimal` directly.
  Exponent parts bind to the numeric token by maximal munch:
  `1.2e9` is one decimal literal, while `1.2 e9` is the application of `1.2` to the name `e9`.
- **Binary**: a base64 string with the `binary` suffix — `"aGVsbG8=":binary`.
  Standard base64 alphabet with padding, exactly as specified by the
  [JSON wire format](json-format.md)'s binary encoding.
- A `-` immediately abutting digits (no intervening whitespace) is part of a numeric literal
  (`-7:int64`, `-0.5`). The term grammar also has a binary `-` operator (§3, additive band), but,
  like every binary operator, it must be surrounded by whitespace and is recognized only at an
  operator boundary, after a complete left operand. So the literal reading wins at the tightest level:
  in `f -1:int32`, the `-1:int32` is a negative literal consumed as an argument by application
  (tighter than the additive band), not a subtraction; `a - b` and `a - 1:int32` are subtraction.
  (Before #811 there were no infix operators at all and `-` occurred only inside literals; the
  operator sugar of §3 is the sugar added by #811.)

### 2.7 Reserved words

The following bare names are reserved.
To use one as a name, write it backticked, except in a field position (below).

```
_ as bigint binary boolean case cases class decimal do effect either false
float32 float64 forall from given impure in import inject instance int8 int16
int32 int64 kind left let list map module none optional partial primitive
project quote record right set string term true type uint8 uint16 uint32 uint64
union unit unwrap void where with wrap
NaN Infinity
```

This includes the module-grammar keywords of §6 (`module`, `import`, `as`, `from`, `type`, `term`,
`primitive`, `impure`, `partial`) alongside the term/type grammar's own keywords (§3) — reserving
both sets globally, rather than only at each keyword's own syntactic position, keeps the grammar's
adjacency-based type/term application (§3) unambiguous at every definition boundary: a definition's
trailing type or term would otherwise be indistinguishable from an application that consumes the
next definition's keyword as an argument.
`class`, `instance`, `kind` and `with` are reserved for future use and have no production yet.
`lazy` is not reserved: it is a keyword only at the head of a signature parameter (§3, §6.1).

**Field positions (#857).** A name whose position is fixed by its head cannot be mistaken for an
application argument, so a reserved word may be written bare there:
a field label in a record, injection or `cases` block (`Term{unwrap = n}`, `cases(T){wrap wt = …}`),
the field of a projection (`CaseStatement/cases`), and a type field (`record{cases: list CaseAlternative}`).
The canonical printer writes these names bare and backtick-escapes them only when they are not bare names.
One exception keeps the bare-unit field shorthand of §3 unambiguous: a field written without `= term`
(meaning `= unit`) is escaped when it is a reserved word, since `Name{none}` reads as a wrap of `none`.

`_` is the wildcard.
It is written bare as a `cases` default branch's label (`_ = t`) and as a binder (`λ_. t`),
and the canonical printer writes it bare in both places.
Validation SHOULD reject `_` as a user field or variant name, since it would collide with the case-default
wildcard.

## 3. Grammar

Precedence, tightest to loosest:

1. postfix: `@` annotation, `⟨T⟩` type application
2. application: adjacency, left-associative
3. infix/prefix operator sugar (#811): `!`/`¬` prefix, then (tightest to loosest)
   `*` `/`, `+` `-`, comparison (`<` `<=` `==` `>=` `>`), `&&`, `||`, `>>`, `|>` — all looser than
   application and tighter than `→`, so `f x + g y` parses as `(f x) + (g y)`, and `a + b → c`
   parses as `(a + b) → c`. The relative order follows conventional precedence (arithmetic
   tighter than comparison, comparison tighter than boolean, pipeline loosest). `*` `/` `+` `-`
   `>>` and `|>` are left-associative; `&&` `||` are right-associative (matching `logic.and`/`or`'s
   short-circuit nesting). Every binary operator must be surrounded by whitespace on both sides
   (`a / b`, `a < b`, `x |> f`). Abutting `/` is reserved for projection paths (`Person/name`), and
   #857 applies the same rule to every binary operator for uniformity, so `a/b`, `a<b` and `a <b`
   are not operator expressions. Prefix `!`/`¬` abuts its operand (`!a`).
   `f >> g` is forward composition ("`f`, then `g`") and desugars to `hydra.core.lib.functions.compose g f`, so
   `f >> g >> h` is `compose h (compose g f)`. It binds tighter than `|>`, so `x |> f >> g` is `x |> (f >> g)`
   (as in Elm and F#), and looser than `||`.
   The parser accepts these and desugars immediately to the
   `hydra.core.lib.*` primitive applications below. The printer emits the operator form for exactly the saturated
   calls of `math.add`/`sub`/`mul`/`divide`, `equality.equal`, `ordering.lt`/`lte`/`gt`/`gte` and
   `logic.and`/`or`/`not` (parenthesizing by the precedence above: left-associative operands, right-associative `&&`/`||`,
   comparison operands one level tighter), and the prefix form for any partial or over-applied call; `|>` is never printed
   (it desugars to a plain application). Concat `++` is NOT yet included — it maps to two primitives
   (`strings.concat2`/`lists.concat2`) and needs type-directed resolution; tracked as a follow-up.
4. `→`: right-associative
5. binder bodies (`λ`, `Λ`, `let`, `forall`, `∀`): extend maximally to the right

`(` … `)` overrides precedence anywhere.
A parenthesized single term or type is grouping; with a comma it is a pair.

```
-- Terms (21 variants of hydra.core.model.Term)
term          ::= annotatedTerm | applicationTerm | caseTerm | doTerm | eitherTerm
                | injectTerm | lambdaTerm | letTerm | listTerm | literalTerm
                | mapTerm | optionalTerm | pairTerm | projectTerm | recordTerm
                | setTerm | typeApplicationTerm | typeLambdaTerm | unitTerm
                | unwrapTerm | variableTerm | wrapTerm
                | '(' term ')'
                | nameLiteralTerm -- SUGAR (#847)
                | quoteTerm       -- SUGAR (#847), inside quotes also unquote
                | operatorTerm   -- SUGAR (#811): infix/prefix operator + pipeline

annotatedTerm ::= term annot
annot         ::= '@' atomicTerm  -- postfix; printed abutting the left term (whitespace
                                  -- before '@' is accepted on input); the payload is atomic,
                                  -- so a larger payload is parenthesized: t@(f x),
                                  -- t@(m@{k = v}); common case: t@{description = "..."}.
                                  -- Chains left: x@m1@m2 =
                                  -- annotated(annotated(x, m1), m2)
applicationTerm ::= term term     -- adjacency; left-associative: add 1 2
caseTerm      ::= 'cases' '(' name ')' caseFields   -- the unapplied matcher; canonical.
                                                    -- The default handler, if present,
                                                    -- is the wildcard field '_', printed
                                                    -- LAST
                | 'cases' name caseFields           -- juxtaposed head (#857), accepted
                | 'case' name term caseFields       -- applied form (#809); canonical for
                                                    -- an applied matcher (#857 R3):
                                                    -- application(cases(name){…}) term
doTerm        ::= 'do' monadTag '{' doClause (',' doClause)* '}'  -- SUGAR (#811), parse-only
monadTag      ::= 'either' | 'list' | 'optional' | 'effect'
doClause      ::= name ':=' term | term   -- 'name := e' binds; a bare 'term' sequences
                                          -- (wildcard binder) or, if LAST, is the result
eitherTerm    ::= 'left' term | 'right' term   -- argument at postfix precedence: 'left x',
                                               -- 'left (f x)'; 'left(x)' is the same form
injectTerm    ::= 'inject' '(' name ')' termFields   -- exactly one field
                | 'inject' name termFields           -- juxtaposed head (#857), accepted
                | name sugarFields                   -- SUGAR (#809): one field;
                                                     -- disambiguated from a record
                                                     -- by the schema (union type)
lambdaTerm    ::= 'λ' lamBinder (',' lamBinder)* '.' term
                                               -- 'λa,b. T' desugars to 'λa.λb. T' (same nested
                                               -- Term.lambda chain); mirrors forall/∀'s
                                               -- multi-binder form. A comma inside a binder's own
                                               -- domain type ('λx:map<k, v>, y.') is consumed by
                                               -- that type, not mistaken for the next binder's
                                               -- separator -- the binder list only splits on
                                               -- commas the domain-type parser itself didn't
                                               -- consume. The canonical printer collapses a
                                               -- directly nested lambda chain back into one
                                               -- multi-binder form (not across an annotation or
                                               -- other wrapper, so the round-trip stays an
                                               -- identity).
                | 'λ' pattern '.' term          -- SUGAR (#811 Wave 3): destructuring lambda;
                                                -- 'λpat.body' = 'λp. let pat := p in body'
                                                -- (tried before the binder-list form)
lamBinder     ::= binderName [':' type]        -- domain type optional
letTerm       ::= 'let' binding (',' binding)* 'in' term
                | 'let' pattern ':=' term 'in' term   -- SUGAR (#811 Wave 3): destructuring let
listTerm      ::= '[' [term (',' term)*] ']'
literalTerm   ::= literal
mapTerm       ::= 'map' '{' [mapEntry (',' mapEntry)*] '}'
                                               -- canonical (#857 R7); 'map{}' is the empty map;
                                               -- a space before '{' is accepted
                | '{' '=' '}' | '{' mapEntry (',' mapEntry)* '}'
                                               -- headless forms, deprecated: removed in 0.20.0; '{=}' is empty
mapEntry      ::= term '=' term
optionalTerm  ::= 'given' term | 'none'       -- argument at postfix precedence, as for 'left'
pairTerm      ::= '(' term ',' term ')'
projectTerm   ::= 'project' '(' name ')' '{' name '}'
                | 'project' name name          -- juxtaposed form (#857), accepted
                | name '[' name ']'            -- SUGAR (#809): Person[firstName]; canonical
                                               -- when name's local part is not capitalized
                | name '/' name                -- SUGAR (#857 R13): Person/firstName; canonical
recordTerm    ::= 'record' '(' name ')' termFields
                | 'record' name termFields     -- juxtaposed head (#857), accepted
                | name sugarFields             -- SUGAR (#809): Person{a = 1, b}
setTerm       ::= 'set' '{' [term (',' term)*] '}'
                                               -- canonical (#857 R7); 'set{}' is the empty set;
                                               -- a space before '{' is accepted
                | '{' [term (',' term)*] '}'   -- headless form, deprecated: removed in 0.20.0; '{}' is the
                                               -- empty set; '=' in entries means map
typeApplicationTerm ::= term '⟨' type '⟩'      -- postfix
typeLambdaTerm ::= 'Λ' binderName (',' binderName)* '.' term
                                               -- 'Λa,b. T' desugars to 'Λa.Λb. T', same
                                               -- multi-binder treatment as λ above.
unitTerm      ::= 'unit'
unwrapTerm    ::= 'unwrap' '(' name ')'
                | 'unwrap' name                -- juxtaposed form (#857), accepted
                | name '[' ']'                 -- SUGAR (#809): Meters[]; canonical
                                               -- when name's local part is not capitalized
                | name '/'                     -- SUGAR (#857 R13): Meters/; canonical
variableTerm  ::= name                         -- also primitive references
wrapTerm      ::= 'wrap' '(' name ')' '{' term '}'
                | 'wrap' name term             -- juxtaposed form (#857), accepted; the
                                               -- term is at postfix precedence
                | name '{' term '}'            -- SUGAR (#809): Meters{100:int32};
                                               -- the term must NOT be field-shaped
                                               -- (a lone name is a one-field record,
                                               -- not a wrapped variable)

name          ::= bareName | '`' nameChars '`' -- backtick form per §2.4
binderName    ::= segment | '`' nameChars '`' | '_'
                                               -- bare names in binder heads are
                                               -- single dot-free segments (§2.4);
                                               -- '_' is the wildcard binder
                | '$' (segment | '(' term ')') -- unquote, inside a quote only (#847)

nameLiteralTerm ::= '&' name                   -- SUGAR (#847): a Name value, resolved
                                               -- against the module scope like a bare
                                               -- reference; no whitespace after '&'
                  | '&' stringLit              -- the string taken verbatim as a Name
quoteTerm     ::= 'quote' 'term' term          -- SUGAR (#847): the Term encoding of term
                | 'quote' 'type' type          -- the Type encoding of type; each argument
                                               -- at postfix precedence, as for 'left'
unquote       ::= '$' name | '$' '(' term ')'  -- inside a quote only; in term, type, or
                                               -- binder position (see the notes below)

binding       ::= name [':' '(' typeScheme ')'] ':=' term
                | pattern ':=' term             -- SUGAR, RESERVED (#811): destructuring
                                                -- let; no type ascription on a pattern
termFields    ::= '{' [termField (',' termField)*] '}'
termField     ::= fieldName '=' term
fieldName     ::= bareName | '`' nameChars '`' -- a reserved word may be bare here (§2.7)
caseFields    ::= '{' [caseField (',' caseField)*] '}'
caseField     ::= fieldName [binderName] '=' term   -- a binder ⇒ handler λbinder.term,
                | '_' '=' term                      --   else term as-is; '_' is the
                                                    --   default (no binder)
sugarFields   ::= '{' [sugarField (',' sugarField)*] '}'   -- #809; no whitespace
                                                           -- between name and '{'
sugarField    ::= fieldName '=' term | name   -- a bare 'name' ⇒ 'name = unit'

-- Destructuring patterns (SUGAR, #811 Wave 3, parse-only): a pattern stands for a single fresh
-- parameter immediately taken apart by a 'let', e.g. 'λ(x,y).body' desugars to
-- 'λp. let (x,y) := p in body', and the let binds the scrutinee once then each component. There is
-- no new AST node, so the printer does not reconstruct a pattern from the desugared let/lambda.
--   * PAIR '(x,y)': x := pairs.first p, y := pairs.second p  (no type info needed).
--   * TYPED RECORD 'TypeName{f1,...}': fi := project(TypeName){fi} p. The type name is REQUIRED —
--     it supplies Core.Projection's typeName (mirrors #809's 'Person{...}' construction /
--     'Person[field]' projection), so no inference/schema is needed at parse time.
-- The UNTYPED record form '{f1,...}' (no type name) is NOT yet supported: the context-free parser
-- cannot resolve the scrutinee's record type to pick the projection's typeName; it needs a
-- type-aware pass and is a deferred follow-up (tracked with nested-pattern matching).
pattern       ::= '(' name ',' name ')'              -- pair destructuring
                | name '{' name (',' name)* '}'      -- TYPED record destructuring; the leading name
                                                     -- is the record type; braces hold field names,
                                                     -- which double as the bound variable names

-- Infix/prefix operator sugar (SUGAR, #811): the parser desugars each operator
-- immediately to the primitive-application form shown, and the printer re-emits the operator form for
-- saturated calls of exactly these primitives (but never '|>', which is a plain application). Precedence/associativity are in this
-- section's table above. Each binary operator token must be surrounded by whitespace (#857; an
-- abutting '/' belongs to projection, and an abutting '.<' to type application). '-' as binary minus desugars to
-- math.sub. '&&'/'||' desugar to logic.and/or, which are lazy in their second operand (#802) — the
-- plain application inherits short-circuit evaluation (no thunk at the call site). Concat '++' is a planned follow-up (it
-- maps to strings.concat2 OR lists.concat2 and needs type-directed resolution), so it is not in
-- this grammar yet.
operatorTerm  ::= '!' term                      -- prefix NOT; ⇒ 'logic.not x' ('¬' also accepted)
                | term arithMulOp term          -- '*' '/' (left-assoc) ⇒ 'math.mul x y' / 'math.divide x y'
                | term arithAddOp term          -- '+' '-' (left-assoc) ⇒ 'math.add x y' / 'math.sub x y'
                | term compareOp term           -- (left-assoc) ⇒ 'ordering.lt x y' etc., 'equality.equal x y'
                | term '&&' term                -- (right-assoc) ⇒ 'logic.and x y'
                | term '||' term                -- (right-assoc) ⇒ 'logic.or x y'
                | term '|>' term (' |>' term)*  -- pipeline (left-assoc); 'x |> f |> g' ⇒ 'g (f x)'
arithMulOp    ::= '*' | '/'
arithAddOp    ::= '+' | '-'
compareOp     ::= '<' | '<=' | '==' | '>=' | '>'
-- (The monadic 'do' block, formerly reserved here, has landed — its production
-- 'doTerm'/'monadTag'/'doClause' is defined above alongside 'caseTerm'.)

-- Literals (lexical forms in §2.6)
literal       ::= booleanLit | integerLit | floatLit | stringLit | binaryLit
                | decimalLit
booleanLit    ::= 'true' | 'false'
integerLit    ::= intDigits ':' intWidth
intWidth      ::= 'bigint' | 'int8' | 'int16' | 'int32' | 'int64'
                | 'uint8' | 'uint16' | 'uint32' | 'uint64'
floatLit      ::= (floatDigits | 'NaN' | 'Infinity' | '-Infinity') ':'
                  ('float32' | 'float64')
stringLit     ::= JSON string
decimalLit    ::= decimalDigits
binaryLit     ::= stringLit ':' 'binary'

-- Types (18 variants of hydra.core.model.Type)
type          ::= annotatedType | applicationType | effectType | eitherType
                | forallType | functionType | listType | literalType | mapType
                | optionalType | pairType | recordType | setType | unionType
                | unitType | variableType | voidType | wrapType
                | '(' type ')'

annotatedType ::= type annot
applicationType ::= type type                  -- adjacency; left-associative:
                                               -- hydra.core.coders.Adapter t1 t2 v1 v2 e
effectType    ::= 'effect' type | 'effect' '<' type '>'
eitherType    ::= 'either' type type | 'either' '<' type ',' type '>'
forallType    ::= ('forall' | '∀') binder (',' binder)* '.' type
                                               -- either spelling; printed as 'forall' (§2.3)
                                               -- 'forall a, b. T' desugars to 'forall a. forall
                                               -- b. T' (same nested Type.forall chain); mirrors
                                               -- typeScheme's '∀x,y.' multi-binder form below.
                                               -- The canonical printer collapses a directly
                                               -- nested forall chain back into one multi-binder
                                               -- form (not across an annotation or other wrapper).
binder        ::= binderName
                | '(' binderName ':' kind ')'  -- kinded form RESERVED (#226)
kind          ::= '*' | kind '→' kind          -- RESERVED, not yet emitted
functionType  ::= type '→' type                -- right-associative
listType      ::= 'list' type | 'list' '<' type '>'
literalType   ::= 'binary' | 'boolean' | 'decimal' | 'string' | intWidth
                | 'float32' | 'float64'
mapType       ::= 'map' type type | 'map' '<' type ',' type '>'
optionalType  ::= 'optional' type | 'optional' '<' type '>'
pairType      ::= '(' type ',' type ')'
recordType    ::= 'record' typeFields          -- row only; no nominal name
setType       ::= 'set' type | 'set' '<' type '>'
unionType     ::= 'union' typeFields
unitType      ::= 'unit'
variableType  ::= name
voidType      ::= 'void'
wrapType      ::= 'wrap' type                  -- body type; no name at type level. The old
                                               -- 'wrap(T)' is this form with a parenthesized T

-- Built-in type constructors apply by juxtaposition, like a named type (#857 R8): 'list int32',
-- 'map string (list int32)'. Each argument is at postfix precedence, so a compound argument is
-- parenthesized. The angle-bracket forms are deprecated and removed in 0.20.0; the printer writes
-- juxtaposition.

typeFields    ::= '{' [typeField (',' typeField)*] '}'
typeField     ::= fieldName ':' type

-- Type schemes (distinct notation from forallType)
typeScheme    ::= ['∀' [binderName (',' binderName)*] '.' [schemeConstraints '⇒']]
                  type [whereClause]
                                               -- only '∀' opens a bare typeScheme's header;
                                               -- 'forall' there starts a forallType body (§2.3).
                                               -- In a type definition, the header's variables
                                               -- become a forallType chain instead (§6.1)
                                               -- '∀.t' and a bare 't' are the same
                                               -- monomorphic scheme; the printer
                                               -- omits the empty header
schemeConstraints ::= '(' constraint (',' constraint)* ')'
constraint    ::= className typeVariable       -- e.g. ordering a
whereClause   ::= 'where' constraint (',' constraint)* [',']
                                               -- canonical (#857 D4): the printer writes
                                               -- constraints here, not in a '(…) ⇒' header;
                                               -- each constrained variable must be bound
                                               -- by the header

-- Term signatures (hydra.core.typing.TermSignature; distinct from typeScheme):
-- the notation for a term or primitive definition's ': <signature>' ascription.
-- 'lazy' marks an individual parameter's Parameter.isLazy; it is NOT part of the
-- general 'type' production above and has no meaning outside this position
-- (#800) -- a bare type (a let-binding's ascription, a type alias, etc.) never
-- carries 'lazy'.
termSignature ::= [('∀' | 'forall') [binderName (',' binderName)*] '.' [schemeConstraints '⇒']]
                  signatureArrow [whereClause]
                                               -- the header is printed with '∀', and
                                               -- omitted when there are no variables
signatureArrow ::= [lazy] type [positionAnnotation] '→' signatureArrow
                 | type [positionAnnotation]
                                               -- right-associative; 'lazy' may
                                               -- prefix any parameter position
                                               -- (all but the last, which is
                                               -- the signature's result type)
positionAnnotation ::= '@' '{' [name '=' term (',' name '=' term)*] '}'
                                               -- annotates the parameter or result,
                                               -- not its type (#857)
```

Notes:

- `∀` and `forall` are two spellings of one quantifier; position decides whether it opens a scheme header or
  builds `Type.forall` (§2.3).
  The printer writes `∀` for a scheme header and `forall` for `Type.forall`.
  Every binder (`∀`/`forall`, `λ`, `Λ`) admits a comma-separated multi-binder list
  (`forall a, b. T`, `∀a, b. T`, `λa, b. t`, `Λa, b. t`)
  desugaring to the same nested single-binder structure one binder at a time.
- Sets and maps share brace syntax.
  Nonempty braces are a map exactly when entries contain a top-level `=`;
  `{}` is the empty set and `{=}` is the empty map.
  The printer always writes the headed forms `set{…}` and `map{…}` (#857 R7), whose head decides the kind.
- Separators: bindings bind with `:=`; fields and map entries use `=`; type fields use `:`.
- **Trailing commas (#857 R10).** A comma-separated list may end with one trailing comma
  (`[1:int32, 2:int32,]`, `Person{age = 30:int32,}`) in record, injection, `cases` and `case` blocks,
  `set{…}`/`map{…}` literals, list terms, `do` blocks, `let` bindings, binder lists, type fields, constraint
  lists, and the parameter list of the `(…) : T` primitive form.
  The headless `{…}` set and map forms, pairs, and record destructuring patterns do not accept one.
  The printer never emits a trailing comma.
- **Keyword heads (#857).** The keyword forms `cases`, `inject`, `record` and `unwrap` accept their type name
  either parenthesized (`cases(Color){…}`) or juxtaposed (`cases Color {…}`), and `project` and `wrap` accept
  `project Person firstName` and `wrap Meters x` alongside `project(Person){firstName}` and `wrap(Meters){x}`.
  The juxtaposed forms are input only: the printer writes `cases(T){…}` for an unapplied matcher, the keyword
  form `wrap(T){x}` for a wrapped variable, and nominal sugar for everything else (§4).
- The kinded binder form `forall (f : * → *). τ` is reserved for the kind system (#226)
  and is not yet produced by any printer.
- `termSignature`'s header (`∀` ... `⇒`) is identical to `typeScheme`'s; only the body differs,
  since a `TermSignature`'s parameters (unlike a bare `type`'s function-arrow chain) can each
  carry a laziness flag. Example: `term ifElse : ∀t. boolean → lazy t → lazy t → t = ...`.
  Constraints print as a trailing `where` clause: `term sort : ∀a. list a → list a where ordering a = ...`.
  A scheme or signature must quantify every variable it constrains: a `where` clause naming an unbound variable is
  rejected by the parser, and the printer writes no `where` clause for a scheme with no variables, so a
  hand-built scheme with constraints but no variables does not round-trip (such a value is malformed).
  A `primitive` definition may also name its parameters (`primitiveSig`, §6.1).
- **Parameter and result annotations (#857).** A `positionAnnotation` at the very end of a parameter's or the
  result's type annotates that parameter or result (`Parameter.annotations`, `Result.annotations`), not the type.
  Its `description` key, which must be a string literal, sets the description field instead.
  An `@` suffix that the type continues past is still the type's own annotation: in `map int32 @{k = v} string`
  the annotation is on `int32`.
  To annotate a parameter's whole type, parenthesize it: `(list int32 @{k = v}) → string`.
  The printer does exactly that for any parameter or result type that contains an annotation.
  Example: `term f : int32 @{description = "the input"} → string @{description = "the output"} = ...`.
- **Nominal sugar (#809).** A type name written immediately before `{...}` or `[...]` (no
  intervening whitespace) is abbreviated nominal construction/elimination, dropping the
  `record(…)`/`inject(…)`/`wrap(…)`/`project(…)`/`unwrap(…)` keyword wrapper. The keyword forms
  remain valid — this is additive sugar.
  - `Name sugarFields` (e.g. `Person{firstName = "Alice", age = 30:int32}`) is **record**
    construction; a bare field `contactInfo` abbreviates `contactInfo = unit`.
    A field whose type is `optional T` may be left out: when the reader has the record type in its
    type environment (the module's own types, plus the type environment passed to `parseModuleWithTypes`,
    which `parseModules` builds from all of its inputs; §6.5), it fills
    each missing optional field with `none`, as the JSON format does
    ([json-format.md § Optional fields](json-format.md#optional-fields)).
    Leaving out a field of any other type is an error naming the field and the record type.
    Without the record type, the record stays as written (#877).
  - The same `Name sugarFields` with a single field over a **union** type is **injection**
    (`Color{red}`, `Length{meters = 1.0:float64}`). It is syntactically identical to a one-field
    record; the two are told apart by the **schema**: the reader parses the form as a record and,
    against the type environment (the module's own type definitions, plus imported schema), rewrites
    a one-field record over a union type into an injection. Without a schema (e.g. parsing a bare
    term with no module context), the form stays a record. A multi-field construct over a union type
    is malformed and left for type checking.
  - `Name '{' term '}'` with a non-field-shaped term is **wrap** (`Meters{100:int32}`). A lone name
    inside the braces (`Meters{x}`) parses as a one-field record, like an injection. When the reader has the
    type environment and `Meters` is a **wrapper** type, it rewrites that record into `wrap(Meters){x}`
    *before* resolving names, so `x` is resolved like any other bare name (a bound variable, one of the module's
    own definitions, or an imported one). Over a record type the form stays a record, and `Meters{f = e}` over a
    wrapper is left for type checking. The canonical printer still emits the keyword form `wrap(Name){x}` for a
    wrapped variable (#887).
  - `Name '[' name ']'` is **projection** (`Person[firstName]`); `Name '[' ']'` is **unwrap**
    (`Meters[]`). Both are unambiguous from syntax alone (no schema needed): `[` cannot occur inside
    a name, so there is no collision with qualified variable names.
  - The path forms `Person/firstName` (projection) and `Meters/` (unwrap) are accepted too (#857 R13).
    Every token of a path abuts, and the name before `/` must be a capitalized type name.
    Paths therefore never collide with division: `a / b` is division (§3), and the abutting `a/b` is
    neither a path nor an operator expression.
    A space after `Meters/` is needed before an argument (`Meters/ x`), since `Meters/x` projects field `x`.
    **Chains (#949).** An *applied* path may continue through nested records: `Person/info/email x` means
    `Info/email (Person/info x)`.
    Each step after the first takes its record type from the schema, as the type of the previous field,
    so a chain is resolved after parsing, when the type definitions of the module and its dependencies are known.
    Longer chains work the same way, step by step: `A/f1/f2/f3 x` is `C/f3 (B/f2 (A/f1 x))`.
    Every step but the last must have a named record type; a step through `optional`, `list`, `either`,
    or any other non-record type is an error naming the step and the type found.
    An *unapplied* chain is the forward composition of its steps, with no invented name:
    `Person/info/email` is `functions.compose Info/email Person/info`, i.e. `Person/info >> Info/email`.
    Like the operator sugar, chains are parse-only: the printer writes the expansion, nested projections for an
    applied chain and `functions.compose` for an unapplied one, and never re-forms a chain.
    The printer emits `Person/firstName` and `Meters/` when the type's local name is capitalized (and, for a
    projection, the field name is bare), and the bracket forms `Person[firstName]` and `Meters[]` otherwise.
  - **Spaced head (#948).** In a module read against a schema, `Name {f = e, …}` (a space before the braces,
    every entry `field = term`, at least one entry) reads as `Name{f = e, …}`: a record when `Name` names a record
    type (the fields are put in the type's field order), an injection when it names a union type and there is one
    field. The printer still writes `Name{…}`. The spaced form stays an ordinary application of `Name` to a map
    in these cases: no schema (a bare `parseTerm`), `Name` is bound as a local variable, `Name` is not a
    record or union type (for example, a term), or the braces are not field-shaped (`Name {1, 2}`, `Name {}`,
    `Name {a}`).
  - The whitespace rule: `Name[…]` (abutting) is sugar and `Name […]` (with a space) is an ordinary application
    of `Name` to a list. `Name{…}` is sugar, and `Name {…}` is an ordinary application of `Name` to a set or map
    except for the schema-aware spaced head above.
  - **Applied `case` (#809, #857 R3).** `case TypeName scrutinee { variant [binder] = body, …, _ = default }`
    is the *applied* elimination form: it denotes the unapplied matcher applied to the
    scrutinee — `application(cases(TypeName){ variant = handler, …, _ = default }) scrutinee`. There is no
    separate AST node; the parser builds that application, and the printer writes any application whose
    function is a `cases` term in the `case` form (further arguments follow the closing brace), so the form
    round-trips exactly.
    The scrutinee is parsed and printed at postfix level, so a compound scrutinee is parenthesized:
    `case T (f y) {…}`. `cases` (plural) remains the unapplied matcher; `case` (singular) is this
    applied form.
  - **Branch binders (#857 R4).** In a `cases` or `case` block, a branch with a binder
    (`meters m = body`) gives the handler `λm. body` (the binder names the variant's payload);
    a branch without a binder (`red = body`) keeps `body` as the handler as-is, so a handler may be any
    function-valued term. The default `_ = body` takes no binder.
    The printer moves the first binder of a handler into the label when the handler is a lambda with no
    domain type and no annotation: the handler `λm. m` prints as `meters m = m`.
  - **Monadic `do` sugar (#811), parse-only.** `do <tag> { c1, c2, … , cn }` is Haskell-style monadic
    sequencing over one of four monads named by `<tag>` (`either`, `list`, `optional`, `effect`). Each
    clause is `name := term` (a bind) or a bare `term`; the **last** clause is the result, and no
    `pure`/`return` is injected — the author writes the result term explicitly. The form desugars,
    purely syntactically (no schema, no type information), to a right-nested chain of the tag's `bind`
    primitive (`hydra.core.lib.<tag>s.bind`): `do either { x := e1, y := e2, r }` becomes
    `eithers.bind e1 (λx. eithers.bind e2 (λy. r))`; a bare non-final clause `e` becomes
    `bind e (λ_. …)` with the wildcard binder. The monad **must** be named in the surface syntax
    because the parser is context-free and cannot infer which `bind` to emit from operand types; an
    untagged `do` resolved by a `Monad` typeclass at inference time is a possible future extension
    (a type-checker feature, not parser sugar). Clauses are comma-separated and newlines are
    insignificant, as elsewhere in the grammar.
    Unlike the nominal sugar above, `do` sugar is **parse-only**: the underlying desugared term is
    indistinguishable from a hand-written `bind` chain, so the printer does not reconstruct the `do`
    form — it emits the prefix-application form. Round-tripping *through* the `do` surface is therefore
    not expected (`parse(print(parse(s))) ≠ s` in general for `do`-sugared input).
- **Operator and destructuring sugar (#811).** `operatorTerm` (Wave 2) and `pattern`
  destructuring in `lambdaTerm`/`letTerm` (Wave 3) have LANDED, alongside the monadic `do`-block
  (Wave 1). The parser desugars each immediately to the existing
  primitive-application / `let` / `λ` forms shown above, with no new `Term` AST node, and
  the printer re-emits the operator spelling for saturated calls of the sugared primitives (never `|>`), but not the
  `do`, destructuring or `case` sugars — a scoped carve-out of §1's round-trip contract
  (parallel to the `ModuleDependency` alias carve-out, §6.4) for those: the grammar describes what the parser
  accepts, not a new printed canonical form.
  Still DEFERRED to #811 follow-ups (intentionally omitted from this grammar): the concat operator
  (`++`, which maps to `strings.concat2` OR `lists.concat2` and needs a monoid-like typeclass to
  resolve); `case` extended to nested/structural patterns (not just the top-level variant tag);
  untagged `do { … }` resolved by a `Monad` typeclass; and untyped record destructuring
  `let {a,b} := e` (no type name) — the last three all need the type-aware layer the context-free
  parser lacks.
- **Name literals (#847).** `&name` denotes the `Name` value of a declaration, the same node as
  `Name{"…"}` (`wrap(hydra.core.model.Name){"…"}`).
  Inside a module, `name` is resolved like a bare reference (§6.4):
  aliases are expanded, an unqualified name is looked up in the module's own definitions and then in
  the unique import declaring it (none or several is an error), and a qualified name passes through.
  Local binders never capture a name literal, since it names a declaration rather than a variable.
  A name literal adds no import dependency.
  Outside a module (e.g. a standalone term), there is no scope, so `name` is taken as written.
  `&"…"` takes the string verbatim and is needed only for names with no declaration, such as local
  binder or field names.
  A single `&` is reserved as a prefix: it is never an infix operator, because adjacency application
  would make `f &x` and `f & x` ambiguous.
  The printer does not yet emit name literals; when it does, it will choose the shortest spelling that
  resolves back to the same name.
- **Quotation (#847).** `quote term t` denotes the `Term` encoding of the term `t`, and
  `quote type T` the `Type` encoding of the type `T`: exactly the explicit
  `hydra.core.model.Term{…}` / `Type{…}` construction tree, with no new AST node.
  The argument is at postfix precedence, as for `left`: an atom or braced construct needs no
  parentheses (`quote term x`, `quote term Person{name = $n}`, `quote type T`), while an application
  or operator expression does (`quote term (f x)`, `quote type (list $t)`).
  So `quote term f x` is `(quote term f) x`.
  A lambda, `case` or `let` is an atom whose body extends maximally to the right, so it may follow
  `quote term` bare (`quote term λt. f t`), as it may follow `left`.
  Inside a quote, `$x` / `$(e)` unquotes a meta-level value, any number of times.
  What the unquote must supply is decided by its position: a `Term` in term position, a `Type` in type
  position (including type applications and lambda domains inside a term quote), and a `Name` in a
  binder position (`λ$n.body`).
  Quotes may appear again inside an unquote (`quote term (f $(quote term g))`); a quote directly inside
  a quote is not supported.
  Names inside a quote are object-level syntax and are taken verbatim, without scope resolution.
  A projection chain (`T/f1/f2`) cannot be quoted, because chains are resolved after parsing and a quote is
  encoded during parsing; write each step as its own projection.
  A chain inside an unquote is an ordinary meta-level chain.
  Quotation is unhygienic.
  There is no list splice: a list of encoded terms goes through an explicit constructor,
  e.g. `$(hydra.core.model.Term{list = …})`.
  An unquote outside any quote is an error.
  Let-binding and field names cannot yet be unquoted.
  The printer does not yet emit quotes.

## 4. Canonical form

The exact output of `hydra.core.print.model` is the canonical rendering:
spacing, parenthesization, separators, escaping, and element order.
**[HYDRA-SYN-CANONICAL-BYTE-IDENTICAL]** Canonical rendering is byte-identical across implementations;
this is guaranteed by translingual generation (one printer, generated into every host)
and confirmed by the cross-host formatting tests.

- Canonical output is minimally parenthesized under the precedence table of §3.
  Parenthesization beyond the minimum is grammatically valid input but is not canonical.
  The printer keeps three further parentheses that the grammar does not require, for readability, and they are
  canonical: the operand of `!` when it is an application (`!(f x)`, `!(!a)`); an annotated or applied argument
  of `left`, `right` and `given` (`given (x@{tag = "x"})`, `left (f⟨T⟩)`); and a `forall` in the codomain of a
  function type (`a → (forall b. b)`).
- **[HYDRA-SYN-CANONICAL-KEYWORD-APPLICATION]** Keyword constructors apply by juxtaposition (#857 R5, R8):
  `left x`, `right x`, `given x`, and in types `list T`, `map K V`, `wrap T`, with a compound argument
  parenthesized. An annotated argument is parenthesized too, `wrap ((list T)@{k = v})`, an exception to minimal
  parenthesization: `wrap (list T)@{k = v}` parses the same, since a `@{…}` after a keyword argument annotates
  that argument, but reads like the annotated application `(wrap (list T))@{k = v}`. Collections carry their head:
  `set{…}`, `map{…}` (R7); an annotation map is the exception and stays headless, `x@{k = v}`.
- Canonical spacing: a single space around `:=`, `=`, `→`, and between adjacent
  applications (`f x`); a space after `,` everywhere, including inside a `λ`/`Λ`/`∀`/`forall`
  binder list (`λa, b.`, `Λa, b.`, `∀x, y.`); no space after `λ`/`Λ`/`∀` before the first
  binder (`forall` is a word and is followed by one space); one space after the final binder's
  `.` before the body (`λa, b. a`, `Λt. x`, `∀x. list x`, `forall a. a`).
  A `:` has no space around it in a lambda domain (`λa:int32. a`), a literal suffix (`42:int32`) and
  a binding's ascription (`x:(∀t. t) := …`), and is followed by one space in a type field
  (`record{name: string}`), a named primitive parameter (`(x: int32)`), and a definition's
  signature (`primitive not : (p: boolean) → boolean`).
  There is no space around `.` in a qualified name, around `⟨⟩`, or inside brackets, except
  the space after `,` noted above.
  An annotation abuts what it annotates (`x@{k = v}`), except a parameter or result annotation in a
  signature, which follows a space (`int32 @{description = "the input"} → string`; §3).

  `=` is spaced everywhere a field/entry separator can occur — record and injection
  fields (`Person{age = 30:int32}`), map entries and `cases` branches (`cases(T){a x = x,
  _ = y}`), and annotation maps (`x@{tag = "t"}`) are all written the same way.
- **Layout.** The module printer aims for a 120-column budget
  (`hydra.core.serialization.maxLineWidth`).
  A `term` definition whose body does not fit after `term name =` breaks after `=` and
  indents the body by two spaces.
  Within a body, long applications, `let` bindings, and `cases` branches break onto
  indented continuation lines; each `let` binding gets its own line.
  A `primitive` definition is printed on one line, never broken.
  Line breaks are whitespace, so layout never affects the round trip (§2.1); the exact
  break positions are not significant. Some printed lines still exceed 120 columns
  (a long `##` doc comment, or an atom that cannot itself be broken), so this is a
  target, not a guarantee.
- When a record or union type has at least one field with its own `##` doc comment,
  every field is preceded by a blank line — including the first, right after the
  opening `{` — so each comment visually groups with the field it describes; the
  closing `}` sits on the last field's own line with no blank line before it. A
  record/union with no commented fields uses the ordinary one-blank-line-between-
  entries layout instead.
- The canonical printer backtick-escapes a name if and only if
  one of the three interference cases of §2.4 holds.
- **[HYDRA-SYN-CANONICAL-NOMINAL-SUGAR]** The canonical printer emits the nominal sugar (#809), not
  the keyword wrapper, for record (`Name{…}`), injection (`Name{…}`), projection (`Name/field`, or
  `Name[field]` when the path form does not apply; see §3), and unwrap (`Name/`, or `Name[]`).
  Record/injection fields print `name = term`, with a unit-valued field abbreviated bareword `name`.
  A field name is backticked only when it is not a bare name; a reserved word stays bare in field position (§2.7).
  Wrap prints `Name{term}` except when the wrapped body is a bare
  variable, which would reparse as a one-field record; that single case prints the keyword form
  `wrap(Name){x}`. Because injection is distinguished from a one-field record only by the schema,
  round-tripping an injection through `print → parse` reproduces the injection only when the reader
  has the same type environment; parsed without a schema, the printed `Name{field}` reads back as a
  one-field record (the canonical string is identical either way).
- **[HYDRA-SYN-CANONICAL-CASE]** A `cases` term applied to an argument prints as `case Name x {…}`, and an
  unapplied one as `cases(Name){…}` (#857 R3).
  A branch whose handler is a lambda with no domain type and no annotation prints with the lambda's first
  binder in its label (`meters m = m`, #857 R4); the default branch prints last, as a bare `_ = t`.
- **[HYDRA-SYN-CANONICAL-OMIT-NONE-FIELDS]** The module printer, given a type environment, leaves out
  a record field whose value is a bare `none` when the field's type is `optional T` for a `T` that
  is not itself optional (the fields the JSON format omits). A `none` with an annotation is kept, and
  so are empty lists, sets and maps. The reader fills the omitted fields back in, so the compact form
  round-trips against the same type environment. The full form, which prints every field, is also
  valid input. Schema-free term printing keeps every field, since without the record type a reader
  cannot fill them back in (#877).
- **[HYDRA-SYN-CANONICAL-COLLECTION-ORDER]** Sets and maps print their elements and entries in
  canonical order: ascending by the canonical total order on terms — the `ordering` class's order,
  specified in [ordering-and-equality.md](ordering-and-equality.md)
  (one structural rule over records/unions/wrappers, per-type rules for literals and
  built-in constructors; note the decimal tiebreak: numerically equal decimals order
  by scale, smaller first, `1.1 < 1.10`).
- **[HYDRA-SYN-FIELD-DECLARATION-ORDER]** Record and union fields print in declaration order (field
  order is meaningful).

## 5. Sibling notations (non-normative)

The kernel also serializes adjacent type families
(`hydra.core.print.{graph,typing,errors,variants,docs,paths}`).
Those notations are out of scope here and may be specified as their sections of the
specification land.

## 6. Module-level grammar

A module is a namespace, a list of dependencies on other modules, and a list of definitions
(§6.1), each optionally preceded by a `##` doc-comment block (§6.2). Dependencies may be
imported bare or under a local alias (§6.3); names are resolved per reference, and the printer prefixes
only the ambiguous ones (§6.4), a choice that governs how a module is printed, not the syntax of an import line. Produced and consumed by the
`hydra.core.print.packaging` and `hydra.core.parse.packaging` kernel functions.

### 6.1 Grammar

```
module        ::= moduleDoc? moduleHeader importDecl* definition*
                                                  -- the printer opens every module with the
                                                  -- comment line '# hydra-syntax: 3' (#857 R11),
                                                  -- naming the syntax version it was written in,
                                                  -- before the moduleDoc; it is an ordinary '#'
                                                  -- comment, which the parser skips and does
                                                  -- not check

moduleHeader  ::= 'module' moduleName
moduleName    ::= name                          -- dotted; read greedily per §2.4

importDecl    ::= 'import' moduleName [importAlias] [importPackage]
importAlias   ::= 'as' name                      -- bare or dotted; see §6.3
importPackage ::= 'from' (segment | '`' nameChars '`') -- disambiguates when the same module
                                                  -- name is published by more than one
                                                  -- package; one name, NOT read greedily
                                                  -- as dotted (#980)

definition    ::= typeDef | termDef | primitiveDef
typeDef       ::= defDoc? 'type' localName binderName* '=' typeScheme
                                                  -- 'type Pair a b = T' means 'type Pair = forall
                                                  -- a, b. T'; a '∀' header's variables also become
                                                  -- that Type.forall chain (§2.3, #857)
termDef       ::= defDoc? 'term' localName [':' termSignature] '=' term
primitiveDef  ::= defDoc? ['impure'] ['partial'] 'primitive' localName primitiveSig
                  ['=' term]                      -- optional default implementation

localName     ::= segment | '`' nameChars '`'     -- unqualified; qualified under
                                                  -- moduleName when read

-- A primitive's own signature notation (#837 card 87) -- distinct from termSignature (§3):
-- parameters are NAMED directly in the signature rather than left as a bare arrow chain, and
-- parameter/result descriptions move into defDoc as '@param'/'@return' lines (§6.2) instead of
-- living in the signature itself.
primitiveSig  ::= ':' [primitiveHeader]
                  (curriedParam '→')* type [positionAnnotation] [whereClause]
                                                  -- canonical (#857 D3); the result
                                                  -- position is never named or lazy
                | [primitiveHeader]
                  '(' [primitiveParam (',' primitiveParam)*] ')' ':' type [positionAnnotation]
                  [whereClause]                   -- the #837 form, deprecated: removed in 0.20.0
primitiveHeader ::= ('∀' | 'forall') binderName (',' binderName)* '.' [schemeConstraints '⇒']
                                                  -- printed as '∀', and only for a
                                                  -- polymorphic primitive
curriedParam  ::= '(' primitiveParam ')' | [lazy] type [positionAnnotation]
                                                  -- a parameter is named only in parentheses;
                                                  -- an unnamed one parses, but primitive
                                                  -- validation rejects it
primitiveParam ::= name ':' [lazy] type [positionAnnotation]
                                                  -- positionAnnotation: §3 (#857); a '@param' or
                                                  -- '@return' line overrides its description
```

#### Syntax version marker

The `# hydra-syntax: N` header names the syntax version a file was printed in.
The rule for `N`: the header bumps whenever the printer's output is not readable by the previous release's parser.
Version 2 is the form printed by 0.18.2.
Version 3 is the form printed by 0.19.0, which adds forms 0.18.2 cannot read.
Every `.hydra` source in the Hydra repository is reprinted before the release worktree is cut,
so that a release's sources carry that release's marker.

#### Deprecated input forms

The parser accepts several 0.18.1 spellings that the printer no longer writes:
`list<T>` and `map<K, V>` (and the other angle-bracket type constructors), `wrap(T)` as a type,
headless `{…}` set and map literals, parenthesized primitive signatures, and `(c) ⇒` constraint headers.
These forms are deprecated in 0.18.2 and removed in 0.20.0, after which each is a parse error.
`hydra-migrate` reprints them in the current form.
See the [0.18.2 migration guide](../migration/0.18.2.md#printed-differently).

### 6.2 Doc comments

```
moduleDoc     ::= docSection ('\n##\n' docSection)*
defDoc        ::= docSection ('\n##\n' docSection)*
docSection    ::= docLine ('\n' docLine)*
docLine       ::= '## ' docText | '##'            -- '##' alone is a blank separator line
```

A `##` line (distinct from the whitespace-class `#` line comment of §2.2) immediately above a
module header or a `type`/`term`/`primitive` definition is a doc comment: unlike an ordinary
comment, it is structured `EntityMetadata`, not discarded commentary (see the Notes below for
the current printer/parser asymmetry).
A doc comment maps onto `EntityMetadata` as follows (#878):

- The **description** is every line before the first `@key` section, joined with newlines.
  A `@key` section starts with a `## @...` line that opens the block or follows a blank `##` line.
  A blank `##` line inside the description is a paragraph break (an empty line in the description
  string), so a multi-paragraph description prints and parses back unchanged.
  Trailing blank lines are not part of the description.
- Each **comment** (`EntityMetadata.comments`) is a `## @comment <text>` line, followed by any plain
  (non-`@`) lines in the same section as continuation lines.
  A comment cannot contain a blank line, since a blank `##` line ends its section.
- The remaining `@key` lines are `@seeAlso`, `@availableSince`, `@deprecatedSince`, `@requirement`, and
  `@recommendation`.

The printer emits the description, then a blank `##` line, then one block of `@key` lines in a fixed
order: `@comment` lines, then `@seeAlso`, `@availableSince`, `@deprecatedSince`, `@requirement`, and
`@recommendation`.
A blank line prints as a bare `##`, with no trailing space.
A definition's description is carried on its body (a `description` annotation) rather than in its
metadata, but it prints and parses as the description of the same block.
A `@seeAlso` line's payload is one of `type <Name>`, `term <name>`,
`primitive <name>`, `module <moduleName>`, `package <packageName>`, `term-expr <text>`, or
`type-expr <text>`, naming the kind of thing referenced. Order among the `@key` lines themselves
is not semantically significant, but the printer's fixed order keeps output deterministic.

A `primitive` definition's `defDoc` additionally admits two more `@key` lines:
`@param <name>: <description>` (one per described named parameter, in signature order) and
`@return <description>` (#837 card 87). Each attaches its description to the matching named parameter
or the result in `primitiveSig` (§6.1) rather than to the signature text itself — unlike the
module/definition-level keys above, `@param`/`@return` are primitive-only.
Like every `@key` line, they are recognized only in a section that starts with a `@key` line, so a
blank `##` line must separate them from the description; without it they read as description text.
The printer emits them as the block's last section, after a blank `##` line.
For example:

```
## Test whether a character is alphabetic.
##
## @param char: the character to test, as a Unicode code point
## @return true if the character is alphabetic
primitive isAlpha : (char: int32) → boolean
```

A polymorphic primitive prints its `∀` header after the colon and its constraints as a trailing `where`
clause, e.g. `primitive ifElse : ∀x. (p: boolean) → (t: lazy x) → (f: lazy x) → x` and
`primitive compare : ∀x. (x: x) → (y: x) → Comparison where ordering x`.

Record and union fields (§3) carry only a description: one or more `##` lines directly above the
field, joined with newlines, so a bare `##` line is a paragraph break, as in a definition's
description.
The richer `@key` forms above (including `@comment`, `@param`, and `@return`) are module- and
definition-level only.

### 6.3 Imports and name resolution

An import is written `import <module>` or `import <module> as <alias>`.
Any module can be imported bare, even when some of its names collide with names from other imports.
The `from <package>` clause disambiguates a module name that more than one package publishes;
it is independent of aliasing and may appear on either form.
The package name is a single name, not a dotted one: a name outside the bare alphabet, such as
`hydra-kernel` or `hydra.kernel`, is backtick-escaped (``import <module> from `hydra-kernel` ``).
An alias may itself be multi-segment (e.g. `as error.file`).
There is no `import qualified` form.

A body reference to a name is resolved per reference, not per import:

1. A local variable (a lambda or let binding) shadows the module's own definitions, and those shadow imports.
   A library that later adds a name therefore never breaks a module that defines the same name.
2. A bare reference `foo` that no binder or own definition claims resolves when exactly one imported module defines it.
3. An alias is permission, not obligation.
   After `import hydra.core.lib.math as math`, both `math.cos` and a bare `cos` are valid, as long as `cos` is unambiguous.
4. A bare reference that two or more imported modules define is an error.
   The message names every candidate module and suggests the prefixed form (`a.foo` or `b.foo`),
   noting that the module must be aliased if it has no alias yet.
   No preference rule ever picks one candidate, so a library that later adds a colliding definition breaks the build
   loudly instead of silently changing what a program means.
5. A fully qualified name (`hydra.core.lib.math.cos`) always resolves.

A prefix is only an alias when the import declares one.
After a bare `import hydra.core.lib.math`, `math.cos` is read as the absolute name `math.cos`, which names nothing and
fails with an error suggesting `import hydra.core.lib.math as math`.

Every module a file actually depends on gets its own `import` line, bare or aliased, regardless of how its names are
written in the body.
A build or editor tool loading a `.hydra` file in isolation reads the import list to know what else to load, and a reparse
must be able to resolve every name the file uses from the file's own text plus each imported module's declared names (#711).
Type-level and term-level names are resolved separately, each by the rules above (#906).

### 6.4 Alias selection and reference prefixes (informative)

The printer chooses the form of every import and reference deterministically, so that printing then parsing round-trips.
An import is printed bare unless at least one of the module's references to it is ambiguous.
A reference is ambiguous when its local name is also declared by another import or by the printed module itself,
when a lambda, let or forall binder anywhere in the module uses the same name, or when the printer does not know the
imported module's declared names (a context-free print, with no universe).
An ambiguous reference needs a prefix; every other reference to the module prints bare.
The check is on the local name, so one ambiguous name prefixes every reference to it, from any module.
The binder check is module-wide rather than site-local: it is conservative, never printing an unsafe bare name, but it
can prefix a name that a site-local analysis would have left bare.

A module with at least one ambiguous reference gets an alias on its import line:
the shortest unique dotted suffix of its name, so `hydra.core.lib.math` becomes `math`
and two modules ending in `.file` become `error.file` and `file`.
Only the ambiguous references carry the alias prefix.

On reparse, the parser resolves each bare name against, in order, the current binder scope, the file's own definitions,
then the unique module among the file's own declared imports that defines it.
It uses each imported module's declared-name set (supplied by its caller; see `hydra.core.parse.packaging`'s
`parseModuleWith`) purely to answer whether an import declares a name.
An unresolved name, or one declared by more than one of the file's imports, is a hard parse error; the parser never guesses.

When the reader also has a type environment (`parseModuleWithTypes`, which `parseModules` uses; §6.5),
a module is read in this order:
the text is parsed, and each one-field record over one of the module's own union types becomes an injection;
each `T{x}` over a wrapper type becomes `wrap(T){x}` (§3, #887);
bare names are resolved;
each one-field record over an imported union type becomes an injection;
and omitted optional record fields are filled with `none` (§4, #877).
Because the wrapper correction comes before name resolution, the wrapped variable is resolved like any other
bare name.

This specification states the syntax an import line may take and the resolution rules of §6.3;
the printer's collision and prefix decisions (§6.4) are implementation details of the printer/parser pair, not part of the grammar.

### 6.5 File layout

A module's `.hydra` file sits at the path spelled by its namespace, with dots as directories.
The kernel module `hydra.core.lib.regex` lives at
`packages/hydra-kernel/src/main/hydra/hydra/core/lib/regex.hydra`.
(The first `hydra` is the source root `src/main/hydra`; the second is the namespace's first
segment.)
The 21 files under `hydra/core/lib/` are the normative declarations of the kernel's primitives,
and `hydra.core.lib.*` is sourced textually like every other kernel module.
To read several such files back into modules, use `hydra.core.parse.packaging.parseModules(depModules, sources)`,
the multi-file entry point (see [downstream-codegen.md](../recipes/downstream-codegen.md)).

**Two-stage name resolution (#842, #887).** `parseModules` reads its sources in two stages.
It first parses every source without resolving names, which is enough to learn the names each file declares.
It then parses each source again, against a universe and a type environment built from the dependency modules
together with the stage-one modules.
So a bare reference in one file may name a definition that exists only in another file of the same call,
just as it may name one in a dependency module, and the type-directed steps of §3 and §4 (wrapper and
injection correction, filling in omitted optional fields) see the types of every file.
A module name that occurs twice across the sources, or that also names a dependency module, is an error.
Errors are prefixed with the path of the source they occur in.
The kernel's build loads all of its textually sourced modules with a single `parseModules` call, which is why a
definition that exists only in `.hydra` (with no Haskell DSL copy) is visible to every other `.hydra` file.

### Notes

- Reserved words: `module`, `import`, `as`, `from`, `type`, `term`, `primitive`, `impure`,
  `partial` are reserved globally (§2.7), not only at their own syntactic position, so that a
  definition's trailing type or term cannot swallow the next definition's keyword as an argument.
- `impure`/`partial` default to absent, meaning pure and total respectively; each prefix keyword
  is printed only for a primitive that is impure or partial, and `impure` precedes `partial` when both are
  present.
- A `term` definition's `: termSignature` ascription is the term-signature notation of §3
  (`∀` header, `lazy` parameters), not a plain `type`; a `type` definition's own `=` right-hand
  side is always a `typeScheme`, never a `termSignature`. A `primitive` definition uses its own
  distinct `primitiveSig` notation instead (§6.1): a curried signature in which a parameter may be named
  (`primitive add : (x: int32) → (y: int32) → int32`), with named parameters' and the result's descriptions in
  `defDoc` rather than the signature (#837 card 87, #857 D3).
- The printer emits a `term` definition's `: termSignature` only when the definition carries one
  and relies on inference otherwise; none of the kernel's own `.hydra` term definitions do, so
  every printed `term name = ...` in the corpus omits the ascription.
- A `type` definition's parameters are printed as declared parameters (`type Pair a b = (a, b)`).
  On input, `type Pair a b = …`, `type Pair = ∀a, b. …` and `type Pair = forall a, b. …` all parse to that same
  `Type.forall` chain, with declared parameters outermost, and the definition's scheme carries no variables
  (#857).
  The printer writes a `∀` header on a type definition only for a hand-built scheme that carries variables;
  the parser never produces one.
- **Bare-import and bare-body-reference round-trip (#805, #711 — settled).** An earlier
  design (2026-10-31, #711) aliased every cross-module
  import unconditionally, specifically because a single-file parser had no access to a bare
  import's own declared names and so could never re-qualify a bare body reference back to the
  module that declared it — not in the no-collision case (#711) nor the split-bare-vs-aliased
  collision case (#805) that surfaced first. That approach traded away `#803`'s bare-import
  readability win to close the gap. The readability rule "only use namespace prefixes when there
  are conflicts" (2026-11-09) replaced it with the richer fix the 2026-10-31 note had left for later: give the
  parser access to each imported module's own declared names. Both the import LINE's own
  bareness/alias choice and each BODY reference's prefix (both §6.4, decided per reference since #906) are resolved by
  threading a `Map ModuleName (Set Name)` universe through both the printer
  (`moduleAliasesWith`) and the parser (`parseModuleWith`) — the parser scopes its lookups to the
  file's own declared imports (recovered from the text, per the invariant that every dependency
  always gets a printed import line), using the universe only to answer "does THIS import declare
  that name." The round trip is therefore exact in both directions: a reparse resolves every bare
  reference the printer left bare, and a context-free caller (no universe supplied) gets the
  fully-conservative behavior — every import aliased, every reference prefixed — as the exact
  `Map.empty` degenerate case of the same functions, not a separate code path.
- **Doc-comment description placement, by definition kind (#711).** In printed `.hydra` files, a
  definition's description is always a leading `##` block; a trailing `@{description=...}` never
  appears on a `type`'s or `term`'s own definition body. (A `@{description=...}` on a nested
  subterm — not the definition body itself — is unaffected and still prints inline, e.g. `term
  wrapped = f x@{description = "inner desc"}`.) Internally: a `type` definition's description is
  carried as a trailing `@{description=...}` annotation on the type scheme's BODY in the DSL
  source; a `term` definition's is carried the same way, as a trailing `@{description=...}`
  annotation on the term BODY. In both cases the printer peels that one annotation entry off the
  body and emits it as a leading `## ...` line instead, so the printed form never shows the
  trailing suffix for a definition-level description (a `type`'s or `term`'s own `##`, as opposed
  to a record/union *field*'s inline `##`, which is not peeled from anything — fields have no
  separate annotation path). For a `term`, any OTHER annotation keys alongside `description` are
  left in a (still-present) trailing `@{...}` suffix; only `description` is hoisted (e.g. `term
  charAt = impl@{availableSince = "0.17.6"}`). The parser still accepts a trailing
  `@{description=...}` on a definition body as general annotation syntax (§3) — that acceptance
  is not removed, only never produced by the canonical printer. The parser reconstructs
  `EntityMetadata` from a leading `##` block
  (§6.2) for the module header and every `type`/`term`/`primitive` definition, storing it on the
  definition's own `EntityMetadata` field rather than re-attaching it to the body as an
  annotation — a parsed-then-reprinted module therefore reproduces the identical `##` text via a
  different internal path (metadata field, not body annotation) than an original, hand-authored
  module does; this is intentional and does not affect the round-trip contract (§1), which
  compares printed text, not internal representation.
