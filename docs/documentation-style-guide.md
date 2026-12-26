# Hydra Documentation Style Guide

This document defines the writing style and formatting conventions for Hydra documentation.

## Capitalization

### Headings

Use sentence case for all headings (capitalize only the first word and proper nouns).
Acronyms like DSL, API, etc. remain capitalized, but words following them use lowercase:

**Correct:**
- `## Architecture overview`
- `## DSL system`
- `### Key design principles`
- `### Adding a new primitive function`
- `### API reference guide`

**Incorrect:**
- `## Architecture Overview`
- `## DSL System`
- `### Key Design Principles`
- `### Adding a New Primitive Function`
- `### API Reference Guide`

### Proper nouns

Always capitalize proper nouns, even in sentence case:

**Correct:**
- Hydra
- Haskell
- Java
- Python
- Hydra-Haskell

**Examples in context:**
- `### Relationship to core language` (common noun)
- `### DSL system` (acronym stays capitalized)
- `### Multi-language generation` (compound adjective, only first word capitalized)

### Bold emphasis

In bold text, use sentence case:

**Correct:**
- **Multi-language by design**
- **Type safety**
- **Self-hosting**

**Incorrect:**
- **Multi-Language By Design**
- **Type Safety**
- **Self-Hosting**

## Line length and wrapping

### Maximum line length

Keep lines to a maximum of 120 characters.

### Sentence-based wrapping

Wrap text at sentence boundaries when possible:

```markdown
Hydra is a translingual programming language.
Write a program once, and use it as ordinary source code in numerous mainstream programming languages.
```

### Mid-sentence wrapping

For sentences longer than 120 characters, break mid-sentence at natural points (clauses, phrases):

```markdown
Coders enable cross-compilation of Hydra programs between different language implementations.
They transform Hydra modules (types and terms) from one language's representation to another, allowing developers
to write Hydra code in their preferred language and compile it to any other supported language.
```

### Code blocks

Code blocks and ASCII diagrams are exempt from the 120-character limit.

## Lists

### Bulleted lists

- Use sentence case for list items
- End with period only if the item is a complete sentence
- Indent continuation lines to align with the first line of text

**Example:**
```markdown
1. **Multi-language by design**: Hydra programs can be written in any supported host language and cross-compiled
   to others
2. **Unified type system**: All implementations share the same Hydra kernel (types, primitives, semantics)
```

## Links

### First mention

Link to relevant documentation on first mention:

```markdown
[Hydra-Haskell](https://github.com/CategoricalData/hydra/tree/main/hydra-haskell) serves as the source of truth
for the Hydra kernel.
```

### Internal links

Use relative links for internal documentation:

```markdown
See the [Concepts](https://github.com/CategoricalData/hydra/wiki/Concepts) documentation for more details.
```

## Code formatting

### Inline code

Use backticks for:
- Function names: `inferType`
- Type names: `Term`, `Type`
- File names: `Model.hs`
- Module names: `hydra.core.model`
- Language keywords: `lambda`, `let`

### Code blocks

Use fenced code blocks with language specification:

````markdown
```haskell
def "Term" $
  doc "A data term" $
  union [...]
```
````

## Language-specific conventions

### Referring to implementations

- Hydra-Haskell (with hyphen, capitalized)
- Hydra-Java (with hyphen, capitalized)
- Hydra-Python (with hyphen, capitalized)

### Referring to languages

- Haskell (capitalized)
- Java (capitalized)
- Python (capitalized)

### Maturity levels

When referring to implementation maturity:

- "mature" or "production-ready" (lowercase)
- "experimental" (lowercase)
- "in development" (lowercase)

Do not refer to immature implementations in user-facing documentation unless context is necessary.

## Describing Hydra

Use this wording wherever a page introduces Hydra, so the front doors (README, the docs front page, the wiki Home
page, the GitHub description) and the package READMEs say the same thing.

- **Tagline:** "Translingual programming: one program, every language."
- **Companion sentence**, always directly after the tagline: "Write a program once in Hydra, and use it as ordinary
  source code in numerous mainstream programming languages."
- **One-line form** (package READMEs and other secondary pages): "Hydra is a translingual programming language: write
  a program once, and use it as ordinary source code in numerous mainstream programming languages."

Rules:

- The tagline never appears without the companion sentence directly after it.
- Opening text says "numerous mainstream programming languages"; no language names before the claim.
- No numeric count of languages, hosts, targets or implementations anywhere outside the README
  [Implementations](../README.md#implementations) table and [bootstrap-matrix.md](bootstrap-matrix.md).
  Link to the table instead of repeating the list.
- Where languages are listed, Haskell does not come first. Standard order: Java, Python, Scala, TypeScript, Haskell,
  then the Lisp dialects.
- Translingual programming leads; graphs as programs explain how it works and why Hydra fits RDF and property
  graphs; mutual self-hosting is for language developers and comes later.
- LambdaGraph is background: don't write "based on" or "built on the LambdaGraph data model".
  The current specification is the normative definition of the language.
- Self-hosting claims must match [bootstrap-matrix.md](bootstrap-matrix.md); never "every host generates every other".
- Keep the list of projects that use Hydra in one place, the README's
  [Projects using Hydra](../README.md#projects-using-hydra), and link to it; it goes out of date quickly.

## Technical writing

### Voice

- Use active voice when possible
- Use second person ("you") for recipes and tutorials
- Use third person for reference documentation

### Tense

- Present tense for describing how things work
- Imperative for instructions

**Examples:**
- "Hydra uses embedded domain-specific languages" (present, descriptive)
- "Add the following code to your module" (imperative, instructional)

### Clarity

- Define acronyms on first use
- Link to detailed explanations for complex concepts
- Provide examples for abstract concepts

## File organization

### Documentation structure

```
docs/
├── index.html                       # GitHub Pages landing page
├── build-system.md                  # Pipeline, cache model, generator stamps
├── demos.md                         # Demo overviews
├── documentation-style-guide.md     # This file
├── dsl-guide.md                     # Haskell DSL guide
├── dsl-guide-java.md                # Java DSL guide
├── dsl-guide-python.md              # Python DSL guide
├── getting-started.md               # Library-user setup per host
├── hydra-lexicon.txt                # Kernel types + ~270 primitive signatures (generated)
├── implementation.md                # Architecture and internals
├── import-conventions.md            # Haskell DSL import block conventions
├── json-format.md                   # redirect stub (moved to specification/json-format.md)
├── tco-implementation.md            # Tail-call optimization in Python/Java coders
├── test-suite-architecture.md       # Test kernel details
├── troubleshooting.md               # Diagnostic checklist
├── history/                         # Retained provisional notes
│   └── ...                          # Investigation work products
└── recipes/                         # Task-oriented guides
    ├── index.md
    └── ...                          # Individual recipes

wiki/                                # Separate Git repo (user-facing design docs)
├── Home.md                          # Wiki landing
├── Concepts.md                      # Type system, data model, design principles
├── Code-Organization.md             # packages/heads/dist pattern (canonical)
├── Coding-style.md                  # Conventions for kernel + DSL sources
├── Property-graphs.md               # PG data model + mappings
├── RDF.md                           # RDF / SHACL / OWL design
├── Testing.md                       # Hydra-kernel test suite design
├── Benchmarking.md                  # Inference benchmark design
├── Release-policy.md                # Release policy (versioning + publish targets)
└── ...
```

### File naming

- Use lowercase with hyphens: `adding-primitives.md`
- Be descriptive: `implementation-overview.md` not `impl.md`
- Use `.md` extension for Markdown files

## Markdown conventions

### Emphasis

- Use **bold** for key terms and emphasis
- Use *italic* sparingly for subtle emphasis
- Use `code formatting` for technical terms

### Section breaks

Use horizontal rules (`---`) to separate major sections:

```markdown
## Section One

Content here.

---

## Section Two

Content here.
```

## Examples and code samples

### Complete examples

Provide complete, runnable examples when possible:

```haskell
-- Complete example with imports
module Example where

import Hydra.Core.Model

myFunction :: Term -> Term
myFunction = ...
```

### Partial examples

Mark partial examples clearly:

```haskell
-- ... existing code ...
def "NewType" $
  doc "Description" $
  record [...]
-- ... more code ...
```

## Avoiding AI-generated tells

Documentation drafted or edited with LLM help tends to accumulate a recognizable style: decorative
adjectives standing in for substance, filler openers, and manufactured rhetorical structure. None of
these words are individually banned — the tell is *frequency*, not any single occurrence. The rule:
**substantiate or cut.** If a word claims something ("comprehensive", "robust", "load-bearing"), the
surrounding text must show the specific thing that makes it true; if it doesn't, replace the word with
a plainer one or delete it.

### Tier 1: decorative adjectives and verbs

Avoid using these as a default way to sound impressive; each has a plain-English substitute:

`delve`, `load-bearing` (metaphorical use — see below for legitimate technical use), `tapestry`,
`testament` / `a testament to`, `underscore` (as a verb meaning "emphasize" — the literal character
`_` is unaffected), `showcase`, `intricate`, `meticulous`, `pivotal`, `realm`, `foster`, `elevate`,
`paramount`, `boasts`, `seamless` / `seamlessly`, `leverage` (as a verb), `robust`, `rich ecosystem`,
`comprehensive` (as a default adjective for "complete" or "large"), `holistic`, `multifaceted`.

**Legitimate technical exception:** "load-bearing" is a real engineering metaphor when the text names
the specific thing that would break if the referent were removed (e.g. "these are load-bearing
invariants: violating either one breaks the copy step's isolation guarantee"). Keep it there; cut it
where it's just a synonym for "important."

### Tier 2: filler openers

Avoid using these as sentence-openers — they add words without adding information:

`it's worth noting`, `it is important to note`, `crucially` / `importantly` / `notably` (as
sentence-openers), `that said`, `at its core`, `in essence`.

### Tier 3: structural tells

- **Manufactured antithesis**: "not just X but Y" / "This isn't about X, it's about Y" — legitimate
  when X is a real, plausible-but-wrong alternative the text is correcting; a tell when X is a straw
  man nobody would have assumed.
- **Tricolon overuse**: forcing lists, clauses, or examples into groups of three throughout a
  document, regardless of whether three is the natural count.
- **Bold lead-in on every list item**: `**Term**: explanation` is fine occasionally; on every single
  item in a list it reads as templated.
- **Em-dash runs**: two or more em-dashes in a single sentence, repeated across many sentences.
- **Uniform sentence cadence**: every sentence landing in the same 18-24-word range reads as
  machine-generated rhythm; real technical writing varies sentence length with content.

### Applying this section

This is a judgment pass, not find-and-replace. Before changing a flagged word, check:

1. Does the surrounding text substantiate the claim the word makes? If yes, it may be legitimate —
   leave it (e.g. "not a load-bearing type check" when the text explains exactly what the check does
   and doesn't guarantee).
2. Is the word part of an unrelated literal usage (the `_` character, a CI "gate"/"-gated" mechanism,
   a genuinely surprising "not just X but Y")? Leave it.
3. Otherwise, replace with the plain alternative or cut the sentence fragment entirely.

Sources informing this section: aggregated community observations on LLM writing tells (the-decoder,
Reddit r/ClaudeAI compilations), targeted analysis of "load-bearing" as an LLM tic, and independent
write-ups on filler-opener and em-dash patterns (productized.nl, willfrancis.com, pangram.com); the
em-dash-as-tell claim specifically is contested (see Duey's rebuttal) and is included here as a
frequency signal, not a hard rule.

## Reviewing documentation

When reviewing documentation, check for:

1. Sentence case in all headings
2. Lines under 120 characters
3. Sentence-based line wrapping
4. Proper capitalization of proper nouns
5. Consistent link formatting
6. Complete code examples
7. Clear, active voice
8. No unsubstantiated AI-generated tells (see [Avoiding AI-generated tells](#avoiding-ai-generated-tells))
