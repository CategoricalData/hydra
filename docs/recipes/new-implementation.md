# Creating a new Hydra implementation

Hydra currently has six complete implementations:
[Hydra-Haskell](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-haskell),
[Hydra-Java](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-java),
[Hydra-Python](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-python),
[Hydra-Scala](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-scala),
[Hydra-TypeScript](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-typescript), and
[Hydra-Lisp](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-lisp).
Hydra-Lisp has four dialects (Clojure, Scheme, Common Lisp, and Emacs Lisp) sharing a coder and serializer
but with distinct bootstrapping heads.
All six implement the entire [Hydra Kernel](https://github.com/CategoricalData/hydra/blob/main/overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Kernel.hs),
support the full [Hydra standard library](https://github.com/CategoricalData/hydra/tree/main/overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Lib),
and pass the [hydra-kernel test suite](https://github.com/CategoricalData/hydra/wiki/Testing).
The six implementations are mutually self-hosting: each can load Hydra modules from a
language-independent JSON representation and regenerate code for any of the target languages
(see the [bootstrapping demo](https://github.com/CategoricalData/hydra/tree/main/demos/bootstrapping)).
Hydra-Haskell serves as the source of truth for the kernel, but the generated code in all six
languages is semantically equivalent.

A seventh implementation, [Hydra-Go](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-go),
is in early development. It can act as a generation target (`bin/sync-go.sh` produces
Go source under `dist/go/`), but the Go coder still has emission bugs, the head's
hand-written runtime is largely placeholder, and it does not yet pass the test suite.
The steps below have been applied to Hydra-Go only partially — completing them is open work.

The following is a guide to creating a Hydra implementation in a new host language,
like [C#](https://github.com/CategoricalData/hydra/issues/139).
For this guide, we'll use a hypothetical language called `NewLang` as our example.

## Step 1: Create the syntax model

The very first thing you should do when undertaking a new implementation is to define the syntax of the host language
using Hydra's native data model, Hydra Core.
This syntax model will be the foundation of everything which follows, so it is essential to get it right.
Some considerations to keep in mind:

* Always rely on an existing source of truth for the syntax, such as an existing BNF grammar or reference documentation.
  These existing sources of truth can always be found for mainstream languages. Don't reinvent the wheel.
* There may be different sources of truth for a given language.
  Choose the one which is the most standard, or the best fit for your application.
  Also consider whether the source of truth will be supported and maintained over time.
* Languages may change over time. Be sure to note the version (if any)
  or timestamp at which the source of truth was retrieved, along with a URL,
  in the documentation for your new syntax model.

Look at other syntax models for inspiration:

**Kernel languages**:
- [Haskell syntax](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-haskell/src/main/haskell/Hydra/Sources/Haskell/Syntax.hs) -
  Based on Haskell language specification
- [JSON model](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-kernel/src/main/haskell/Hydra/Sources/Json/Model.hs),
  [encode](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-kernel/src/main/haskell/Hydra/Sources/Json/Encode.hs),
  [decode](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-kernel/src/main/haskell/Hydra/Sources/Json/Decode.hs) - Simple data format

**Extended languages** (in per-language packages, authored host-native — Java/Python/Scala):
- [Java syntax](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-java/src/main/java/hydra/sources/java/Syntax.java) - Based on standardized grammar
- [Python syntax](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-python/src/main/python/hydra/sources/python/syntax.py) - Python 3 grammar
- [Scala syntax](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-scala/src/main/scala/hydra/sources/scala/Syntax.scala) - Scala meta model

Note that the Java and Python syntax models follow the best practice of using specific versions of standardized
grammars as the source of truth.

It is a good idea to copy the entire source of truth verbatim,
then enclose it in comments and add the Hydra type definitions inline beneath the corresponding productions in the
source of truth; this will be useful later when cross-referencing or making updates.

Programming language grammars are usually quite large,
so creating the Hydra syntax model may be one of the most time-consuming steps in this process.
Utilizing an LLM-based tool like ChatGPT or Claude Code can greatly speed things up,
although you must carefully check and correct its output at every point; you will find that there are many design
decisions which only you can make.

### Where to place your syntax model

- **For kernel integration**: Place in `packages/hydra-haskell/src/main/haskell/Hydra/Sources/NewLang/Syntax.hs`
- **For extended features**: Place in `packages/hydra-newlang/src/main/haskell/Hydra/Sources/NewLang/Syntax.hs`

The distinction: kernel languages are essential to Hydra's core functionality (like Haskell itself),
while extended languages are additional targets for code generation.

## Step 2: Define language constraints

Characterizing a target language in terms of constraints (supported and unsupported type/term expressions)
allows Hydra to do much of the work of adapting types and terms so they can be expressed in that language.
A language is given a unique name like "haskell" or "java", and is characterized according to:

* **Supported type variants** (type constructors). E.g.
  Haskell supports both record types like `LatLon {lat :: Double, lon :: Double}` and product types like `(Double,
  Double)`, whereas Java only supports the former.
* **Supported term variants**. Similar to supported type variants.
  While some data languages, like JSON or Protobuf,
  may be very constrained in their term expressions (e.g. no functions, no variables,
  etc.) a Hydra host language will need to support all of the lambda calculus constructors,
  plus term variants (like list, map, etc.) for all supported type variants.
* **Supported function variants**. A Hydra host language must support all three (eliminations, lambdas, and primitives).
* **Supported elimination variants** (e.g. for projections, case statements, etc.).
  These will generally mirror the supported term variants.
* **Supported literal variants**. The options are binary, boolean, integer, float, and string.
  Only the last of these is strictly required, but a typical host language would include all five.
* **Supported integer variants**. The options are 8- to 64-bit signed and unsigned integers, as well as big integers.
  None are required; include as many as have a natural counterpart in the host language.
  For example, 16-bit signed integers in Java are called `short`, while big integers are called `BigInteger`.
* **Supported floating-point variants**. Similar to integer variants,
  but there are only three options: 32-bit and 64-bit floating-point numbers (i.e. float and double),
  as well as big float.

Language constraints are defined for every language coder in Hydra.
It is not necessary to get the constraints 100% correct before creating the coder; you can start by copying an existing
set of language constraints, then refining them as you get to know the target language.

### Examples of language constraints

**Kernel languages**:
- [Haskell constraints](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-haskell/src/main/haskell/Hydra/Sources/Haskell/Language.hs) - Written in DSL
- [JSON constraints](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-ext/src/main/haskell/Hydra/Sources/Json/Schema/Language.hs) - Very constrained (no functions)

**Extended languages**:
- [Java constraints](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-java/src/main/java/hydra/sources/java/Language.java) - OOP language
- [Python constraints](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-python/src/main/python/hydra/sources/python/language.py) - Dynamic language

It is preferable to use the DSL, as that allows the language constraints to be propagated into each Hydra
implementation through code generation.

**Note**: It is conventional in Hydra to define a list of reserved words for the target language in the same module as
the language constraints.
See for example the reserved-words definition in the [Java
constraints](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-java/src/main/java/hydra/sources/java/Language.java),
or `reservedWords` in the
[Haskell constraints](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-haskell/src/main/haskell/Hydra/Sources/Haskell/Language.hs).

## Step 3: Generate Haskell sources

When you create your coder and serializer in steps 4 and 5,
you will use Haskell sources (assuming you are using Hydra-Haskell as your jumping-off point)
which are generated from the syntax model and language constraints you have just defined in steps 1 and 2.
These generated Haskell sources provide strongly-typed representations of your target language's syntax,
which your coder will construct and your serializer will render to text.

### For kernel languages

Create sources in:
- `packages/hydra-haskell/src/main/haskell/Hydra/Sources/NewLang/Syntax.hs`
- `packages/hydra-haskell/src/main/haskell/Hydra/Sources/NewLang/Language.hs`

Add them to
[Sources/All.hs](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-haskell/src/main/haskell/Hydra/Sources/All.hs),
then use the [Hydra-Haskell README](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-haskell)
instructions
to generate the Haskell code:

```haskell
-- In packages/hydra-haskell REPL
import Hydra.Generation
-- writeHaskell takes: output dir, universe modules, modules to generate
writeHaskell "../../dist/haskell/hydra-kernel/src/main/haskell" mainModules [newLangSyntaxModule, newLangLanguageModule]
```

### For extended languages

Create sources in:
- `packages/hydra-newlang/src/main/haskell/Hydra/Sources/NewLang/Syntax.hs`
- `packages/hydra-newlang/src/main/haskell/Hydra/Sources/NewLang/Language.hs`

Add them to the appropriate registry in heads/haskell, then generate:

```haskell
-- In heads/haskell REPL or script
import Hydra.Generation
let universeModules = kernelModules ++ hydraExtModules
writeHaskell "../../dist/haskell/hydra-kernel/src/main/haskell" universeModules [newLangSyntaxModule, newLangLanguageModule]
```

After generation, you will be able to import the generated code:

```haskell
import qualified Hydra.NewLang.Syntax as NL
import Hydra.NewLang.Language
```

## Step 4: Create a coder

Now that you have a model for your target language, and have defined the language constraints,
you need a way of mapping native Hydra expressions into that language.
You can split this task into two parts: a coder (this step), and a serializer (step 5).

A central idea of Hydra is that the kernel should be defined once, in a Hydra DSL,
and then mapped into various host languages using language-specific *coders*.
Currently, the Hydra kernel and also the language coders are written in Haskell.

### Examples of coders

**Kernel language coders**:
- [Haskell coder](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-haskell/src/main/haskell/Hydra/Sources/Haskell/Coder.hs) - ~600 lines, very close to Hydra Core
- [JSON coder](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-ext/src/main/haskell/Hydra/Sources/Json/Schema/Coder.hs) - Data format coder

**Other language coders** (each in its own package; the Java and Python coders are authored host-natively):
- [Java coder](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-java/src/main/java/hydra/sources/java/Coder.java) (`hydra-java`) - OOP patterns
- [Python coder](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-python/src/main/python/hydra/sources/python/coder.py) (`hydra-python`) - Dynamic typing
- [TypeScript coder](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-typescript/src/main/haskell/Hydra/Sources/TypeScript/Coder.hs) (`hydra-typescript`) - Haskell DSL

Note that there are also many coders for [other
languages](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-ext/src/main/haskell/Hydra/Sources)
in which we do not have full Hydra implementations (Avro, Protobuf, GraphQL, etc.).

### Purpose

In terms of implementing Hydra in a new language,
the purpose of creating a language coder is that all of the Hydra kernel code which is written in a Hydra DSL can be
automatically ported to the new language, saving work and ensuring parity across implementations.
The coder can then also be used to port other, non-kernel code.

### Implementation notes

While step 1 might have been very time-consuming but relatively simple, step 4 is more complex.
LLMs will be of more limited usefulness here.
Your coder must operate both at the type level (mapping Hydra type expressions into equivalent class or interface
definitions in the target language) and also at the term level (mapping Hydra term expressions into equivalent values,
data structures, and executable code).
Writing such a coder is one of the most challenging development tasks in Hydra,
and this simple guide will not attempt to break it down into a step-by-step recipe. However, some notes:

* The top-level structure of these coders conforms to a standard API; see how coders are registered in
  [Hydra/ExtGeneration.hs](https://github.com/CategoricalData/hydra/blob/main/heads/haskell/src/main/haskell/Hydra/ExtGeneration.hs).
* The coder only needs to be unidirectional; for programming language coders,
  we are usually not interested in mapping native programs in the target language back into Hydra Core.
* There will usually be a helper object, e.g. called "namespaces" or "aliases",
  which is passed into each function that deals with qualified names.
* The greater the semantic distance between Hydra Core and the target language,
  the larger and more complex the coder will need to be.
  For example, Haskell is very close to Hydra Core, so the Haskell coder is about 600 lines of code.
  Java is more remote, and requires more than 1500 lines of code.
* When targeting a language family with shared syntax but different conventions, consider a single
  coder parameterized by dialect rather than separate coders. The dialect parameter controls naming
  conventions (e.g. `car` vs `first`), constructor syntax (e.g. `make-` vs `->`), module
  declarations, and other dialect-specific details, while the core type/term mapping remains shared.
  This approach was used for the four Lisp dialects (Clojure, Scheme, Common Lisp, Emacs Lisp).
* Strict/eager target languages expose ordering issues that lazy Haskell hides. Watch for: `let`
  bindings referencing variables not yet bound, recursive `let` causing infinite loops, and
  `if-else` evaluating both branches.

### Where to place your coder

- **For a new language**: create a package `packages/hydra-<newlang>/`
  and put the coder at `packages/hydra-<newlang>/src/main/haskell/Hydra/Sources/NewLang/Coder.hs`
  (written in the Haskell DSL, then code-generated), following `packages/hydra-typescript/` or `packages/hydra-lisp/`.
- **For data-format and non-host languages**: add the coder under `packages/hydra-ext/src/main/haskell/Hydra/Sources/`.

## Step 5: Create the serializer

Now that you have the coder and the language constraints which allow you to map Hydra Core expressions into an abstract
syntax tree for your language, you need to also map the abstract syntax tree into a concrete syntax.
Compared to some of the steps above, this is one of the conceptually simplest tasks, and requires little explanation.

It will be helpful to re-use the built-in
[hydra.core.ast](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/Ast.hs)
module here.

### Examples of serializers

**Kernel languages**:
- [Haskell SerDe](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-haskell/src/main/haskell/Hydra/Sources/Haskell/Serde.hs) - Written in DSL
- [JSON SerDe](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-ext/src/main/haskell/Hydra/Sources/Json/Schema/Serde.hs) - Simple format

**Other languages** (each in its own package; authored host-natively):
- [Java SerDe](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-java/src/main/java/hydra/sources/java/Serde.java) - Handles complex syntax
- [Python SerDe](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-python/src/main/python/hydra/sources/python/serde.py) - Indentation-based syntax

Note that while "SerDe" stands for "serializer and deserializer",
you will only need the former; we have no need to map *from* expressions in the target language, as noted above.

## Step 6: Register and generate code

Now the fun part.
You have your coder and serializer, and you're ready to translate Hydra's kernel code and test suite from the Haskell
DSL into the compile-time environment of the host language.

### Register code generation functions

Add your language's code generation functions to the appropriate module:

**For kernel languages**, add to
[Hydra/Generation.hs](https://github.com/CategoricalData/hydra/blob/main/heads/haskell/src/main/haskell/Hydra/Generation.hs):

```haskell
writeNewLang :: FilePath -> [Module] -> [Module] -> IO ()
writeNewLang = generateSources moduleToNewLang newLangLanguage doExpand doHoistCase doHoistPoly
```

**For extended languages**, add to
[Hydra/ExtGeneration.hs](https://github.com/CategoricalData/hydra/blob/main/heads/haskell/src/main/haskell/Hydra/ExtGeneration.hs):

```haskell
writeNewLang :: FilePath -> [Module] -> [Module] -> IO ()
writeNewLang = generateSources moduleToNewLang newLangLanguage doExpand doHoistCase doHoistPoly
```

The three boolean flags (`doExpand`, `doHoistCase`, `doHoistPoly`) control term transformations
applied before code generation. See the existing definitions of `writeJava` and `writePython` for
typical settings.

See existing examples:
- `writeHaskell` in [Hydra/Generation.hs](https://github.com/CategoricalData/hydra/blob/main/heads/haskell/src/main/haskell/Hydra/Generation.hs)
- `writeJava` and `writePython` in [Hydra/ExtGeneration.hs](https://github.com/CategoricalData/hydra/blob/main/heads/haskell/src/main/haskell/Hydra/ExtGeneration.hs)

### Generate native sources

Start by creating a new top-level directory for your implementation: `packages/hydra-newlang`.

Using the `writeNewLang` function you just registered:

```haskell
-- In heads/haskell REPL
import Hydra.Generation
let universeModules = kernelModules ++ hydraExtModules
writeNewLang "../dist/newlang/hydra-kernel/src/main/newlang" universeModules mainModules
writeNewLang "../dist/newlang/hydra-kernel/src/test/newlang" universeModules testModules
```

Examples for existing implementations:
- **Java**: See [Hydra-Java README](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-java)
  for generation examples
- **Python**: Uses `writePython` from Hydra/ExtGeneration.hs

Once you have generated the sources, make sure they compile.
If not, iterate on your coder and/or serializer.
Expect many iterations: compilation errors often point to gaps in the coder's handling of specific type or term
patterns (e.g. lambda cast types, polymorphic method signatures, type annotations on intermediate expressions).
Type inference issues in the Hydra kernel can also surface as codegen errors; if a generated type looks wrong,
trace the issue back to the inferred type annotations on the Hydra IR before assuming the coder is at fault.

## Step 7: Implement standard primitives

As noted above, Hydra has a
[standard library](https://github.com/CategoricalData/hydra/tree/main/overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Lib)
of primitive, or built-in functions.
There are many calls to these functions (though not all of them)
in the Hydra kernel code which will be mapped into your new implementation,
and you will get compile-time or runtime errors if they are not present when you attempt to compile or run the
generated kernel code.

Luckily, most of them are pretty simple and straightforward.
Primitive functions may be implemented in different ways in different Hydra implementations,
though their behavior must be the same across implementations.

### How primitives are organized

**Haskell**:
- Metadata:
  [Hydra/Core/Overlay/Haskell/Libraries.hs](https://github.com/CategoricalData/hydra/blob/main/overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Libraries.hs) (DSL)
- Implementations:
  [Hydra/Core/Overlay/Haskell/Lib](https://github.com/CategoricalData/hydra/tree/main/overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Lib) (native Haskell)

**Java**:
- Metadata + implementations:
  [hydra/core/overlay/java/lib](https://github.com/CategoricalData/hydra/tree/main/overlay/java/hydra-kernel/src/main/java/hydra/core/overlay/java/lib) (bundled together)
- Registry: [hydra/core/overlay/java/lib/Libraries.java](https://github.com/CategoricalData/hydra/blob/main/overlay/java/hydra-kernel/src/main/java/hydra/core/overlay/java/lib/Libraries.java)

**Python**:
- Implementations:
  [hydra/core/overlay/python/lib](https://github.com/CategoricalData/hydra/tree/main/overlay/python/hydra-kernel/src/main/python/hydra/core/overlay/python/lib) (hand-written)

### Requirements for primitives

1. The primitives are available to be referenced by compile-time code in the host language
2. The primitives are available to be called in an interpreted environment
3. All of the required metadata, including the type signature,
   of each primitive can be looked up using the primitive's name
4. The runtime behavior of the primitive conforms to Hydra's language-independent test suite (see step 9)

See
[Graph.hs:57](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Types/Graph.hs#L57)
for the required fields: `name`, `type`, and `implementation`.

Note that while in principle, every Hydra implementation ought to implement every primitive in the standard library,
currently there are small differences (a handful of primitives are not yet implemented in all languages).
At a bare minimum, all of the primitives which are referenced in the Hydra kernel need to be implemented.

**Important**: Simply having implementation files is not enough —
each primitive must also be *registered* in a central registry (e.g.
`Libraries.java` in Java) so it can be looked up by name at runtime.
Periodically compare your registry against the authoritative list in
[Hydra/Core/Overlay/Haskell/Libraries.hs](https://github.com/CategoricalData/hydra/blob/main/overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Libraries.hs) to catch any missing registrations.

### Lazy evaluation and thunking

Hydra's kernel is written in Haskell, which evaluates expressions lazily.
In an eager (strict) language, certain primitives must accept **thunks** (zero-argument functions)
for arguments that should not be evaluated unconditionally.
Without thunking, both branches of a conditional are evaluated before the condition is checked,
turning O(1) short-circuit operations into O(n) full traversals — or worse, causing non-termination
for recursive code that relies on short-circuiting.

Which arguments are lazy is recorded directly in each primitive's metadata: every value parameter
of a primitive's signature carries an `isLazy` flag (`Typing.Parameter.isLazy`). Coders read these
flags rather than hard-coding primitive names, so the set of lazy positions has a single source of
truth — the kernel signatures in `Hydra.Sources.Kernel.Lib.{Logic,Optionals,Eithers,Maps}` (set via
the `lazySig [positions]` helper). The primitives that are lazy today, and the positions the flags
mark, are:

| Primitive | Lazy parameter(s) | Why |
|-----------|-------------------|-----|
| `hydra.core.lib.logic.ifElse` | both `then` and `else` branches | Only the chosen branch should be evaluated |
| `hydra.core.lib.optionals.match` | the `none`-case default value | Only evaluated when the optional is none |
| `hydra.core.lib.optionals.fromOptional` | the default value | Only evaluated when the optional is none |
| `hydra.core.lib.eithers.fromLeft` | the default value | Only evaluated when the Either is Right |
| `hydra.core.lib.eithers.fromRight` | the default value | Only evaluated when the Either is Left |
| `hydra.core.lib.maps.findWithDefault` | the default value | Only evaluated when the key is absent |

To make a new primitive lazy, set the flag on the relevant parameters in its kernel signature; no
coder change is needed, because every coder already consults the metadata (see
[Coder-side thunk wrapping](#coder-side-thunk-wrapping) below).

The host-side mechanism for *honoring* a thunk varies by language; the *decision* of which
arguments to thunk is the same metadata everywhere:

- **Java**: Provides `Supplier<T>` overloads (e.g. `IfElse.lazy(boolean, Supplier<X>, Supplier<X>)`)
  alongside the eager versions. The coder wraps lazy arguments in `() -> expr` and dispatches to the
  `lazy`/`applyLazy` method variant.
- **Python**: Uses `callable()` checks at runtime — a zero-argument callable is invoked only when
  needed; otherwise the value is used as-is. The coder wraps lazy arguments in `lambda: expr`.
- **TypeScript**: Same shape as Python — `typeof x === "function"` checks at runtime; the coder
  wraps lazy positions in `() => expr`.
- **Lisp dialects**: The coder rewrites `ifElse` to the dialect's native lazy `if`, and wraps other
  lazy positions in nullary lambdas (`(lambda () expr)`); the runtime forces them on demand.
- **Scala**: By-name parameters (`def ifElse[A](cond)(t: => A)(e: => A): A`) give laziness for free —
  the compiler inserts the thunk at every call site, so the Scala coder needs no per-argument
  wrapping and does not consult the flags.

If your host language is eager by default (which includes most languages other than Haskell),
you **must** implement this thunking strategy. Omitting it will cause severe performance degradation
and potentially incorrect evaluation of recursive kernel functions like `freeVariablesInTerm`,
`rewriteTerm`, and `foldOverTerm`.

### Eager `let` bindings in the kernel

Beyond primitive thunking, Haskell's lazy `let` bindings can cause performance issues when
translated to eager languages. If a kernel function computes a default value in a `let` binding
but only uses it in some branches of a case statement, the default is evaluated unconditionally
in eager languages. For example, `freeVariablesInTerm` originally computed a `dfltVars` fold over
all subterms in a `let`, then used it only in the default case — meaning the expensive fold ran
even for `Variable` nodes where the result is trivially a singleton set. The fix was to wrap the
default computation in a lambda (`_ -> ...`) in the kernel DSL source, making it lazy in all
languages. If you encounter unexpected performance degradation in kernel functions, check for
eagerly-evaluated `let` bindings that are only used in some code paths.

A coder can also defend against this structurally, so authors don't have to remember the
lambda-wrapping. The Java and Python coders thunk a `let` binding (emit `hydra.core.overlay.java.util.Lazy<>` /
`Lazy(lambda: ...)`) when it is complex and non-trivial — `isComplexBinding && !isTrivialTerm`.
This is what makes the let-bound default form (`"dflt">: recurse @@ var "term"`) safe even
without an explicit `λ_.`; before that rule, the Java coder emitted such a default eagerly and
`substTypesInTerm` was exponential in term depth (#372). A new strict target should apply the
same thunking predicate rather than relying on every DSL author to wrap defaults by hand.

### Data structure performance

The kernel uses maps and sets extensively (`Graph.primitives`, `Graph.schemaTypes`, free variable
sets, etc.). A naive implementation using association lists or sorted linked lists will cause O(n)
per lookup/insert, leading to O(n^2) or worse behavior in code generation. Use hash-based or
tree-based collections with O(1) or O(log n) amortized operations. Clojure's experience showed
that switching from sorted-list maps/sets to native hash maps/sets reduced module loading time
from 55 seconds to 5 seconds.

### Coder-side thunk wrapping

Making primitives thunk-aware (step 7) is necessary but not sufficient. The **coder** must also
generate thunk wrappers at call sites — wrapping the lazy argument in a zero-argument function
before passing it to the primitive. Without this, the argument is still evaluated eagerly before
being passed.

The coder decides *which* arguments to wrap by reading the applied primitive's per-parameter
`isLazy` flags, not by matching primitive names. Each coder has a small helper
(`lazyFlagsForPrimitive` in the Java/Python/TypeScript coders; `lazyFlagsForPrimitiveTerm` /
`primIsLazyAt` in the Lisp coder) that looks the primitive up in `Graph.graphPrimitives`, reads
`parameterIsLazy` for each parameter of its signature, and returns the flags in order. At a
fully-applied call site the coder zips the arguments against these flags and wraps the `true`
positions in the host's thunk form. Because the flags come from kernel metadata, all coders agree
on the lazy set automatically, and adding a lazy parameter to a primitive requires no coder change
(this replaced the prior per-coder hard-coded name tables; see issue #391).

**Self-host trap — your host's own primitive registry must carry the flags too.** The flag-reading
above works only if the primitive in `Graph.graphPrimitives` actually has `isLazy` set on its
signature. When Haskell is the host this is guaranteed by the kernel registry (see
[Per-parameter signature metadata](adding-primitives.md#per-parameter-signature-metadata-eg-laziness)).
But when *your* language hosts code generation (self-hosting), the primitives come from *your*
hand-written registry, and the same trap applies one level deeper: if you derive a primitive's
`TermSignature` from its type scheme alone (e.g. `typeSchemeToTermSignature(type())`), every
parameter's `isLazy` defaults to false and the coder emits zero thunks — even though the call-site
logic is correct. Each host registry must therefore stamp the lazy positions onto the signature it
registers (Java does this in `PrimitiveFunction.signatureWithLaziness()` driven by a per-class
`lazyParams()` override; Python threads a `lazy_args` list through `prims.default_primitive_definition`).
Separately, the **runtime implementation** of each lazy primitive must *force* the thunk it may
receive — e.g. `findWithDefault` returns `def() if callable(def) else def` on a miss — because the
coder now passes a thunk where it used to pass a value. Forgetting either half passes Haskell-hosted
generation but fails self-host (the symptom that motivated the #391 self-host fix).

#### Self-host requires the lib pass + redirect in your host's generation driver (#473)

Under #473, primitive **definitions** (`PrimitiveDefinition` metadata) live in the language-independent
`hydra.core.lib.*` modules, while each host's native **implementations** live alongside at
`hydra.core.overlay.<lang>.lib.*` (the analog of Haskell's `Hydra.Core.Overlay.Haskell.Lib.*`).
The relocation is performed
**entirely by the generation driver**, not by any coder — so when your language hosts code generation
(self-hosting), your host's bootstrap driver (e.g. `heads/<lang>/.../Bootstrap.*`, the analog of
`heads/haskell/src/exec/bootstrap-from-json/Main.hs`) must do two things the Haskell driver does:

1. **Lib pass**: emit the `hydra.core.lib.*` `PrimitiveDefinition` def-modules from their *lowered* form
   (`hydra.core.codegen.lowerPrimitiveDefinitions`), with a universe that lowers only the lib modules.
2. **Redirect**: rewrite generated *consumer* references to the relocated impl path
   (`hydra.core.lib.<sub>` → `hydra.core.overlay.<lang>.lib.<sub>`), in whatever syntactic form your language uses —
   dotted member access/imports (Java/Python/Scala/Clojure), R7RS `(hydra core lib X)` →
   `(hydra core overlay <lang> lib X)`
   (Scheme), or flat-symbol rename `hydra_core_lib_<sub>_` → `hydra_core_overlay_<lang>_lib_<sub>_` plus dropping the
   def-module from `:use` clauses (Common Lisp / Emacs Lisp). The redirect must run **last** (over both
   `src/main` and `src/test`) and must **skip the `hydra/core/lib/` directory** — those are the def-modules,
   which keep their canonical `hydra.core.lib.*` names; redirecting them relocates the def-modules on top of
   the impls. Primitive *name strings* (quoted `"hydra.core.lib..."`) must also be preserved (protect them
   with a sentinel before redirecting).

Two non-driver gaps to watch when a host self-hosts after the relocation: the per-cell
`setup-<lang>-target.sh` and the host's own bootstrap loaders may hardcode the old `hydra/core/lib/` impl
paths — point them at `hydra/core/overlay/<lang>/lib/`. Like #391, forgetting any of this passes Haskell-hosted
generation but breaks self-host (`cannot find symbol` / `'PrimitiveDefinition' object is not callable` /
`Wrong type to apply: PrimitiveDefinition`).

When auto-detecting type variables from the type schemes of primitives, be aware that type variable names
containing dots (e.g. `hydra.core.util.Comparison`) are nominal type references, not universally
quantified type parameters. Exclude qualified names to avoid incorrect generalization.

**Important: erase type-application wrappers when matching the application head.**
Polymorphic primitives like `ifElse` are typically wrapped in one or more `Term_typeApplication`
layers in the kernel JSON. The head of `App(App(App(TypeApp(Var "ifElse", T)), c), t), e)` is
*not* `Var "ifElse"` — your `termHeadVariable`-equivalent helper must recurse through
`Term_typeApplication` (and `Term_annotated`) to find the underlying variable name. If you skip
this, your detection will fire only for monomorphic primitives and silently miss most of the
kernel's `ifElse`/`cases`/`fromOptional` call sites. The Python coder handles this in
`flatten_application` (which also unwraps annotations); the TypeScript coder does the same in
`termHeadVariable`.

### Primitive infrastructure

In addition to the implementations themselves, you need supporting infrastructure:

- A **base class or protocol** defining the `Primitive` interface (name, type scheme, implementation)
- **TermCoder factories** that bridge between host-language values and Hydra `Term`s
- A **registry** function that assembles all primitives into a `Graph`

| Language | Key files |
|----------|-----------|
| Java | [PrimitiveFunction.java](https://github.com/CategoricalData/hydra/blob/main/overlay/java/hydra-kernel/src/main/java/hydra/core/overlay/java/tools/PrimitiveFunction.java), [Libraries.java](https://github.com/CategoricalData/hydra/blob/main/overlay/java/hydra-kernel/src/main/java/hydra/core/overlay/java/lib/Libraries.java) |
| Python | [hydra/dsl/prims.py](https://github.com/CategoricalData/hydra/blob/main/overlay/python/hydra-kernel/src/main/python/hydra/core/overlay/python/dsl/prims.py), [hydra/sources/libraries.py](https://github.com/CategoricalData/hydra/blob/main/overlay/python/hydra-kernel/src/main/python/hydra/core/overlay/python/sources/libraries.py) |

## Step 8: Implement runtime foundation types

The generated kernel code imports a small set of types that must exist before anything compiles.
These are language-specific representations of Hydra's core algebraic types:

- **Optional** (with explicit present/absent cases — e.g. `Given`/`None_` or equivalent)
- **Either** (with `Left`/`Right`)
- **Unit** (the empty product type)
- **Lazy** (memoized deferred evaluation — needed for recursive let bindings)
- **Immutable collections** (if your language's standard collections are mutable)

| Language | Module |
|----------|--------|
| Java | [hydra/core/overlay/java/util/](https://github.com/CategoricalData/hydra/tree/main/overlay/java/hydra-kernel/src/main/java/hydra/core/overlay/java/util) (`Maybe`, `Either`, `Lazy`, `Unit`, `Pair`, `Tuple`) |
| Python | Native `Given`/`None_`, `Left`/`Right`, `FrozenDict`, `frozenlist`, `Node` are defined in the overlay module `hydra.core.overlay.python.dsl.python` (under `overlay/python/hydra-kernel/src/main/python/hydra/core/overlay/python/`). |

## Step 9: Create test runners

Hydra includes a hydra-kernel test suite which is intended to be evaluated in the same way across
implementations, ensuring parity. The sources for the test suite can be found in the Haskell DSL at
[Hydra/Sources/Test](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-kernel/src/main/haskell/Hydra/Sources/Test).

See the [Testing wiki page](https://github.com/CategoricalData/hydra/wiki/Testing) for comprehensive documentation.

### Universal test cases

The hydra-kernel test suite uses **universal test cases** -- each test case is defined once and produces
both a kernel-style test (where `reduceTerm` evaluates the test expression) and a generation-style
test (where the target runtime evaluates natively generated code). Both styles are generated to
`dist/<lang>/hydra-kernel/src/test/<lang>/` from a single source definition.

- **Kernel evaluation** validates that Hydra's runtime works correctly in your implementation. Your
  implementation runs test cases against its own kernel (primitives, type checker, reducer, etc.).
  This answers: *"Does the Hydra kernel behave correctly in this language?"*

- **Generation evaluation** validates that Hydra's code generators produce correct output for your
  language. The same test cases are used to generate native code in the target language, then verify
  that the generated code compiles and produces the expected results. This answers: *"Does code
  generated by Hydra work correctly in the target language?"*

In other words, kernel evaluation exercises Hydra-as-interpreter, while generation evaluation
exercises Hydra-as-compiler. Both are generated to `dist/<lang>/hydra-kernel/src/test/<lang>/`
and both need a hand-written test runner.

Test runners should produce structured benchmark JSON with per-group timing data (not just aggregate
pass/fail counts) so results appear in the benchmark dashboard. Each group needs `path`,
`totalTimeMs`, `passed`, `failed`, `skipped`, and `subgroups`. The JSON must include a `metadata`
object with `language`, `commit`, `branch`, `timestamp`, and `commitMessage`.

Test cases tagged `{value: "disabled"}` exercise unresolved upstream inference limitations
(let-polymorphism over-generalization, Y-combinator typing, etc.) and should be skipped rather than
counted as failures, matching Python's `is_disabled(tcase)` behavior.

**Passing all test cases in the hydra-kernel test suite (both kernel and generation evaluation) is the
criterion for a complete Hydra implementation.**

### Examples of test runners

**Haskell**:
- Suite source: [packages/hydra-kernel/src/main/haskell/Hydra/Sources/Test/TestSuite.hs](https://github.com/CategoricalData/hydra/blob/main/packages/hydra-kernel/src/main/haskell/Hydra/Sources/Test/TestSuite.hs)
  (generated to `dist/haskell/hydra-kernel/src/test/haskell/Hydra/Core/Test/TestSuite.hs`)
- Runner: [heads/haskell/src/test/haskell/Hydra/TestSuiteSpec.hs](https://github.com/CategoricalData/hydra/blob/main/heads/haskell/src/test/haskell/Hydra/TestSuiteSpec.hs) (~100 lines)

**Java**:
- Generated suite: generated to `dist/java/hydra-kernel/src/test/java/hydra/core/test/testSuite/TestSuite.java`
- Runner: [heads/java/src/test/java/hydra/TestSuiteRunner.java](https://github.com/CategoricalData/hydra/blob/main/heads/java/src/test/java/hydra/TestSuiteRunner.java) (~100 lines)

**Python**:
- Generated suite: Generated to `dist/python/hydra-kernel/src/test/python/hydra/core/test/`
- Runner: [heads/python/src/test/python/test_suite_runner.py](https://github.com/CategoricalData/hydra/blob/main/heads/python/src/test/python/test_suite_runner.py)

The generated test data should already be available (from step 6). The test runner is typically
straightforward (around 100 lines in Haskell and Java), though it can be more substantial depending
on the host language's test framework. It handles both kernel and generation evaluation of each
universal test case.

### Build system

As you add a test runner, you will also need an implementation-specific build system to compile
generated code, manage dependencies, and run tests. Examples:

| Language | Build system |
|----------|-------------|
| Haskell | [Stack](https://docs.haskellstack.org/) (`stack build`, `stack test`) with `package.yaml` |
| Java | [Gradle](https://gradle.org/) (`./gradlew build`, `./gradlew test`) with `build.gradle` |
| Python | [uv](https://github.com/astral-sh/uv) + [pytest](https://pytest.org/) with `pyproject.toml` |

## Step 10: Create native DSLs and build applications

OK, now for the *really* fun part.
This is where you depart from the script and create whatever domain-specific languages and/or additional utilities will
be useful in your new implementation, then start building real applications to validate that everything works correctly.

### Essential DSLs

You should start with these three DSLs, and then add others as desired:

1. **Type construction DSL**: Allows developers to build type-level expressions
   - [Haskell Types.hs](https://github.com/CategoricalData/hydra/blob/main/overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Dsl/Types.hs)
   - [Java Types.java](https://github.com/CategoricalData/hydra/blob/main/overlay/java/hydra-kernel/src/main/java/hydra/core/overlay/java/dsl/Types.java)

2. **Term construction DSL**: Allows developers to build term-level expressions
   - [Haskell Terms.hs](https://github.com/CategoricalData/hydra/blob/main/overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Dsl/Terms.hs)
   - [Java Terms.java](https://github.com/CategoricalData/hydra/blob/main/overlay/java/hydra-kernel/src/main/java/hydra/core/overlay/java/dsl/Terms.java)

3. **Term decoding DSL ("expect")**: Allows developers to decode Hydra terms to native programming constructs.
   The generated `hydra.core.extract.model` module (in `dist/<lang>/hydra-kernel/...`) provides the canonical
   translingual decoders; each host may add thin native helpers alongside.

### Additional useful DSLs

You may find it useful to define:
- [Type constructors](https://github.com/CategoricalData/hydra/blob/main/overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Dsl/Types.hs)
- [Shorthand primitives](https://github.com/CategoricalData/hydra/blob/main/overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Dsl/Prims.hs)
- Individual DSLs for specific Hydra kernel modules,
  e.g. the [hydra.core.model DSL](https://github.com/CategoricalData/hydra/blob/main/overlay/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Overlay/Haskell/Dsl/Meta/Core.hs) in Haskell

The last of these are only necessary if you plan to define new source-of-truth modules in your implementation,
rather than just receiving generated code from Hydra-Haskell.

### Build applications

Time to start using the new Hydra implementation, surfacing any bugs, and filling in gaps.
Build real applications to validate that your implementation works correctly and has good ergonomics for developers in
the target language.
Implementations are allowed and expected to vary in the DSLs and utilities they provide,
so as to make the best use of the programming constructs and libraries available in the particular host language.

## Step 11: Building and bootstrapping

Now let's turn it up to 11.

The previous ten steps give you a working Hydra implementation: it can load generated kernel modules,
run the standard library, and pass the universal test suite. The final step is to bring the new
implementation into Hydra's full development lifecycle so it stays in step with the kernel and so
regressions are caught automatically. There are four pieces, in order:

**1. Implement code generation I/O (self-hosting).**
For your implementation to *generate* Hydra code (not just run it), you need an I/O wrapper that
loads modules from JSON, assembles a bootstrap `Graph` with all standard primitives, runs the code
generation pipeline (the coder + serializer from steps 4–5), and writes output files. Once this
exists, your implementation can participate in Hydra's bootstrapping demo as both source and target.

| Language | Module |
|----------|--------|
| Java | [hydra/build/overlay/java/Generation.java](https://github.com/CategoricalData/hydra/blob/main/overlay/java/hydra-build/src/main/java/hydra/build/overlay/java/Generation.java), [hydra/Bootstrap.java](https://github.com/CategoricalData/hydra/blob/main/heads/java/src/main/java/hydra/Bootstrap.java) |
| Python | [hydra/generation.py](https://github.com/CategoricalData/hydra/blob/main/heads/python/src/main/python/hydra/generation.py), [hydra/bootstrap.py](https://github.com/CategoricalData/hydra/blob/main/heads/python/src/main/python/hydra/bootstrap.py) |
| Haskell | [Hydra/Generation.hs](https://github.com/CategoricalData/hydra/blob/main/heads/haskell/src/main/haskell/Hydra/Generation.hs) |

**2. Wire the implementation into the sync workflow.**
Add `<lang>` to the `ALL_LANGS` list in `bin/sync.sh` and to the per-target switch
in `heads/haskell/bin/transform-json-to-target.sh` (and add a per-target wrapper
`bin/sync-<lang>.sh` if you want a single-language convenience entry point). Once
the language is in the matrix, `bin/sync.sh --hosts <lang> --targets <lang>`
will regenerate it. See [code-generation.md](code-generation.md) for the
end-to-end shape these scripts follow.

**3. Demonstrate bootstrapping end-to-end.**
Use `bin/run-bootstrapping-demo.sh` to confirm that your implementation can generate Hydra code
targeting *every* supported target (including itself), and that *every* supported source can in
turn generate code targeting your implementation. The demo runs an N×M host×target matrix; your
new language adds a row and a column. Both must pass before the implementation is ready for CI.

**4. Add a CI build.**
Add a job to `.github/workflows/ci.yml` so the test suite runs on every push and pull request.
Mirror the structure of an existing job (`common-lisp` and `scheme` are good minimal references):
check out the repo, install the toolchain via `apt-get`, then invoke the implementation's test
runner script.
The job takes its generated sources from the `generate` job (`needs: generate`, then download the `dist-<lang>`
artifact), so add the language to that job's `--hosts`/`--targets` list and upload its `dist/<lang>/` tree there.
The job should fail loudly on any test failure or load error, matching the
project-wide rule against silently swallowing errors — a corollary of Hydra's
[formal rigor as a north star](https://github.com/CategoricalData/hydra/wiki/Concepts#key-design-principles)
design principle.

Without these four pieces — self-hosting I/O, sync integration, a passing bootstrap matrix, and
CI — regressions in your implementation will only surface during local development and may go
unnoticed for long stretches, defeating the cross-implementation parity that the rest of this
recipe sets up.

## Summary

Creating a new Hydra implementation involves:

1. ✅ Define syntax model in Hydra DSL
2. ✅ Define language constraints
3. ✅ Generate Haskell sources from your DSL definitions
4. ✅ Create a coder (AST mapping)
5. ✅ Create a serializer (AST to concrete syntax)
6. ✅ Register code generation functions and generate native sources
7. ✅ Implement standard library primitives
8. ✅ Implement runtime foundation types
9. ✅ Create test runners for universal test cases (kernel and generation evaluation)
10. ✅ Create native DSLs and build applications
11. ✅ Building and bootstrapping

The key insight: most of the implementation is **automatically generated** from DSL sources,
ensuring parity across all Hydra implementations.
The hand-written code falls into well-defined categories: runtime foundation types,
primitive implementations and registry, DSLs, test runners, and (optionally) code generation I/O for self-hosting.

## A note on maintaining hand-written code

As the generated API evolves (e.g. method signatures change, packages are reorganized), hand-written
code must be updated to match. When the generated code is regenerated, run the full build (not just
compilation) to catch breakage early.
