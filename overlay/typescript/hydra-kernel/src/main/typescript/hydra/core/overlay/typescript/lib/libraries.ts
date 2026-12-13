// Hand-written registration of standard hydra.lib.* primitives.
//
// Each generated kernel module that uses a primitive expects a graph in
// which `lookupPrimitive(name)` returns a `Primitive` whose
// `implementation` decodes its args from `Term`, runs the underlying JS
// function, and re-encodes the result.
//
// Mirrors heads/java/src/main/java/hydra/lib/Libraries.java but trimmed
// down: the typeScheme is just rich enough that `arity.primitiveArity`
// can count the function's surface arity (that's all the evaluator
// reads). Type variables in the schemes are nominal-looking strings;
// the evaluator never unifies them.
//
// This file is hand-written but lives under `src/main/` so it ships
// alongside the runtime. It depends on the generated kernel modules
// (`reduction`, `extract/core`, `context`, `graph`, `errors`) which only
// exist after `bin/sync-typescript.sh` populates `dist/typescript/`. The
// head's own `tsconfig.json` therefore excludes this file from
// source-tree type-checking; `tsc` validates it via
// `bin/test-distribution.sh` in the dist tree, where the generated
// modules are siblings of this file. This mirrors how the Java head's
// gradle source-set crossover and the Python head's pyright/pytest
// extraPaths bridge hand-written + generated code into one namespace at
// compile/test time.

import type { Name, Term, Type, TypeScheme } from "../../../model.js";
import type { InferenceContext } from "../../../typing.js";
import type { Graph, Primitive } from "../../../graph.js";
import type { Error as HydraError } from "../../../errors.js";
import type { Either } from "../../../runtime.js";

import * as extractCore from "../../../extract/model.js";
import * as scoping from "../../../scoping.js";
import { createHash } from "node:crypto";

import { defaultImplementations } from "../../../lib/defaults.js";

import * as libChars from "./chars.js";
import * as libFunctions from "./functions.js";
import * as libLists from "./lists.js";
import * as libLiterals from "./literals.js";
import * as libLogic from "./logic.js";
import * as libMaps from "./maps.js";
import * as libMath from "./math.js";
import * as libOrdering from "./ordering.js";
import * as libRegex from "./regex.js";
import * as libSets from "./sets.js";
import * as libStrings from "./strings.js";

// HOF primitives like `maps.alter` need to invoke Hydra closures —
// they take a function argument that's a Term and must call reduceTerm
// with `apply(closure, arg)` to evaluate.
import { reduceTerm } from "../../../reduction.js";
import { termOrderKey } from "../../../ordering.js";
import { removeTermAnnotations } from "../../../strip.js";
import * as lexical from "../../../lexical.js";
// Integral helpers live in a LEAF module so primitive implementations (math.ts)
// can use them without importing this registry — importing back into libraries.ts
// closes a cycle via hydra.core.lexical and breaks the packed npm artifact.
import { INT_WIDTH_BITS, UINT_WIDTH_BITS, wrapInt, floorDivBig, floorModBig } from "./numerics.js";
export { INT_WIDTH_BITS, UINT_WIDTH_BITS, wrapInt, floorDivBig, floorModBig };

// As of issue #446 the `Primitive.implementation` carrier no longer threads
// an `InferenceContext`; the implementation receives only `(graph, args)`.
// The runtime `reduceTerm`, however, still takes a `cx: InferenceContext`
// (it threads one through its own recursion, but never reads it during pure
// reduction). The HOF primitives below — which call `reduceTerm` to evaluate
// a function argument against the graph — therefore feed it this empty
// placeholder context rather than one received from the carrier.
// NOTE: the lazy resolution below is now REDUNDANT — the libraries->lexical->
// math->libraries cycle was removed structurally by moving the integral helpers
// into ./numerics.js (a leaf). It is retained because 0.17.6 shipped with it and
// removing it would mean republishing; it is harmless (one extra indirection).
// Safe to inline back to `const reduceCx = lexical.emptyInferenceContext` in a
// future release.
//
// Resolved LAZILY, not at module load. `lexical` participates in an import
// cycle with this module, so reading `lexical.emptyInferenceContext` at the top
// level hits the temporal dead zone in the PACKED npm artifact and throws
// "Cannot access 'emptyInferenceContext' before initialization" on import.
// (Caught by publish-npm.sh's smoke test; the in-tree test suite loads modules
// in an order that hides it.) A getter defers the read to first use, by which
// point the cycle has resolved.
let _reduceCx: InferenceContext | undefined;
const getReduceCx = (): InferenceContext => {
  if (_reduceCx === undefined) {
    _reduceCx = lexical.emptyInferenceContext as InferenceContext;
  }
  return _reduceCx;
};

// === Term construction helpers ===

const left = <T>(e: HydraError): Either<HydraError, T> => ({ tag: "left", value: e });
const right = <T>(v: T): Either<HydraError, T> => ({ tag: "right", value: v });

const litTerm = (lit: unknown): Term =>
  ({ tag: "literal", value: lit as never });
const tBool = (b: boolean): Term =>
  litTerm({ tag: "boolean", value: b });
const tInt = (n: number, w: "int8" | "int16" | "int32" | "int64" = "int32"): Term =>
  litTerm({ tag: "integer", value: { tag: w, value: n } });
const tBigint = (n: bigint): Term =>
  litTerm({ tag: "integer", value: { tag: "bigint", value: n } });
const tFloat = (f: number, w: "float32" | "float64" = "float64"): Term =>
  litTerm({ tag: "float", value: { tag: w, value: f } });
const tString = (s: string): Term =>
  litTerm({ tag: "string", value: s });
// `b` is `Uint8Array | string` because the kernel `base64ToBinary`
// primitive currently returns its argument unchanged (`(s: string): string`)
// rather than encoding to bytes. Accepting both keeps the Term shape
// runtime-correct without requiring a heap-allocation here.
const tBinary = (b: Uint8Array | string): Term =>
  litTerm({ tag: "binary", value: b });
const tDecimal = (d: libLiterals.Decimal): Term =>
  litTerm({ tag: "decimal", value: d });

const tInject = (typeName: string, fieldName: string, body: Term): Term =>
  ({ tag: "inject", value: {
    typeName: { value: typeName } as Name,
    field: { name: { value: fieldName } as Name, term: body },
  } } as never);

const tOptionalGiven = (v: Term): Term =>
  ({ tag: "optional", value: { tag: "given", value: v } } as never);
const tOptionalNone: Term =
  ({ tag: "optional", value: { tag: "none" } } as never);
const tOptional = <T>(m: { tag: "given"; value: T } | { tag: "none" }, lift: (t: T) => Term): Term =>
  m.tag === "given" ? tOptionalGiven(lift(m.value)) : tOptionalNone;

const tEitherLeft = (v: Term): Term =>
  ({ tag: "either", value: { tag: "left", value: v } } as never);
const tEitherRight = (v: Term): Term =>
  ({ tag: "either", value: { tag: "right", value: v } } as never);

// === Type construction helpers ===

const tyVar = (n: string): Type => ({ tag: "variable", value: { value: n } as never } as never);
const tyInt32: Type = { tag: "literal", value: { tag: "integer", value: { tag: "int32" } as never } as never } as never;
const tyInt8: Type = { tag: "literal", value: { tag: "integer", value: { tag: "int8" } as never } as never } as never;
const tyInt16: Type = { tag: "literal", value: { tag: "integer", value: { tag: "int16" } as never } as never } as never;
const tyInt64: Type = { tag: "literal", value: { tag: "integer", value: { tag: "int64" } as never } as never } as never;
const tyUint8: Type = { tag: "literal", value: { tag: "integer", value: { tag: "uint8" } as never } as never } as never;
const tyUint16: Type = { tag: "literal", value: { tag: "integer", value: { tag: "uint16" } as never } as never } as never;
const tyUint32: Type = { tag: "literal", value: { tag: "integer", value: { tag: "uint32" } as never } as never } as never;
const tyUint64: Type = { tag: "literal", value: { tag: "integer", value: { tag: "uint64" } as never } as never } as never;
const tyBigint: Type = { tag: "literal", value: { tag: "integer", value: { tag: "bigint" } as never } as never } as never;
const tyFloat32: Type = { tag: "literal", value: { tag: "float", value: { tag: "float32" } as never } as never } as never;
const tyFloat64: Type = { tag: "literal", value: { tag: "float", value: { tag: "float64" } as never } as never } as never;
const tyDecimal: Type = { tag: "literal", value: { tag: "decimal" } as never } as never;

// Lookup by string name — convenient inside loop-based registration.
const intTypeOf = (w: string): Type => {
  switch (w) {
    case "int8": return tyInt8;
    case "int16": return tyInt16;
    case "int32": return tyInt32;
    case "int64": return tyInt64;
    case "uint8": return tyUint8;
    case "uint16": return tyUint16;
    case "uint32": return tyUint32;
    case "uint64": return tyUint64;
    case "bigint": return tyBigint;
    default: return tyInt32;
  }
};
const tyBool: Type = { tag: "literal", value: { tag: "boolean" } as never } as never;
const tyString: Type = { tag: "literal", value: { tag: "string" } as never } as never;
const tyBinary: Type = { tag: "literal", value: { tag: "binary" } as never } as never;
const tyUnit: Type = { tag: "unit" } as never;
const tyVoid: Type = { tag: "void" } as never;
const tyFn = (a: Type, b: Type): Type =>
  ({ tag: "function", value: { domain: a, codomain: b } as never } as never);
const tyList = (a: Type): Type =>
  ({ tag: "list", value: a } as never);
const tySet = (a: Type): Type =>
  ({ tag: "set", value: a } as never);
const tyMap = (k: Type, v: Type): Type =>
  ({ tag: "map", value: { keys: k, values: v } as never } as never);
const tyOptional = (a: Type): Type =>
  ({ tag: "optional", value: a } as never);
const tyPair = (a: Type, b: Type): Type =>
  ({ tag: "pair", value: { first: a, second: b } as never } as never);
const tyEither = (a: Type, b: Type): Type =>
  ({ tag: "either", value: { left: a, right: b } as never } as never);
const tyForall = (name: string, body: Type): Type =>
  ({ tag: "forall", value: { parameter: { value: name } as never, body } as never } as never);
const tyFnCurried = (...ts: Type[]): Type =>
  ts.reduceRight((acc, cur) => tyFn(cur, acc));
const scheme = (t: Type, vars: readonly string[] = []): TypeScheme =>
  ({ variables: vars.map((v) => ({ value: v } as never)), body: t, constraints: libMaps.empty } as never);

// Build a TypeScheme with class constraints. `cs` is a list of [typeVar, [className, ...]] pairs.
// At runtime, constraints have type `Map<Name, TypeVariableConstraints>` (an empty map means no
// constraints), where `TypeVariableConstraints.classes` is a *list* of `TypeClassConstraint`
// (each `{tag: "simple", value: <Name>}`) — not a set of Names. The
// inference engine constructs the same shape in inference.ts (e.g.
// `{classes: [{tag: "simple", value: {value: "ordering"}}]}`), and both
// `show.core.typeScheme` and `substitution.substInClassConstraints` rely
// on `classes` being a list (they call `Lists.map` / `concat2` on it).
const schemeC = (t: Type, vars: readonly string[], cs: readonly (readonly [string, readonly string[]])[]): TypeScheme => {
  const m = libMaps.fromList(cs.map(([v, classes]) => [
    { value: v } as never,
    { classes: classes.map((c) => ({ tag: "simple", value: { value: c } } as never)) } as never,
  ]));
  return {
    variables: vars.map((v) => ({ value: v } as never)),
    body: t,
    constraints: m,
  } as never;
};

// Round x to n significant digits. Matches Python's
// _round_to_n_significant in heads/python/.../lib/math.py.
const roundSig = (n: number, x: number): number => {
  if (x === 0 || !Number.isFinite(x)) return x;
  const d = Math.ceil(Math.log10(Math.abs(x)));
  const power = n - d;
  const mag = Math.pow(10, power);
  return Math.round(x * mag) / mag;
};

// === Argument extraction ===

const need = (args: readonly Term[], i: number, what: string): Either<HydraError, Term> =>
  i < args.length
    ? right(args[i]!)
    : left({ tag: "other", value: `expected arg ${i} for ${what}` } as never);

const bind = <A, B>(e: Either<HydraError, A>, f: (a: A) => Either<HydraError, B>): Either<HydraError, B> =>
  e.tag === "left" ? e as Either<HydraError, B> : f(e.value);

// === Primitive constructor ===

// `defaultImplementations` is a `Map<Name, Term>` keyed by `Name` object
// identity, which does not support lookup by a freshly-constructed `Name`
// (JS `Map` uses reference equality, not structural equality). Re-key it
// once by the qualified-name string, mirroring `PrimitiveRegistry` in
// `hydra/primitives.ts`.
const defaultImplementationsByName = new Map<string, Term>(
  Array.from(defaultImplementations, ([name, term]) => [name.value, term]),
);

type Impl = (g: Graph, args: readonly Term[]) => Either<HydraError, Term>;

const prim = (qname: string, ts: TypeScheme, impl: Impl, lazyPositions?: readonly number[], isPure?: boolean): Primitive => {
  const sig = scoping.typeSchemeToTermSignature(ts as any) as any;
  if (lazyPositions && lazyPositions.length > 0) {
    const params: Array<{ isLazy?: boolean }> = (sig as any).parameters ?? [];
    for (const pos of lazyPositions) {
      if (params[pos]) params[pos] = { ...params[pos], isLazy: true };
    }
    (sig as any).parameters = params;
  }
  const defaultImpl = defaultImplementationsByName.get(qname);
  return {
    definition: {
      name: { value: qname } as Name,
      metadata: { tag: "none" },
      signature: sig,
      isPure: isPure !== false,
      isTotal: true,
      defaultImplementation:
        defaultImpl === undefined ? { tag: "none" } : { tag: "given", value: defaultImpl },
    },
    implementation: impl,
  };
};

// A primitive with no native TypeScript implementation, but which declares a portable
// defaultImplementation term (see `defaultImplementations` above). Its implementation folds call
// args into an Application chain over the term and evaluates via reduceTerm, rather than running
// hand-written TS logic.
//
// Note: defaultImpl is already a real, directly-reducible Term (a `{tag: "lambda", ...}` value),
// not an encoded/reified term-as-data requiring a decode step — confirmed by comparing
// defaults.ts's entries against encode/core.ts's real Lambda case (which produces
// `{tag: "inject", ...}`). Mirrors the Java/Python fallback (#609 Stage 2/3).
const defaultFallback = (qname: string, ts: TypeScheme): Primitive => {
  const defaultImpl = defaultImplementationsByName.get(qname);
  if (defaultImpl === undefined) {
    throw new Error(`defaultFallback: no defaultImplementation for ${qname}`);
  }
  const sig = scoping.typeSchemeToTermSignature(ts as any) as any;
  return {
    definition: {
      name: { value: qname } as Name,
      metadata: { tag: "none" },
      signature: sig,
      isPure: true,
      isTotal: true,
      defaultImplementation: { tag: "given", value: defaultImpl },
    },
    implementation: (g, args) => {
      let applied: Term = defaultImpl;
      for (const arg of args) {
        applied = { tag: "application", value: { function_: applied, argument: arg } } as never;
      }
      return reduceTerm(getReduceCx(), g, true, applied) as Either<HydraError, Term>;
    },
  };
};

// Primitives which have no native TypeScript implementation, but do declare a portable
// defaultImplementation term. Spike (#609 Stage 3) validated lists.takeWhile; equality.notEqual
// and functions.{const,flip} were added under #749. functions.compose and
// lists.{compose,foldList,mapList,mapOptional,mapSet} closed out the remaining Group-A names
// (the kernel now declares default terms for the lists.* versions too, converted from plain
// `define` to `defineWithDefault`). Remaining non-Group-A gaps: eithers.{apply,compose,pure},
// optionals.{foldList,mapList,mapSet}, sets.filter.
const defaultFallbackPrimitives = (alreadyNative: ReadonlySet<string>): readonly Primitive[] => {
  const candidates: ReadonlyArray<readonly [string, TypeScheme]> = [
    ["hydra.core.lib.lists.takeWhile", scheme(tyFnCurried(tyFn(tyVar("x"), tyBool), tyList(tyVar("x")), tyList(tyVar("x"))), ["x"])],
    ["hydra.core.lib.equality.notEqual", schemeC(tyFnCurried(tyVar("x"), tyVar("x"), tyBool), ["x"], [["x", ["equality"]]])],
    ["hydra.core.lib.functions.const", scheme(tyFnCurried(tyVar("t1"), tyVar("t2"), tyVar("t1")), ["t1", "t2"])],
    ["hydra.core.lib.functions.flip", scheme(tyFnCurried(tyFnCurried(tyVar("t1"), tyVar("t2"), tyVar("t3")), tyVar("t2"), tyVar("t1"), tyVar("t3")), ["t1", "t2", "t3"])],
    ["hydra.core.lib.functions.compose", scheme(tyFnCurried(tyFn(tyVar("t2"), tyVar("t3")), tyFn(tyVar("t1"), tyVar("t2")), tyVar("t1"), tyVar("t3")), ["t1", "t2", "t3"])],
    ["hydra.core.lib.lists.compose", scheme(tyFnCurried(tyFn(tyVar("x"), tyList(tyVar("y"))), tyFn(tyVar("y"), tyList(tyVar("z"))), tyVar("x"), tyList(tyVar("z"))), ["x", "y", "z"])],
    ["hydra.core.lib.lists.foldList", scheme(tyFnCurried(tyFnCurried(tyVar("x"), tyVar("y"), tyList(tyVar("x"))), tyVar("x"), tyList(tyVar("y")), tyList(tyVar("x"))), ["x", "y"])],
    ["hydra.core.lib.lists.mapList", scheme(tyFnCurried(tyFn(tyVar("x"), tyList(tyVar("y"))), tyList(tyVar("x")), tyList(tyList(tyVar("y")))), ["x", "y"])],
    ["hydra.core.lib.lists.mapOptional", scheme(tyFnCurried(tyFn(tyVar("x"), tyList(tyVar("y"))), tyOptional(tyVar("x")), tyList(tyOptional(tyVar("y")))), ["x", "y"])],
    ["hydra.core.lib.lists.mapSet", schemeC(tyFnCurried(tyFn(tyVar("x"), tyList(tyVar("y"))), tySet(tyVar("x")), tyList(tySet(tyVar("y")))), ["x", "y"], [["x", ["ordering"]], ["y", ["ordering"]]])],
  ];
  return candidates
    .filter(([qname]) => !alreadyNative.has(qname) && defaultImplementationsByName.has(qname))
    .map(([qname, ts]) => defaultFallback(qname, ts));
};

// === Curried-arity bridges ===
//
// For most primitives the decode/call/encode boilerplate fits a small set
// of shapes. These helpers cover the common cases. For anything outside
// these shapes, write a one-off implementation.

// Unary: decode arg with `dec`, apply `f`, encode with `enc`.
const u1 = <A, B>(
  qname: string,
  inT: Type, outT: Type,
  dec: (g: Graph, t: Term) => Either<HydraError, A>,
  f: (a: A) => B,
  enc: (b: B) => Term,
): Primitive =>
  prim(qname, scheme(tyFn(inT, outT)),
    (g, args) =>
      bind(need(args, 0, qname), (a0) =>
        bind(dec(g, a0), (a) => right(enc(f(a))))));

// Binary flat (positional).
const u2 = <A, B, C>(
  qname: string,
  in1: Type, in2: Type, outT: Type,
  dec1: (g: Graph, t: Term) => Either<HydraError, A>,
  dec2: (g: Graph, t: Term) => Either<HydraError, B>,
  f: (a: A, b: B) => C,
  enc: (c: C) => Term,
  lazyPositions?: readonly number[],
): Primitive =>
  prim(qname, scheme(tyFn(in1, tyFn(in2, outT))),
    (g, args) =>
      bind(need(args, 0, qname), (a0) =>
        bind(need(args, 1, qname), (a1) =>
          bind(dec1(g, a0), (x) =>
            bind(dec2(g, a1), (y) => right(enc(f(x, y))))))),
    lazyPositions);

// Decode aliases.
const dInt32 = (g: Graph, t: Term) => extractCore.int32(g, t) as Either<HydraError, number>;
const dInt64 = (g: Graph, t: Term) => extractCore.int64(g, t) as Either<HydraError, bigint>;
const dBigint = (g: Graph, t: Term) => extractCore.bigint(g, t) as Either<HydraError, bigint>;
const dFloat32 = (g: Graph, t: Term) => extractCore.float32(g, t) as Either<HydraError, number>;
const dFloat64 = (g: Graph, t: Term) => extractCore.float64(g, t) as Either<HydraError, number>;
const dBool = (g: Graph, t: Term) => extractCore.boolean_(g, t) as Either<HydraError, boolean>;
const dString = (g: Graph, t: Term) => extractCore.string_(g, t) as Either<HydraError, string>;
const dBinary = (g: Graph, t: Term) => extractCore.binary(g, t) as Either<HydraError, Uint8Array>;
const dAny = (_g: Graph, t: Term): Either<HydraError, Term> => right(t);

// Object-level values are compared by their order key (#848): union variants compare in declared order, and
// annotations are ignored at every depth. Map keys and set elements are also stored without annotations.
const orderKey = (g: Graph, t: Term): Either<HydraError, Term> =>
  (termOrderKey as never as (g: Graph, t: Term) => Either<HydraError, Term>)(g, t);

const stripKey = (t: unknown): Term => (removeTermAnnotations as never as (t: Term) => Term)(t as Term);

// Compare two values by their order keys, using the structural comparator on the keys.
const compareByKey = (g: Graph, a: Term, b: Term): Either<HydraError, number> =>
  bind(orderKey(g, a), (ka) => bind(orderKey(g, b), (kb) => right(libOrdering.compareValues(ka, kb))));

// Stable sort by the order key of termOf(x).
const sortByKey = <A>(g: Graph, xs: readonly A[], termOf: (x: A) => Term): Either<HydraError, A[]> => {
  const keyed: Array<[Term, A]> = [];
  for (const x of xs) {
    const r = orderKey(g, termOf(x));
    if (r.tag === "left") return r as never;
    keyed.push([r.value, x]);
  }
  keyed.sort((a, b) => libOrdering.compareValues(a[0], b[0]));
  return right(keyed.map((p) => p[1]));
};

// The order keys of a list of values.
const keysOf = (g: Graph, xs: readonly Term[]): Either<HydraError, Term[]> => {
  const out: Term[] = [];
  for (const x of xs) {
    const r = orderKey(g, x);
    if (r.tag === "left") return r as never;
    out.push(r.value);
  }
  return right(out);
};

// Decode any integer literal (any width) to a JS number. Useful for math
// primitives that accept multiple widths.
const dAnyInt = (_g: Graph, t: Term): Either<HydraError, number> => {
  const lit = (t as { tag: string; value?: { tag?: string; value?: { tag?: string; value?: unknown } } });
  if (lit.tag !== "literal" || lit.value?.tag !== "integer") {
    return left({ tag: "other", value: "expected an integer literal" } as never);
  }
  const v = lit.value.value;
  if (typeof v?.value === "number") return right(v.value);
  if (typeof v?.value === "bigint") return right(Number(v.value));
  return left({ tag: "other", value: "unrecognized integer shape" } as never);
};

// Same for floats.
const dAnyFloat = (_g: Graph, t: Term): Either<HydraError, number> => {
  const lit = (t as { tag: string; value?: { tag?: string; value?: { tag?: string; value?: unknown } } });
  if (lit.tag !== "literal" || lit.value?.tag !== "float") {
    return left({ tag: "other", value: "expected a float literal" } as never);
  }
  const v = lit.value.value;
  if (typeof v?.value === "number") return right(v.value);
  return left({ tag: "other", value: "unrecognized float shape" } as never);
};

// Decode a Decimal literal: { tag: "literal", value: { tag: "decimal", value: Decimal } }.
const dDecimal = (_g: Graph, t: Term): Either<HydraError, libLiterals.Decimal> => {
  const lit = (t as { tag: string; value?: { tag?: string; value?: libLiterals.Decimal } });
  if (lit.tag !== "literal" || lit.value?.tag !== "decimal" || lit.value.value === undefined) {
    return left({ tag: "other", value: "expected a decimal literal" } as never);
  }
  return right(lit.value.value);
};

// === lib.chars ===

const charsPrimitives = (): readonly Primitive[] => [
  u1("hydra.core.lib.chars.isAlpha", tyInt32, tyBool, dInt32, libChars.isAlpha, tBool),
  u1("hydra.core.lib.chars.isAlphaNum", tyInt32, tyBool, dInt32, libChars.isAlphaNum, tBool),
  u1("hydra.core.lib.chars.isDigit", tyInt32, tyBool, dInt32, libChars.isDigit, tBool),
  u1("hydra.core.lib.chars.isLower", tyInt32, tyBool, dInt32, libChars.isLower, tBool),
  u1("hydra.core.lib.chars.isSpace", tyInt32, tyBool, dInt32, libChars.isSpace, tBool),
  u1("hydra.core.lib.chars.isUpper", tyInt32, tyBool, dInt32, libChars.isUpper, tBool),
  u1("hydra.core.lib.chars.toLower", tyInt32, tyInt32, dInt32, libChars.toLower, (n) => tInt(n)),
  u1("hydra.core.lib.chars.toUpper", tyInt32, tyInt32, dInt32, libChars.toUpper, (n) => tInt(n)),
];

// === lib.logic ===

const logicPrimitives = (): readonly Primitive[] => {
  const a = tyVar("a");
  return [
    u1("hydra.core.lib.logic.not", tyBool, tyBool, dBool, libLogic.not, tBool),
    u2("hydra.core.lib.logic.and", tyBool, tyBool, tyBool, dBool, dBool, libLogic.and, tBool, [1]),
    u2("hydra.core.lib.logic.or", tyBool, tyBool, tyBool, dBool, dBool, libLogic.or, tBool, [1]),
    prim("hydra.core.lib.logic.ifElse", scheme(tyFnCurried(tyBool, a, a, a), ["a"]),
      (g, args) =>
        bind(need(args, 0, "ifElse"), (a0) =>
          bind(need(args, 1, "ifElse-then"), (a1) =>
            bind(need(args, 2, "ifElse-else"), (a2) =>
              bind(dBool(g, a0), (b) => right(b ? a1 : a2))))),
      [1, 2]),
  ];
};

// === lib.math ===

// Constraint-polymorphic ('numeric') dispatch for add/sub/mul/negate.
//
// These primitives are registered with a 'numeric' class constraint and identity (Term) coders,
// so the runtime numeric type is discovered by dispatching on the operand's literal variant,
// mirroring the Haskell host's numericBinary/numericUnary (see
// Hydra.Core.Overlay.Haskell.Lib.Math) and Java's NumericDispatch. No typeclass mechanism is
// consulted at runtime — the host has none. Type inference guarantees both operands of a binary
// op share one numeric type, so the dispatch keys on the first operand and requires the second
// to match; a mismatch or a non-numeric operand is an internal invariant violation and fails
// loudly.
//
// Fixed-width integer variants (int8/16/32/64, uint8/16/32/64) hold a JS `number`/`bigint` with
// no automatic two's-complement wraparound, so results are narrowed back to the source width here
// (mirroring Java's NumericDispatch.rewrapInteger); bigint is arbitrary precision, no narrowing.
type NumericOp = "add" | "sub" | "mul" | "negate" | "abs" | "signum";


const applyIntegerOp = (op: NumericOp, x: number | bigint, y?: number | bigint): bigint => {
  const bx = typeof x === "bigint" ? x : BigInt(x);
  const by = y === undefined ? 0n : (typeof y === "bigint" ? y : BigInt(y));
  switch (op) {
    case "add": return bx + by;
    case "sub": return bx - by;
    case "mul": return bx * by;
    case "negate": return -bx;
    case "abs": return bx < 0n ? -bx : bx;
    case "signum": return bx < 0n ? -1n : (bx > 0n ? 1n : 0n);
  }
};

const applyFloatOp = (op: NumericOp, x: number, y?: number): number => {
  switch (op) {
    case "add": return x + (y as number);
    case "sub": return x - (y as number);
    case "mul": return x * (y as number);
    case "negate": return -x;
    case "abs": return Math.abs(x);
    // Math.sign already gives IEEE-correct results for ±0/NaN (sign(-0)=-0, sign(NaN)=NaN).
    case "signum": return Math.sign(x);
  }
};

const numericLiteral = (opName: string, t: Term): { tag: string; value: { tag: string; value: unknown } } => {
  const lit = (t as { tag: string; value?: { tag?: string; value?: { tag?: string; value?: unknown } } });
  if (lit.tag === "literal" && (lit.value?.tag === "integer" || lit.value?.tag === "float")) {
    return lit.value as { tag: string; value: { tag: string; value: unknown } };
  }
  throw new Error(`hydra.core.lib.math.${opName}: expected a numeric literal term`);
};

const numericBinary = (opName: string, op: NumericOp) =>
  (_g: Graph, args: readonly Term[]): Either<HydraError, Term> => {
    const a0 = args[0], a1 = args[1];
    if (a0 === undefined || a1 === undefined) return left({ tag: "other", value: `${opName}: missing argument` } as never);
    const lx = numericLiteral(opName, a0);
    const ly = numericLiteral(opName, a1);
    if (lx.tag !== ly.tag) {
      return left({ tag: "other", value: `hydra.core.lib.math.${opName}: operands are not the same numeric kind` } as never);
    }
    if (lx.tag === "integer") {
      const vx = lx.value as { tag: string; value: number | bigint }, vy = ly.value as { tag: string; value: number | bigint };
      if (vx.tag !== vy.tag) {
        return left({ tag: "other", value: `hydra.core.lib.math.${opName}: integer operands differ in precision` } as never);
      }
      const r = wrapInt(vx.tag, applyIntegerOp(op, vx.value, vy.value));
      return right(litTerm({ tag: "integer", value: { tag: vx.tag, value: r } }));
    }
    const vx = lx.value as { tag: string; value: number }, vy = ly.value as { tag: string; value: number };
    if (vx.tag !== vy.tag) {
      return left({ tag: "other", value: `hydra.core.lib.math.${opName}: float operands differ in precision` } as never);
    }
    const r = applyFloatOp(op, vx.value, vy.value);
    return right(litTerm({ tag: "float", value: { tag: vx.tag, value: vx.tag === "float32" ? Math.fround(r) : r } }));
  };

const numericUnary = (opName: string, op: NumericOp) =>
  (_g: Graph, args: readonly Term[]): Either<HydraError, Term> => {
    const a0 = args[0];
    if (a0 === undefined) return left({ tag: "other", value: `${opName}: missing argument` } as never);
    const l = numericLiteral(opName, a0);
    if (l.tag === "integer") {
      const v = l.value as { tag: string; value: number | bigint };
      const r = wrapInt(v.tag, applyIntegerOp(op, v.value));
      return right(litTerm({ tag: "integer", value: { tag: v.tag, value: r } }));
    }
    const v = l.value as { tag: string; value: number };
    const r = applyFloatOp(op, v.value);
    return right(litTerm({ tag: "float", value: { tag: v.tag, value: v.tag === "float32" ? Math.fround(r) : r } }));
  };

// --- Constraint-polymorphic ('integral') dispatch for div/mod/rem/even/odd ---
//
// div/mod are floor-based (sign follows the divisor); rem is truncated (sign follows the
// dividend) — mirroring the Haskell/Java/Python/Scala hosts' div/mod vs rem split. All three
// guard the zero-divisor case (returning None) before computing. The (minBound, -1) boundary
// needs an explicit wrap-to-minBound on div only (mirroring the other hosts); mod/rem have no
// overflow there. Computed in bigint throughout (unlike the pre-#317 int32-only primitives,
// which used dAnyInt's lossy number coercion) so int64/uint64 stay exact.

type IntegralOp = "div" | "mod" | "rem";

const integralLiteral = (opName: string, t: Term): { tag: string; value: number | bigint } => {
  const lit = (t as { tag: string; value?: { tag?: string; value?: { tag?: string; value?: unknown } } });
  if (lit.tag === "literal" && lit.value?.tag === "integer") {
    return lit.value.value as { tag: string; value: number | bigint };
  }
  throw new Error(`hydra.core.lib.math.${opName}: expected an integer literal term`);
};

const integralBinary = (opName: string, op: IntegralOp) =>
  (_g: Graph, args: readonly Term[]): Either<HydraError, Term> => {
    const a0 = args[0], a1 = args[1];
    if (a0 === undefined || a1 === undefined) return left({ tag: "other", value: `${opName}: missing argument` } as never);
    const vx = integralLiteral(opName, a0), vy = integralLiteral(opName, a1);
    if (vx.tag !== vy.tag) {
      return left({ tag: "other", value: `hydra.core.lib.math.${opName}: integer operands differ in precision` } as never);
    }
    const bx = typeof vx.value === "bigint" ? vx.value : BigInt(vx.value);
    const by = typeof vy.value === "bigint" ? vy.value : BigInt(vy.value);
    if (by === 0n) return right(tOptionalNone);
    let r: bigint;
    if (op === "div") {
      const signedBits = INT_WIDTH_BITS[vx.tag];
      const minBound = signedBits !== undefined ? -(1n << BigInt(signedBits - 1)) : undefined;
      r = (minBound !== undefined && bx === minBound && by === -1n) ? minBound : floorDivBig(bx, by);
    } else if (op === "mod") {
      r = floorModBig(bx, by);
    } else {
      r = bx % by;
    }
    return right(tOptionalGiven(litTerm({ tag: "integer", value: { tag: vx.tag, value: wrapInt(vx.tag, r) } })));
  };

const evenOrOdd = (opName: string, wantEven: boolean) =>
  (_g: Graph, args: readonly Term[]): Either<HydraError, Term> => {
    const a0 = args[0];
    if (a0 === undefined) return left({ tag: "other", value: `${opName}: missing argument` } as never);
    const v = integralLiteral(opName, a0);
    const b = typeof v.value === "bigint" ? v.value : BigInt(v.value);
    const isEven = (b % 2n === 0n);
    return right(tBool(isEven === wantEven));
  };

// --- Constraint-polymorphic ('fractional') dispatch for divide ---
//
// float32/float64 only, unambiguous (no width-collision issue). Native `/` already gives IEEE
// 754 sentinels (±Infinity, NaN) for free per the ECMAScript spec.

const divideBinary = (opName: string) =>
  (_g: Graph, args: readonly Term[]): Either<HydraError, Term> => {
    const a0 = args[0], a1 = args[1];
    if (a0 === undefined || a1 === undefined) return left({ tag: "other", value: `${opName}: missing argument` } as never);
    const lx = numericLiteral(opName, a0), ly = numericLiteral(opName, a1);
    if (lx.tag !== "float" || ly.tag !== "float") {
      return left({ tag: "other", value: `hydra.core.lib.math.${opName}: operands are not the same fractional kind` } as never);
    }
    const vx = lx.value as { tag: string; value: number }, vy = ly.value as { tag: string; value: number };
    if (vx.tag !== vy.tag) {
      return left({ tag: "other", value: `hydra.core.lib.math.${opName}: float operands differ in precision` } as never);
    }
    const r = vx.value / vy.value;
    return right(litTerm({ tag: "float", value: { tag: vx.tag, value: vx.tag === "float32" ? Math.fround(r) : r } }));
  };

const mathPrimitives = (): readonly Primitive[] => {
  const x = tyVar("x");
  const xNumeric = [["x", ["numeric"]]] as const;
  const xIntegral = [["x", ["integral"]]] as const;
  const xFractional = [["x", ["fractional"]]] as const;
  const numericBin = (qname: string, op: NumericOp): Primitive =>
    prim(qname, schemeC(tyFnCurried(x, x, x), ["x"], xNumeric), numericBinary(qname.split(".").pop()!, op));
  const numericUn = (qname: string, op: NumericOp): Primitive =>
    prim(qname, schemeC(tyFn(x, x), ["x"], xNumeric), numericUnary(qname.split(".").pop()!, op));
  const integralBin = (qname: string, op: IntegralOp): Primitive =>
    prim(qname, schemeC(tyFnCurried(x, x, tyOptional(x)), ["x"], xIntegral), integralBinary(qname.split(".").pop()!, op));
  const binFloatFloat = (qname: string, f: (a: number, b: number) => number): Primitive =>
    prim(qname, scheme(tyFnCurried(tyFloat64, tyFloat64, tyFloat64)),
      (g, args) =>
        bind(need(args, 0, qname), (a0) =>
          bind(need(args, 1, qname), (a1) =>
            bind(dAnyFloat(g, a0), (x) =>
              bind(dAnyFloat(g, a1), (y) => right(tFloat(f(x, y))))))));
  const unaryFloatFloat = (qname: string, f: (a: number) => number): Primitive =>
    prim(qname, scheme(tyFn(tyFloat64, tyFloat64)),
      (g, args) =>
        bind(need(args, 0, qname), (a0) =>
          bind(dAnyFloat(g, a0), (x) => right(tFloat(f(x))))));
  return [
    numericBin("hydra.core.lib.math.add", "add"),
    numericBin("hydra.core.lib.math.sub", "sub"),
    numericBin("hydra.core.lib.math.mul", "mul"),
    binFloatFloat("hydra.core.lib.math.pow", (a, b) => Math.pow(a, b)),
    binFloatFloat("hydra.core.lib.math.logBase", (b, x) => Math.log(x) / Math.log(b)),
    numericUn("hydra.core.lib.math.negate", "negate"),
    numericUn("hydra.core.lib.math.abs", "abs"),
    numericUn("hydra.core.lib.math.signum", "signum"),
    prim("hydra.core.lib.math.even", schemeC(tyFn(x, tyBool), ["x"], xIntegral),
      evenOrOdd("even", true)),
    prim("hydra.core.lib.math.odd", schemeC(tyFn(x, tyBool), ["x"], xIntegral),
      evenOrOdd("odd", false)),
    integralBin("hydra.core.lib.math.div", "div"),
    integralBin("hydra.core.lib.math.mod", "mod"),
    integralBin("hydra.core.lib.math.rem", "rem"),
    prim("hydra.core.lib.math.divide", schemeC(tyFnCurried(x, x, x), ["x"], xFractional),
      divideBinary("divide")),
    prim("hydra.core.lib.math.range", scheme(tyFnCurried(tyInt32, tyInt32, tyList(tyInt32))),
      (g, args) =>
        bind(need(args, 0, "range"), (a0) =>
          bind(need(args, 1, "range"), (a1) =>
            bind(dAnyInt(g, a0), (x) =>
              bind(dAnyInt(g, a1), (y) => {
                const els: Term[] = libMath.range(x, y).map((i) => tInt(i));
                return right({ tag: "list", value: els } as never);
              }))))),
    // Trig / transcendental — operate on Float64.
    unaryFloatFloat("hydra.core.lib.math.sin", Math.sin),
    unaryFloatFloat("hydra.core.lib.math.cos", Math.cos),
    unaryFloatFloat("hydra.core.lib.math.tan", Math.tan),
    unaryFloatFloat("hydra.core.lib.math.asin", Math.asin),
    unaryFloatFloat("hydra.core.lib.math.acos", Math.acos),
    unaryFloatFloat("hydra.core.lib.math.atan", Math.atan),
    unaryFloatFloat("hydra.core.lib.math.sinh", Math.sinh),
    unaryFloatFloat("hydra.core.lib.math.cosh", Math.cosh),
    unaryFloatFloat("hydra.core.lib.math.tanh", Math.tanh),
    unaryFloatFloat("hydra.core.lib.math.asinh", Math.asinh),
    unaryFloatFloat("hydra.core.lib.math.acosh", Math.acosh),
    unaryFloatFloat("hydra.core.lib.math.atanh", Math.atanh),
    unaryFloatFloat("hydra.core.lib.math.exp", Math.exp),
    unaryFloatFloat("hydra.core.lib.math.log", Math.log),
    unaryFloatFloat("hydra.core.lib.math.sqrt", Math.sqrt),
    // round/floor/ceiling/truncate: Float -> Float (Haskell semantics —
    // returns the same Float type, just rounded to an integral value).
    prim("hydra.core.lib.math.floor", scheme(tyFn(tyFloat64, tyFloat64)),
      (g, args) =>
        bind(need(args, 0, "floor"), (a0) =>
          bind(dAnyFloat(g, a0), (x) => right(tFloat(Math.floor(x)))))),
    prim("hydra.core.lib.math.ceiling", scheme(tyFn(tyFloat64, tyFloat64)),
      (g, args) =>
        bind(need(args, 0, "ceiling"), (a0) =>
          bind(dAnyFloat(g, a0), (x) => right(tFloat(Math.ceil(x)))))),
    prim("hydra.core.lib.math.round", scheme(tyFn(tyFloat64, tyFloat64)),
      (g, args) =>
        bind(need(args, 0, "round"), (a0) =>
          bind(dAnyFloat(g, a0), (x) => {
            // Haskell's `round` uses banker's rounding (round half to
            // even). JS Math.round rounds half toward +∞ for positives
            // and toward 0 for negatives, neither of which matches.
            if (!Number.isFinite(x)) return right(tFloat(x));
            const floor = Math.floor(x);
            const diff = x - floor;
            if (diff < 0.5) return right(tFloat(floor));
            if (diff > 0.5) return right(tFloat(floor + 1));
            // diff === 0.5: round to even.
            return right(tFloat(floor % 2 === 0 ? floor : floor + 1));
          }))),
    prim("hydra.core.lib.math.truncate", scheme(tyFn(tyFloat64, tyFloat64)),
      (g, args) =>
        bind(need(args, 0, "truncate"), (a0) =>
          bind(dAnyFloat(g, a0), (x) => right(tFloat(Math.trunc(x)))))),
    // `roundFloat n f` rounds `f` to `n` significant digits (not decimal
    // places). Mirrors Python's _round_to_n_significant.
    prim("hydra.core.lib.math.roundFloat", scheme(tyFnCurried(tyInt32, tyFloat64, tyFloat64)),
      (g, args) =>
        bind(need(args, 0, "roundFloat"), (a0) =>
          bind(need(args, 1, "roundFloat"), (a1) =>
            bind(dAnyInt(g, a0), (n) =>
              bind(dAnyFloat(g, a1), (x) => right(tFloat(roundSig(n, x)))))))),
    ...(["float32", "float64"] as const).flatMap((w) => {
      const suf = w === "float32" ? "32" : "64";
      const wFold = w === "float32" ? Math.fround : (x: number) => x;
      return [
        // `roundFloatN n f` rounds `f` to `n` SIGNIFICANT DIGITS (not
        // decimal places). The trailing 32/64 indicates the underlying
        // float width.
        prim(`hydra.core.lib.math.roundFloat${suf}`, scheme(tyFnCurried(tyInt32, tyFloat64, tyFloat64)),
          (g, args) =>
            bind(need(args, 0, `roundFloat${suf}`), (a0) =>
              bind(need(args, 1, `roundFloat${suf}`), (a1) =>
                bind(dAnyInt(g, a0), (n) =>
                  bind(dAnyFloat(g, a1), (x) => right(tFloat(wFold(roundSig(n, x)), w))))))),
        prim(`hydra.core.lib.math.addFloat${suf}`, scheme(tyFnCurried(tyFloat64, tyFloat64, tyFloat64)),
          (g, args) =>
            bind(need(args, 0, `addFloat${suf}`), (a0) =>
              bind(need(args, 1, `addFloat${suf}`), (a1) =>
                bind(dAnyFloat(g, a0), (x) =>
                  bind(dAnyFloat(g, a1), (y) => right(tFloat(wFold(x + y), w))))))),
        prim(`hydra.core.lib.math.subFloat${suf}`, scheme(tyFnCurried(tyFloat64, tyFloat64, tyFloat64)),
          (g, args) =>
            bind(need(args, 0, `subFloat${suf}`), (a0) =>
              bind(need(args, 1, `subFloat${suf}`), (a1) =>
                bind(dAnyFloat(g, a0), (x) =>
                  bind(dAnyFloat(g, a1), (y) => right(tFloat(wFold(x - y), w))))))),
        prim(`hydra.core.lib.math.mulFloat${suf}`, scheme(tyFnCurried(tyFloat64, tyFloat64, tyFloat64)),
          (g, args) =>
            bind(need(args, 0, `mulFloat${suf}`), (a0) =>
              bind(need(args, 1, `mulFloat${suf}`), (a1) =>
                bind(dAnyFloat(g, a0), (x) =>
                  bind(dAnyFloat(g, a1), (y) => right(tFloat(wFold(x * y), w))))))),
        prim(`hydra.core.lib.math.negateFloat${suf}`, scheme(tyFn(tyFloat64, tyFloat64)),
          (g, args) =>
            bind(need(args, 0, `negateFloat${suf}`), (a0) =>
              bind(dAnyFloat(g, a0), (x) => right(tFloat(wFold(-x), w))))),
      ];
    }),
    prim("hydra.core.lib.math.atan2", scheme(tyFnCurried(tyFloat64, tyFloat64, tyFloat64)),
      (g, args) =>
        bind(need(args, 0, "atan2"), (a0) =>
          bind(need(args, 1, "atan2"), (a1) =>
            bind(dAnyFloat(g, a0), (y) =>
              bind(dAnyFloat(g, a1), (x) => {
                // Haskell `atan2` returns NaN when both args are infinite,
                // unlike JS which returns ±π/4 etc.
                if (!Number.isFinite(y) && !Number.isFinite(x)) return right(tFloat(NaN));
                return right(tFloat(Math.atan2(y, x)));
              }))))),
    // Math constants. These are nullary kernel definitions in Hydra
    // source; we register them as zero-arg primitives.
    prim("hydra.core.lib.math.e", scheme(tyFloat64),
      (_g, _args) => right(tFloat(Math.E))),
    prim("hydra.core.lib.math.pi", scheme(tyFloat64),
      (_g, _args) => right(tFloat(Math.PI))),
  ];
};

// === lib.literals ===
//
// These bridge between the kernel's IntegerValue / FloatValue / Literal
// shapes and their string-printed forms. We delegate to the runtime
// helpers in lib/literals.ts.

const literalsPrimitives = (): readonly Primitive[] => [
  u1("hydra.core.lib.literals.printString", tyString, tyString, dString, libLiterals.printString, tString),
  u1("hydra.core.lib.literals.printBoolean", tyBool, tyString, dBool, libLiterals.printBoolean, tString),
  u1("hydra.core.lib.literals.parseBoolean", tyString, tyOptional(tyBool), dString,
    (s) => s === "true" ? { tag: "given" as const, value: true } : s === "false" ? { tag: "given" as const, value: false } : { tag: "none" as const },
    (m) => tOptional(m, tBool)),
  u1("hydra.core.lib.literals.parseString", tyString, tyOptional(tyString), dString,
    (s) => { try { const v = JSON.parse(s); return typeof v === "string" ? { tag: "given" as const, value: v } : { tag: "none" as const }; } catch { return { tag: "none" as const }; } },
    (m) => tOptional(m, tString)),
  u1("hydra.core.lib.literals.readInt", tyString, tyOptional(tyInt32), dString,
    libLiterals.readInt, (m) => tOptional(m, (n) => tInt(n))),
  u1("hydra.core.lib.literals.readUint", tyString, tyOptional(tyInt32), dString,
    libLiterals.readUint, (m) => tOptional(m, (n) => tInt(n))),
  u1("hydra.core.lib.literals.parseBigint", tyString, tyOptional(tyBigint), dString,
    libLiterals.parseBigint, (m) => tOptional(m, tBigint)),
  u1("hydra.core.lib.literals.readFloat", tyString, tyOptional(tyFloat64), dString,
    libLiterals.readFloat, (m) => tOptional(m, (f) => tFloat(f))),
  u1("hydra.core.lib.literals.parseDecimal", tyString, tyOptional(tyDecimal), dString,
    libLiterals.parseDecimal, (m) => tOptional(m, tDecimal)),
  // showInt / showUint / printBigint / showFloat / printDecimal all accept
  // an integer/float value and return its string form. Decode any width.
  prim("hydra.core.lib.literals.showInt", scheme(tyFn(tyInt32, tyString)),
    (g, args) =>
      bind(need(args, 0, "showInt"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
  prim("hydra.core.lib.literals.showUint", scheme(tyFn(tyInt32, tyString)),
    (g, args) =>
      bind(need(args, 0, "showUint"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
  prim("hydra.core.lib.literals.printBigint", scheme(tyFn(tyBigint, tyString)),
    (g, args) =>
      bind(need(args, 0, "printBigint"), (a0) =>
        bind(dBigint(g, a0), (n) => right(tString(n.toString()))))),
  // Width-specialized print primitives: each accepts the specific
  // integer/float width and renders the bare value (no `:tag` suffix —
  // these are the user-facing print functions).
  prim("hydra.core.lib.literals.printInt8", scheme(tyFn(tyInt8, tyString)),
    (g, args) =>
      bind(need(args, 0, "printInt8"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
  prim("hydra.core.lib.literals.printInt16", scheme(tyFn(tyInt16, tyString)),
    (g, args) =>
      bind(need(args, 0, "printInt16"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
  prim("hydra.core.lib.literals.printInt32", scheme(tyFn(tyInt32, tyString)),
    (g, args) =>
      bind(need(args, 0, "printInt32"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
  prim("hydra.core.lib.literals.printInt64", scheme(tyFn(tyInt64, tyString)),
    (g, args) =>
      bind(need(args, 0, "printInt64"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
  prim("hydra.core.lib.literals.printUint8", scheme(tyFn(tyUint8, tyString)),
    (g, args) =>
      bind(need(args, 0, "printUint8"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
  prim("hydra.core.lib.literals.printUint16", scheme(tyFn(tyUint16, tyString)),
    (g, args) =>
      bind(need(args, 0, "printUint16"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
  prim("hydra.core.lib.literals.printUint32", scheme(tyFn(tyUint32, tyString)),
    (g, args) =>
      bind(need(args, 0, "printUint32"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
  prim("hydra.core.lib.literals.printUint64", scheme(tyFn(tyUint64, tyString)),
    (g, args) =>
      bind(need(args, 0, "printUint64"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
  prim("hydra.core.lib.literals.printFloat32", scheme(tyFn(tyFloat32, tyString)),
    (g, args) =>
      bind(need(args, 0, "printFloat32"), (a0) =>
        bind(dAnyFloat(g, a0), (f) => right(tString(libLiterals.printFloat32(f)))))),
  prim("hydra.core.lib.literals.printFloat64", scheme(tyFn(tyFloat64, tyString)),
    (g, args) =>
      bind(need(args, 0, "printFloat64"), (a0) =>
        bind(dAnyFloat(g, a0), (f) => right(tString(libLiterals.printFloat64(f)))))),
  prim("hydra.core.lib.literals.showFloat", scheme(tyFn(tyFloat64, tyString)),
    (g, args) =>
      bind(need(args, 0, "showFloat"), (a0) => {
        // showFloat for a FloatValue: render with the underlying
        // precision (float32 narrows to 7 sig digits).
        const lit = a0 as { tag?: string; value?: { tag?: string; value?: { tag?: string; value?: number } } };
        if (lit.tag === "literal" && lit.value?.tag === "float") {
          const fv = lit.value.value as { tag?: string; value?: number };
          if (typeof fv?.value === "number") {
            return right(tString(fv.tag === "float32" ? libLiterals.printFloat32(fv.value) : libLiterals.printFloat64(fv.value)));
          }
        }
        return bind(dAnyFloat(g, a0), (f) => right(tString(libLiterals.printFloat64(f))));
      })),
  prim("hydra.core.lib.literals.printDecimal", scheme(tyFn(tyDecimal, tyString)),
    (g, args) =>
      bind(need(args, 0, "printDecimal"), (a0) =>
        bind(dDecimal(g, a0), (d) => right(tString(libLiterals.printDecimal(d)))))),
  // Int conversions
  prim("hydra.core.lib.literals.int", scheme(tyFn(tyInt32, tyInt32)),
    (g, args) =>
      bind(need(args, 0, "int"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tInt(n))))),
  prim("hydra.core.lib.literals.uint", scheme(tyFn(tyInt32, tyInt32)),
    (g, args) =>
      bind(need(args, 0, "uint"), (a0) =>
        bind(dAnyInt(g, a0), (n) => right(tInt(n))))),
  prim("hydra.core.lib.literals.float", scheme(tyFn(tyFloat64, tyFloat64)),
    (g, args) =>
      bind(need(args, 0, "float"), (a0) =>
        bind(dAnyFloat(g, a0), (f) => right(tFloat(f))))),
  prim("hydra.core.lib.literals.bigintToInt", scheme(tyFn(tyBigint, tyInt32)),
    (g, args) =>
      bind(need(args, 0, "bigintToInt"), (a0) =>
        bind(dBigint(g, a0), (n) => right(tInt(Number(n)))))),
  prim("hydra.core.lib.literals.bigintToUint", scheme(tyFn(tyBigint, tyInt32)),
    (g, args) =>
      bind(need(args, 0, "bigintToUint"), (a0) =>
        bind(dBigint(g, a0), (n) => right(tInt(Number(n)))))),
  prim("hydra.core.lib.literals.bigintToDecimal", scheme(tyFn(tyBigint, tyDecimal)),
    (g, args) =>
      bind(need(args, 0, "bigintToDecimal"), (a0) =>
        bind(dBigint(g, a0), (n) => right(tDecimal(libLiterals.bigintToDecimal(n)))))),
  prim("hydra.core.lib.literals.decimalToBigint", scheme(tyFn(tyDecimal, tyBigint)),
    (g, args) =>
      bind(need(args, 0, "decimalToBigint"), (a0) =>
        bind(dDecimal(g, a0), (d) => right(tBigint(libLiterals.decimalToBigint(d)))))),
  prim("hydra.core.lib.literals.decimalToFloat", scheme(tyFn(tyDecimal, tyFloat64)),
    (g, args) =>
      bind(need(args, 0, "decimalToFloat"), (a0) =>
        bind(dDecimal(g, a0), (d) => right(tFloat(libLiterals.decimalToFloat(d)))))),
  prim("hydra.core.lib.literals.binaryToBase64", scheme(tyFn(tyBinary, tyString)),
    (g, args) =>
      bind(need(args, 0, "binaryToBase64"), (a0) =>
        bind(dBinary(g, a0) as Either<HydraError, unknown>, (b) =>
          right(tString(libLiterals.binaryToBase64(b as Uint8Array | string)))))),
  prim("hydra.core.lib.literals.base64ToBinary", scheme(tyFn(tyString, tyBinary)),
    (g, args) =>
      bind(need(args, 0, "base64ToBinary"), (a0) =>
        bind(dString(g, a0), (s) => right(tBinary(libLiterals.base64ToBinary(s)))))),
  // binaryToBytes: binary -> [int32] (byte values 0-255). Impl in overlay literals.ts.
  prim("hydra.core.lib.literals.binaryToBytes", scheme(tyFn(tyBinary, tyList(tyInt32))),
    (g, args) =>
      bind(need(args, 0, "binaryToBytes"), (a0) =>
        bind(dBinary(g, a0) as Either<HydraError, unknown>, (b) =>
          right({ tag: "list", value: libLiterals.binaryToBytes(b as Uint8Array | string).map((n) => tInt(n)) } as never)))),
  // === Width-specialized integer / float primitives ===
  //
  // The kernel exposes `intNToBigint` and `bigintToIntN` for each width
  // (int8/int16/int32/int64), plus the analogous uint family, and
  // `showIntN`/`readIntN`/`showFloatN`/`readFloatN` etc. We synthesize
  // them in a loop rather than spelling each one out.
  ...(["int8", "int16", "int32", "int64"] as const).flatMap((w) => [
    prim(`hydra.core.lib.literals.${w}ToBigint`, scheme(tyFn(intTypeOf(w), tyBigint)),
      (g, args) =>
        bind(need(args, 0, `${w}ToBigint`), (a0) =>
          bind(dAnyInt(g, a0), (n) => right(tBigint(BigInt(n)))))),
    prim(`hydra.core.lib.literals.bigintTo${w[0]!.toUpperCase()}${w.slice(1)}`, scheme(tyFn(tyBigint, intTypeOf(w))),
      (g, args) =>
        bind(need(args, 0, `bigintTo${w}`), (a0) =>
          bind(dBigint(g, a0), (n) => {
            // Two's-complement narrowing at bigint precision before converting to
            // Number: Number(n) alone (the prior bug) never narrows, since Number
            // has no fixed width. Computed on the bigint so int8/16/32 (well within
            // Number's safe-integer range) narrow exactly.
            const bits = w === "int8" ? 8 : w === "int16" ? 16 : w === "int32" ? 32 : 64;
            return right(tInt(Number(BigInt.asIntN(bits, n)), w));
          }))),
    prim(`hydra.core.lib.literals.print${w[0]!.toUpperCase()}${w.slice(1)}`, scheme(tyFn(intTypeOf(w), tyString)),
      (g, args) =>
        bind(need(args, 0, `print${w}`), (a0) =>
          bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
    prim(`hydra.core.lib.literals.parse${w[0]!.toUpperCase()}${w.slice(1)}`, scheme(tyFn(tyString, tyOptional(intTypeOf(w)))),
      (g, args) =>
        bind(need(args, 0, `parse${w}`), (a0) =>
          bind(dString(g, a0), (s) => {
            const r = libLiterals.readInt(s);
            if (r.tag === "none") return right(tOptionalNone);
            // Range check.
            const n = r.value;
            const max = w === "int8" ? 127 : w === "int16" ? 32767 : w === "int32" ? 2147483647 : Number.MAX_SAFE_INTEGER;
            const min = w === "int8" ? -128 : w === "int16" ? -32768 : w === "int32" ? -2147483648 : -Number.MAX_SAFE_INTEGER;
            if (n < min || n > max) return right(tOptionalNone);
            return right(tOptional(r, (n) => tInt(n, w)));
          }))),
  ]),
  ...(["uint8", "uint16", "uint32", "uint64"] as const).flatMap((w) => [
    prim(`hydra.core.lib.literals.${w}ToBigint`, scheme(tyFn(intTypeOf(w), tyBigint)),
      (g, args) =>
        bind(need(args, 0, `${w}ToBigint`), (a0) =>
          bind(dAnyInt(g, a0), (n) => right(tBigint(BigInt(n)))))),
    prim(`hydra.core.lib.literals.bigintTo${w[0]!.toUpperCase()}${w.slice(1)}`, scheme(tyFn(tyBigint, intTypeOf(w))),
      (g, args) =>
        bind(need(args, 0, `bigintTo${w}`), (a0) =>
          bind(dBigint(g, a0), (n) => {
            // Narrowing at bigint precision before converting to Number -- see the
            // signed-width comment above for why Number(n) alone never narrows.
            const bits = w === "uint8" ? 8 : w === "uint16" ? 16 : w === "uint32" ? 32 : 64;
            return right({ tag: "literal", value: { tag: "integer", value: { tag: w, value: w === "uint64" ? BigInt.asUintN(bits, n) : Number(BigInt.asUintN(bits, n)) } } } as never);
          }))),
    prim(`hydra.core.lib.literals.print${w[0]!.toUpperCase()}${w.slice(1)}`, scheme(tyFn(intTypeOf(w), tyString)),
      (g, args) =>
        bind(need(args, 0, `print${w}`), (a0) =>
          bind(dAnyInt(g, a0), (n) => right(tString(String(n)))))),
    prim(`hydra.core.lib.literals.parse${w[0]!.toUpperCase()}${w.slice(1)}`, scheme(tyFn(tyString, tyOptional(intTypeOf(w)))),
      (g, args) =>
        bind(need(args, 0, `parse${w}`), (a0) =>
          bind(dString(g, a0), (s) => {
            // uint64's range (up to 2^64-1) exceeds Number's safe-integer precision
            // (2^53-1): parse and range-check at bigint precision, not via the
            // number-based readUint (the prior bug: readUint's parseInt silently
            // rounds a genuinely-in-range uint64 string, and Number.MAX_SAFE_INTEGER
            // is far smaller than uint64's actual max, incorrectly rejecting it).
            if (w === "uint64") {
              const r = libLiterals.parseBigint(s);
              if (r.tag === "none") return right(tOptionalNone);
              const n = r.value;
              if (n < 0n || n > 18446744073709551615n) return right(tOptionalNone);
              return right(tOptional(r, (n: bigint) => ({ tag: "literal", value: { tag: "integer", value: { tag: w, value: Number(n) } } } as never)));
            }
            const r = libLiterals.readUint(s);
            if (r.tag === "none") return right(tOptionalNone);
            const n = r.value;
            const max = w === "uint8" ? 255 : w === "uint16" ? 65535 : 4294967295;
            if (n < 0 || n > max) return right(tOptionalNone);
            return right(tOptional(r, (n) => ({ tag: "literal", value: { tag: "integer", value: { tag: w, value: n } } } as never)));
          }))),
  ]),
  ...(["float32", "float64"] as const).flatMap((w) => [
    prim(`hydra.core.lib.literals.print${w[0]!.toUpperCase()}${w.slice(1)}`, scheme(tyFn(w === "float32" ? tyFloat32 : tyFloat64, tyString)),
      (g, args) =>
        bind(need(args, 0, `print${w}`), (a0) =>
          bind(dAnyFloat(g, a0), (f) =>
            right(tString(w === "float32" ? libLiterals.printFloat32(f) : libLiterals.printFloat64(f)))))),
    prim(`hydra.core.lib.literals.parse${w[0]!.toUpperCase()}${w.slice(1)}`, scheme(tyFn(tyString, tyOptional(tyInt32))),
      (g, args) =>
        bind(need(args, 0, `parse${w}`), (a0) =>
          bind(dString(g, a0), (s) => {
            const r = libLiterals.readFloat(s);
            return right(tOptional(r, (f) => tFloat(f, w)));
          }))),
    prim(`hydra.core.lib.literals.decimalTo${w[0]!.toUpperCase()}${w.slice(1)}`, scheme(tyFn(tyDecimal, w === "float32" ? tyFloat32 : tyFloat64)),
      (g, args) =>
        bind(need(args, 0, `decimalTo${w}`), (a0) =>
          bind(dDecimal(g, a0), (d) =>
            right(tFloat(w === "float32" ? libLiterals.decimalToFloat32(d) : libLiterals.decimalToFloat64(d), w))))),
    prim(`hydra.core.lib.literals.${w}ToDecimal`, scheme(tyFn(w === "float32" ? tyFloat32 : tyFloat64, tyDecimal)),
      (g, args) =>
        bind(need(args, 0, `${w}ToDecimal`), (a0) =>
          bind(dAnyFloat(g, a0), (f) =>
            right(tDecimal(w === "float32" ? libLiterals.float32ToDecimal(f) : libLiterals.float64ToDecimal(f)))))),
  ]),
  prim("hydra.core.lib.literals.float32ToFloat64", scheme(tyFn(tyFloat32, tyFloat64)),
    (g, args) =>
      bind(need(args, 0, "float32ToFloat64"), (a0) =>
        bind(dAnyFloat(g, a0), (f) => right(tFloat(f, "float64"))))),
  prim("hydra.core.lib.literals.float64ToFloat32", scheme(tyFn(tyFloat64, tyFloat32)),
    (g, args) =>
      bind(need(args, 0, "float64ToFloat32"), (a0) =>
        bind(dAnyFloat(g, a0), (f) => right(tFloat(Math.fround(f), "float32"))))),
];

// === lib.equality ===

const equalityPrimitives = (): readonly Primitive[] => {
  const a = tyVar("a");
  const bin = (qname: string, cls: string, f: (c: number) => boolean): Primitive =>
    prim(qname, schemeC(tyFn(a, tyFn(a, tyBool)), ["a"], [["a", [cls]]]),
      (g, args) =>
        bind(need(args, 0, qname), (a0) =>
          bind(need(args, 1, qname), (a1) =>
            bind(compareByKey(g, a0, a1), (c) => right(tBool(f(c)))))));
  return [
    bin("hydra.core.lib.equality.equal", "equality", (c) => c === 0),
    bin("hydra.core.lib.ordering.lt", "ordering", (c) => c < 0),
    bin("hydra.core.lib.ordering.lte", "ordering", (c) => c <= 0),
    bin("hydra.core.lib.ordering.gt", "ordering", (c) => c > 0),
    bin("hydra.core.lib.ordering.gte", "ordering", (c) => c >= 0),
    prim("hydra.core.lib.ordering.compare", schemeC(tyFn(a, tyFn(a, { tag: "variable", value: { value: "hydra.core.util.Comparison" } } as never as Type)), ["a"], [["a", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "compare"), (a0) =>
          bind(need(args, 1, "compare"), (a1) =>
            bind(compareByKey(g, a0, a1), (c) => {
              // The kernel-level Comparison value is the **Term** encoding:
              // `inject(hydra.core.util.Comparison){<arm>=unit}`. Show.core.term
              // renders this via cases on Term_inject.
              const arm = c < 0 ? "lessThan" : c > 0 ? "greaterThan" : "equalTo";
              return right(tInject("hydra.core.util.Comparison", arm, { tag: "unit" } as never));
            })))),
    prim("hydra.core.lib.functions.absurd", scheme(tyFn(tyVoid, a), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "absurd"), (a0) => right(libFunctions.absurd(a0)))),
    prim("hydra.core.lib.functions.identity", scheme(tyFn(a, a), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "identity"), (a0) => right(libFunctions.identity(a0)))),
    prim("hydra.core.lib.ordering.min", schemeC(tyFn(a, tyFn(a, a)), ["a"], [["a", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "min"), (a0) =>
          bind(need(args, 1, "min"), (a1) =>
            bind(compareByKey(g, a0, a1), (c) => right(c <= 0 ? a0 : a1))))),
    prim("hydra.core.lib.ordering.max", schemeC(tyFn(a, tyFn(a, a)), ["a"], [["a", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "max"), (a0) =>
          bind(need(args, 1, "max"), (a1) =>
            bind(compareByKey(g, a0, a1), (c) => right(c >= 0 ? a0 : a1))))),
  ];
};

// === lib.regex ===

const regexPrimitives = (): readonly Primitive[] => [
  u2("hydra.core.lib.regex.matches", tyString, tyString, tyBool,
    dString, dString, libRegex.matches, tBool),
  prim("hydra.core.lib.regex.find", scheme(tyFnCurried(tyString, tyString, tyOptional(tyString))),
    (g, args) =>
      bind(need(args, 0, "find"), (a0) =>
        bind(need(args, 1, "find"), (a1) =>
          bind(dString(g, a0), (p) =>
            bind(dString(g, a1), (s) => {
              const r = libRegex.find(p, s);
              return right(r === undefined ? tOptionalNone : tOptionalGiven(tString(r)));
            }))))),
  prim("hydra.core.lib.regex.findAll", scheme(tyFnCurried(tyString, tyString, tyList(tyString))),
    (g, args) =>
      bind(need(args, 0, "findAll"), (a0) =>
        bind(need(args, 1, "findAll"), (a1) =>
          bind(dString(g, a0), (p) =>
            bind(dString(g, a1), (s) => {
              const els = libRegex.findAll(p, s).map((x) => tString(x));
              return right({ tag: "list", value: els } as never);
            }))))),
  prim("hydra.core.lib.regex.replace", scheme(tyFnCurried(tyString, tyString, tyString, tyString)),
    (g, args) =>
      bind(need(args, 0, "replace"), (a0) =>
        bind(need(args, 1, "replace"), (a1) =>
          bind(need(args, 2, "replace"), (a2) =>
            bind(dString(g, a0), (p) =>
              bind(dString(g, a1), (r) =>
                bind(dString(g, a2), (s) => right(tString(libRegex.replace(p, r, s)))))))))),
  prim("hydra.core.lib.regex.replaceAll", scheme(tyFnCurried(tyString, tyString, tyString, tyString)),
    (g, args) =>
      bind(need(args, 0, "replaceAll"), (a0) =>
        bind(need(args, 1, "replaceAll"), (a1) =>
          bind(need(args, 2, "replaceAll"), (a2) =>
            bind(dString(g, a0), (p) =>
              bind(dString(g, a1), (r) =>
                bind(dString(g, a2), (s) => right(tString(libRegex.replaceAll(p, r, s)))))))))),
  prim("hydra.core.lib.regex.split", scheme(tyFnCurried(tyString, tyString, tyList(tyString))),
    (g, args) =>
      bind(need(args, 0, "split"), (a0) =>
        bind(need(args, 1, "split"), (a1) =>
          bind(dString(g, a0), (p) =>
            bind(dString(g, a1), (s) => {
              const parts = libRegex.split(p, s).map((x) => tString(x));
              return right({ tag: "list", value: parts } as never);
            }))))),
];

// === lib.strings ===

const stringsPrimitives = (): readonly Primitive[] => [
  prim("hydra.core.lib.strings.length", scheme(tyFn(tyString, tyInt32)),
    (g, args) =>
      bind(need(args, 0, "length"), (a0) =>
        bind(dString(g, a0), (s) => right(tInt(libStrings.length(s)))))),
  prim("hydra.core.lib.strings.toUpper", scheme(tyFn(tyString, tyString)),
    (g, args) =>
      bind(need(args, 0, "toUpper"), (a0) =>
        bind(dString(g, a0), (s) => right(tString(libStrings.toUpper(s)))))),
  prim("hydra.core.lib.strings.toLower", scheme(tyFn(tyString, tyString)),
    (g, args) =>
      bind(need(args, 0, "toLower"), (a0) =>
        bind(dString(g, a0), (s) => right(tString(libStrings.toLower(s)))))),
  prim("hydra.core.lib.strings.concat", scheme(tyFn(tyList(tyString), tyString)),
    (g, args) =>
      bind(need(args, 0, "cat"), (a0) => {
        const lst = a0 as { tag: string; value?: readonly Term[] };
        if (lst.tag !== "list") return left({ tag: "other", value: "cat: expected list" } as never);
        const parts: string[] = [];
        for (const t of (lst.value || [])) {
          const r = dString(g, t);
          if (r.tag === "left") return r as Either<HydraError, Term>;
          parts.push(r.value);
        }
        return right(tString(parts.join("")));
      })),
  u2("hydra.core.lib.strings.concat2", tyString, tyString, tyString,
    dString, dString, libStrings.concat2, tString),
  prim("hydra.core.lib.strings.charAt", scheme(tyFnCurried(tyInt32, tyString, tyOptional(tyInt32))),
    (g, args) =>
      bind(need(args, 0, "charAt"), (a0) =>
        bind(need(args, 1, "charAt"), (a1) =>
          bind(dAnyInt(g, a0), (i) =>
            bind(dString(g, a1), (s) => {
              const result = libStrings.charAt(i, s);
              return right(result.tag === "none" ? tOptionalNone : tOptionalGiven(tInt(result.value)));
            }))))),
  prim("hydra.core.lib.strings.split", scheme(tyFnCurried(tyString, tyString, tyList(tyString))),
    (g, args) =>
      bind(need(args, 0, "split"), (a0) =>
        bind(need(args, 1, "split"), (a1) =>
          bind(dString(g, a0), (sep) =>
            bind(dString(g, a1), (s) =>
              right({ tag: "list", value: s.split(sep).map((p) => tString(p)) } as never)))))),
  prim("hydra.core.lib.strings.splitOn", scheme(tyFnCurried(tyString, tyString, tyList(tyString))),
    (g, args) =>
      bind(need(args, 0, "splitOn"), (a0) =>
        bind(need(args, 1, "splitOn"), (a1) =>
          bind(dString(g, a0), (sep) =>
            bind(dString(g, a1), (s) =>
              right({ tag: "list", value: libStrings.splitOn(sep, s).map((p) => tString(p)) } as never)))))),
  prim("hydra.core.lib.strings.isEmpty", scheme(tyFn(tyString, tyBool)),
    (g, args) =>
      bind(need(args, 0, "isEmpty"), (a0) =>
        bind(dString(g, a0), (s) => right(tBool(s.length === 0))))),
  prim("hydra.core.lib.strings.toList", scheme(tyFn(tyString, tyList(tyInt32))),
    (g, args) =>
      bind(need(args, 0, "toList"), (a0) =>
        bind(dString(g, a0), (s) => {
          const out: Term[] = [];
          for (const ch of s) out.push(tInt(ch.codePointAt(0)!));
          return right({ tag: "list", value: out } as never);
        }))),
  prim("hydra.core.lib.strings.fromList", scheme(tyFn(tyList(tyInt32), tyString)),
    (g, args) =>
      bind(need(args, 0, "fromList"), (a0) => {
        const lst = a0 as { tag: string; value?: readonly Term[] };
        if (lst.tag !== "list") return left({ tag: "other", value: "fromList: expected list" } as never);
        let s = "";
        for (const t of (lst.value || [])) {
          const r = dAnyInt(g, t);
          if (r.tag === "left") return r as Either<HydraError, Term>;
          s += String.fromCodePoint(r.value);
        }
        return right(tString(s));
      })),
  prim("hydra.core.lib.strings.join", scheme(tyFnCurried(tyString, tyList(tyString), tyString)),
    (g, args) =>
      bind(need(args, 0, "intercalate"), (a0) =>
        bind(need(args, 1, "intercalate"), (a1) =>
          bind(dString(g, a0), (sep) => {
            const lst = a1 as { tag: string; value?: readonly Term[] };
            if (lst.tag !== "list") return left({ tag: "other", value: "intercalate: expected list" } as never);
            const parts: string[] = [];
            for (const t of (lst.value || [])) {
              const r = dString(g, t);
              if (r.tag === "left") return r as Either<HydraError, Term>;
              parts.push(r.value);
            }
            return right(tString(parts.join(sep)));
          })))),
];

// === lib.lists (selected) ===
//
// Lists primitives take Term-encoded lists ({tag:"list",value:[Term]}) and
// either run a HOF over them (which would require evaluating Hydra
// closures — not implemented at this layer) or do shape-preserving
// transformations. We register the latter category; the HOFs (`map`,
// `filter`, `foldl`, …) get reduced at the kernel level via the
// generated `hydra.core.lib.lists.*` term definitions (no primitive needed).

const listsPrimitives = (): readonly Primitive[] => {
  const asList = (t: Term): Either<HydraError, readonly Term[]> => {
    const x = t as { tag: string; value?: readonly Term[] };
    if (x.tag === "list") return right(x.value ?? []);
    return left({ tag: "other", value: "expected a list" } as never);
  };
  const mkList = (els: readonly Term[]): Term => ({ tag: "list", value: els } as never);
  return [
    prim("hydra.core.lib.lists.length", scheme(tyFn(tyList(tyVar("a")), tyInt32), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "length"), (a0) =>
          bind(asList(a0), (xs) => right(tInt(xs.length))))),
    prim("hydra.core.lib.lists.isEmpty", scheme(tyFn(tyList(tyVar("a")), tyBool), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "isEmpty"), (a0) =>
          bind(asList(a0), (xs) => right(tBool(xs.length === 0))))),
    prim("hydra.core.lib.lists.reverse", scheme(tyFn(tyList(tyVar("a")), tyList(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "reverse"), (a0) =>
          bind(asList(a0), (xs) => right(mkList([...xs].reverse()))))),
    prim("hydra.core.lib.lists.concat", scheme(tyFn(tyList(tyList(tyVar("a"))), tyList(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "concat"), (a0) =>
          bind(asList(a0), (xss) => {
            const out: Term[] = [];
            for (const inner of xss) {
              const r = asList(inner);
              if (r.tag === "left") return r as Either<HydraError, Term>;
              out.push(...r.value);
            }
            return right(mkList(out));
          }))),
    prim("hydra.core.lib.lists.cons", scheme(tyFnCurried(tyVar("a"), tyList(tyVar("a")), tyList(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "cons"), (x) =>
          bind(need(args, 1, "cons"), (a1) =>
            bind(asList(a1), (xs) => right(mkList([x, ...xs])))))),
    prim("hydra.core.lib.lists.singleton", scheme(tyFn(tyVar("a"), tyList(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "singleton"), (x) => right(mkList([x])))),
    // HOF: foldl f init xs = reduce-left.
    // Vars in declaration order (body's first appearance: b, then a), NOT
    // alphabetical. Mirrors Haskell `[_y, _x]`. Getting this wrong silently
    // swaps domain/codomain in inferred Function types of callback args.
    prim("hydra.core.lib.lists.foldl", scheme(tyFnCurried(tyFn(tyVar("b"), tyFn(tyVar("a"), tyVar("b"))), tyVar("b"), tyList(tyVar("a")), tyVar("b")), ["b", "a"]),
      (g, args) =>
        bind(need(args, 0, "foldl"), (fn) =>
          bind(need(args, 1, "foldl"), (init) =>
            bind(need(args, 2, "foldl"), (xs) =>
              bind(asList(xs), (lst) => {
                let acc: Term = init;
                for (const x of lst) {
                  const app: Term = { tag: "application", value: { function_: { tag: "application", value: { function_: fn, argument: acc } }, argument: x } } as never;
                  const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                  if (r.tag === "left") return r as Either<HydraError, Term>;
                  acc = r.value;
                }
                return right(acc);
              }))))),
    prim("hydra.core.lib.lists.foldr", scheme(tyFnCurried(tyFn(tyVar("a"), tyFn(tyVar("b"), tyVar("b"))), tyVar("b"), tyList(tyVar("a")), tyVar("b")), ["a", "b"]),
      (g, args) =>
        bind(need(args, 0, "foldr"), (fn) =>
          bind(need(args, 1, "foldr"), (init) =>
            bind(need(args, 2, "foldr"), (xs) =>
              bind(asList(xs), (lst) => {
                let acc: Term = init;
                for (let i = lst.length - 1; i >= 0; i--) {
                  const x = lst[i]!;
                  const app: Term = { tag: "application", value: { function_: { tag: "application", value: { function_: fn, argument: x } }, argument: acc } } as never;
                  const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                  if (r.tag === "left") return r as Either<HydraError, Term>;
                  acc = r.value;
                }
                return right(acc);
              }))))),
    prim("hydra.core.lib.lists.map", scheme(tyFnCurried(tyFn(tyVar("a"), tyVar("b")), tyList(tyVar("a")), tyList(tyVar("b"))), ["a", "b"]),
      (g, args) =>
        bind(need(args, 0, "map"), (fn) =>
          bind(need(args, 1, "map"), (xs) =>
            bind(asList(xs), (lst) => {
              const out: Term[] = [];
              for (const x of lst) {
                const app: Term = { tag: "application", value: { function_: fn, argument: x } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                out.push(r.value);
              }
              return right(mkList(out));
            })))),
    prim("hydra.core.lib.lists.filter", scheme(tyFnCurried(tyFn(tyVar("a"), tyBool), tyList(tyVar("a")), tyList(tyVar("a"))), ["a"]),
      (g, args) =>
        bind(need(args, 0, "filter"), (fn) =>
          bind(need(args, 1, "filter"), (xs) =>
            bind(asList(xs), (lst) => {
              const out: Term[] = [];
              for (const x of lst) {
                const app: Term = { tag: "application", value: { function_: fn, argument: x } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                const v = r.value as { tag: string; value?: { tag?: string; value?: boolean } };
                // Extract boolean: either {tag:"literal", value:{tag:"boolean", value:b}} or direct.
                const b = v.tag === "literal" && v.value?.tag === "boolean" ? v.value.value : false;
                if (b) out.push(x);
              }
              return right(mkList(out));
            })))),
    prim("hydra.core.lib.lists.apply", scheme(tyFnCurried(tyList(tyFn(tyVar("a"), tyVar("b"))), tyList(tyVar("a")), tyList(tyVar("b"))), ["a", "b"]),
      (g, args) =>
        bind(need(args, 0, "apply"), (fns) =>
          bind(need(args, 1, "apply"), (xs) =>
            bind(asList(fns), (fnList) =>
              bind(asList(xs), (xsList) => {
                const out: Term[] = [];
                for (const fn of fnList) {
                  for (const x of xsList) {
                    const app: Term = { tag: "application", value: { function_: fn, argument: x } } as never;
                    const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                    if (r.tag === "left") return r as Either<HydraError, Term>;
                    out.push(r.value);
                  }
                }
                return right(mkList(out));
              }))))),
    // bind xs f = concatMap f xs
    prim("hydra.core.lib.lists.bind", scheme(tyFnCurried(tyList(tyVar("a")), tyFn(tyVar("a"), tyList(tyVar("b"))), tyList(tyVar("b"))), ["a", "b"]),
      (g, args) =>
        bind(need(args, 0, "bind"), (xs) =>
          bind(need(args, 1, "bind"), (fn) =>
            bind(asList(xs), (lst) => {
              const out: Term[] = [];
              for (const x of lst) {
                const app: Term = { tag: "application", value: { function_: fn, argument: x } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                const sublist = asList(r.value);
                if (sublist.tag === "left") return sublist as Either<HydraError, Term>;
                out.push(...sublist.value);
              }
              return right(mkList(out));
            })))),
    prim("hydra.core.lib.lists.zipWith", scheme(tyFnCurried(tyFn(tyVar("a"), tyFn(tyVar("b"), tyVar("c"))), tyList(tyVar("a")), tyList(tyVar("b")), tyList(tyVar("c"))), ["a", "b", "c"]),
      (g, args) =>
        bind(need(args, 0, "zipWith"), (fn) =>
          bind(need(args, 1, "zipWith"), (xs) =>
            bind(need(args, 2, "zipWith"), (ys) =>
              bind(asList(xs), (xL) =>
                bind(asList(ys), (yL) => {
                  const n = Math.min(xL.length, yL.length);
                  const out: Term[] = [];
                  for (let i = 0; i < n; i++) {
                    const app: Term = { tag: "application", value: { function_: { tag: "application", value: { function_: fn, argument: xL[i]! } }, argument: yL[i]! } } as never;
                    const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                    if (r.tag === "left") return r as Either<HydraError, Term>;
                    out.push(r.value);
                  }
                  return right(mkList(out));
                })))))),
    prim("hydra.core.lib.lists.find", scheme(tyFnCurried(tyFn(tyVar("a"), tyBool), tyList(tyVar("a")), tyOptional(tyVar("a"))), ["a"]),
      (g, args) =>
        bind(need(args, 0, "find"), (fn) =>
          bind(need(args, 1, "find"), (xs) =>
            bind(asList(xs), (lst) => {
              for (const x of lst) {
                const app: Term = { tag: "application", value: { function_: fn, argument: x } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                const v = r.value as { tag: string; value?: { tag?: string; value?: boolean } };
                const b = v.tag === "literal" && v.value?.tag === "boolean" ? v.value.value : false;
                if (b) return right(tOptionalGiven(x));
              }
              return right(tOptionalNone);
            })))),
    prim("hydra.core.lib.lists.dropWhile", scheme(tyFnCurried(tyFn(tyVar("a"), tyBool), tyList(tyVar("a")), tyList(tyVar("a"))), ["a"]),
      (g, args) =>
        bind(need(args, 0, "dropWhile"), (fn) =>
          bind(need(args, 1, "dropWhile"), (xs) =>
            bind(asList(xs), (lst) => {
              let i = 0;
              while (i < lst.length) {
                const app: Term = { tag: "application", value: { function_: fn, argument: lst[i]! } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                const v = r.value as { tag: string; value?: { tag?: string; value?: boolean } };
                const b = v.tag === "literal" && v.value?.tag === "boolean" ? v.value.value : false;
                if (!b) break;
                i++;
              }
              return right(mkList(lst.slice(i)));
            })))),
    // Simple non-HOF list ops that we already have via the runtime.
    prim("hydra.core.lib.lists.member", schemeC(tyFnCurried(tyVar("a"), tyList(tyVar("a")), tyBool), ["a"], [["a", ["equality"]]]),
      (g, args) =>
        bind(need(args, 0, "elem"), (x) =>
          bind(need(args, 1, "elem"), (xs) =>
            bind(asList(xs), (lst) =>
              bind(orderKey(g, x), (kx) =>
                bind(keysOf(g, lst), (ks) => right(tBool(ks.some((ky) => libOrdering.compareValues(kx, ky) === 0))))))))),
    prim("hydra.core.lib.lists.concat2", scheme(tyFnCurried(tyList(tyVar("a")), tyList(tyVar("a")), tyList(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "concat2"), (xs) =>
          bind(need(args, 1, "concat2"), (ys) =>
            bind(asList(xs), (a) =>
              bind(asList(ys), (b) => right(mkList([...a, ...b]))))))),
    prim("hydra.core.lib.lists.join", scheme(tyFnCurried(tyList(tyVar("a")), tyList(tyList(tyVar("a"))), tyList(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "intercalate"), (sep) =>
          bind(need(args, 1, "intercalate"), (xss) =>
            bind(asList(sep), (s) =>
              bind(asList(xss), (xsL) => {
                const out: Term[] = [];
                for (let i = 0; i < xsL.length; i++) {
                  if (i > 0) out.push(...s);
                  const sub = asList(xsL[i]!);
                  if (sub.tag === "left") return sub as Either<HydraError, Term>;
                  out.push(...sub.value);
                }
                return right(mkList(out));
              }))))),
    prim("hydra.core.lib.lists.intersperse", scheme(tyFnCurried(tyVar("a"), tyList(tyVar("a")), tyList(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "intersperse"), (sep) =>
          bind(need(args, 1, "intersperse"), (xs) =>
            bind(asList(xs), (lst) => {
              if (lst.length === 0) return right(mkList([]));
              const out: Term[] = [lst[0]!];
              for (let i = 1; i < lst.length; i++) { out.push(sep); out.push(lst[i]!); }
              return right(mkList(out));
            })))),
    prim("hydra.core.lib.lists.drop", scheme(tyFnCurried(tyInt32, tyList(tyVar("a")), tyList(tyVar("a"))), ["a"]),
      (g, args) =>
        bind(need(args, 0, "drop"), (a0) =>
          bind(need(args, 1, "drop"), (xs) =>
            bind(dAnyInt(g, a0), (n) =>
              bind(asList(xs), (lst) => right(mkList(n <= 0 ? lst : lst.slice(n)))))))),
    prim("hydra.core.lib.lists.take", scheme(tyFnCurried(tyInt32, tyList(tyVar("a")), tyList(tyVar("a"))), ["a"]),
      (g, args) =>
        bind(need(args, 0, "take"), (a0) =>
          bind(need(args, 1, "take"), (xs) =>
            bind(dAnyInt(g, a0), (n) =>
              bind(asList(xs), (lst) => right(mkList(n <= 0 ? [] : lst.slice(0, n)))))))),
    prim("hydra.core.lib.lists.at", scheme(tyFnCurried(tyInt32, tyList(tyVar("a")), tyOptional(tyVar("a"))), ["a"]),
      (g, args) =>
        bind(need(args, 0, "at"), (a0) =>
          bind(need(args, 1, "at"), (xs) =>
            bind(dAnyInt(g, a0), (i) =>
              bind(asList(xs), (lst) =>
                right(i >= 0 && i < lst.length ? tOptionalGiven(lst[i]!) : tOptionalNone)))))),
    prim("hydra.core.lib.lists.head", scheme(tyFn(tyList(tyVar("a")), tyOptional(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "head"), (xs) =>
          bind(asList(xs), (lst) => right(lst.length === 0 ? tOptionalNone : tOptionalGiven(lst[0]!))))),
    prim("hydra.core.lib.lists.last", scheme(tyFn(tyList(tyVar("a")), tyOptional(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "last"), (xs) =>
          bind(asList(xs), (lst) => right(lst.length === 0 ? tOptionalNone : tOptionalGiven(lst[lst.length - 1]!))))),
    prim("hydra.core.lib.lists.tail", scheme(tyFn(tyList(tyVar("a")), tyOptional(tyList(tyVar("a")))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "tail"), (xs) =>
          bind(asList(xs), (lst) => right(lst.length === 0 ? tOptionalNone : tOptionalGiven(mkList(lst.slice(1))))))),
    prim("hydra.core.lib.lists.init", scheme(tyFn(tyList(tyVar("a")), tyOptional(tyList(tyVar("a")))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "init"), (xs) =>
          bind(asList(xs), (lst) => right(lst.length === 0 ? tOptionalNone : tOptionalGiven(mkList(lst.slice(0, -1))))))),
    prim("hydra.core.lib.lists.uncons", scheme(tyFn(tyList(tyVar("a")), tyOptional(tyPair(tyVar("a"), tyList(tyVar("a"))))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "uncons"), (xs) =>
          bind(asList(xs), (lst) => right(lst.length === 0 ? tOptionalNone : tOptionalGiven({ tag: "pair", value: [lst[0]!, mkList(lst.slice(1))] } as never))))),
    prim("hydra.core.lib.lists.zip", scheme(tyFnCurried(tyList(tyVar("a")), tyList(tyVar("b")), tyList(tyPair(tyVar("a"), tyVar("b")))), ["a", "b"]),
      (_g, args) =>
        bind(need(args, 0, "zip"), (xs) =>
          bind(need(args, 1, "zip"), (ys) =>
            bind(asList(xs), (xL) =>
              bind(asList(ys), (yL) => {
                const n = Math.min(xL.length, yL.length);
                const out: Term[] = [];
                for (let i = 0; i < n; i++) out.push({ tag: "pair", value: [xL[i]!, yL[i]!] } as never);
                return right(mkList(out));
              }))))),
    prim("hydra.core.lib.lists.replicate", scheme(tyFnCurried(tyInt32, tyVar("a"), tyList(tyVar("a"))), ["a"]),
      (g, args) =>
        bind(need(args, 0, "replicate"), (a0) =>
          bind(need(args, 1, "replicate"), (x) =>
            bind(dAnyInt(g, a0), (n) => right(mkList(Array.from({ length: Math.max(n, 0) }, () => x))))))),
    prim("hydra.core.lib.lists.distinct", schemeC(tyFn(tyList(tyVar("a")), tyList(tyVar("a"))), ["a"], [["a", ["equality"]]]),
      (g, args) =>
        bind(need(args, 0, "nub"), (xs) =>
          bind(asList(xs), (lst) =>
            bind(keysOf(g, lst), (ks) => {
              const out: Term[] = [];
              const seen: Term[] = [];
              lst.forEach((x, i) => {
                if (!seen.some((k) => libOrdering.compareValues(k, ks[i]!) === 0)) {
                  seen.push(ks[i]!);
                  out.push(x);
                }
              });
              return right(mkList(out));
            })))),
    prim("hydra.core.lib.lists.group", schemeC(tyFn(tyList(tyVar("a")), tyList(tyList(tyVar("a")))), ["a"], [["a", ["equality"]]]),
      (g, args) =>
        bind(need(args, 0, "group"), (xs) =>
          bind(asList(xs), (lst) => bind(keysOf(g, lst), (ks) => {
            if (lst.length === 0) return right(mkList([]));
            const out: Term[][] = [[lst[0]!]];
            for (let i = 1; i < lst.length; i++) {
              if (libOrdering.compareValues(ks[i], ks[i - 1]) === 0) {
                out[out.length - 1]!.push(lst[i]!);
              } else {
                out.push([lst[i]!]);
              }
            }
            return right(mkList(out.map((grp) => mkList(grp))));
          })))),
    prim("hydra.core.lib.lists.sort", schemeC(tyFn(tyList(tyVar("a")), tyList(tyVar("a"))), ["a"], [["a", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "sort"), (xs) =>
          bind(asList(xs), (lst) =>
            bind(sortByKey(g, lst, (x) => x), (sorted) => right(mkList(sorted)))))),
    prim("hydra.core.lib.lists.sortBy", schemeC(tyFnCurried(tyFn(tyVar("a"), tyVar("b")), tyList(tyVar("a")), tyList(tyVar("a"))), ["a", "b"], [["b", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "sortOn"), (fn) =>
          bind(need(args, 1, "sortOn"), (xs) =>
            bind(asList(xs), (lst) => {
              // Compute keys via the closure first.
              const keyed: Array<[Term, Term]> = [];
              for (const x of lst) {
                const app: Term = { tag: "application", value: { function_: fn, argument: x } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                keyed.push([x, r.value]);
              }
              return bind(sortByKey(g, keyed, (p) => p[1]), (sorted) => right(mkList(sorted.map((p) => p[0]))));
            })))),
    prim("hydra.core.lib.lists.partition", scheme(tyFnCurried(tyFn(tyVar("a"), tyBool), tyList(tyVar("a")), tyPair(tyList(tyVar("a")), tyList(tyVar("a")))), ["a"]),
      (g, args) =>
        bind(need(args, 0, "partition"), (fn) =>
          bind(need(args, 1, "partition"), (xs) =>
            bind(asList(xs), (lst) => {
              const yes: Term[] = [];
              const no: Term[] = [];
              for (const x of lst) {
                const app: Term = { tag: "application", value: { function_: fn, argument: x } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                const v = r.value as { tag: string; value?: { tag?: string; value?: boolean } };
                const b = v.tag === "literal" && v.value?.tag === "boolean" ? v.value.value : false;
                if (b) yes.push(x); else no.push(x);
              }
              return right({ tag: "pair", value: [mkList(yes), mkList(no)] } as never);
            })))),
    prim("hydra.core.lib.lists.span", scheme(tyFnCurried(tyFn(tyVar("a"), tyBool), tyList(tyVar("a")), tyPair(tyList(tyVar("a")), tyList(tyVar("a")))), ["a"]),
      (g, args) =>
        bind(need(args, 0, "span"), (fn) =>
          bind(need(args, 1, "span"), (xs) =>
            bind(asList(xs), (lst) => {
              let i = 0;
              while (i < lst.length) {
                const app: Term = { tag: "application", value: { function_: fn, argument: lst[i]! } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                const v = r.value as { tag: string; value?: { tag?: string; value?: boolean } };
                const b = v.tag === "literal" && v.value?.tag === "boolean" ? v.value.value : false;
                if (!b) break;
                i++;
              }
              return right({ tag: "pair", value: [mkList(lst.slice(0, i)), mkList(lst.slice(i))] } as never);
            })))),
    prim("hydra.core.lib.lists.transpose", scheme(tyFn(tyList(tyList(tyVar("a"))), tyList(tyList(tyVar("a")))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "transpose"), (xss) =>
          bind(asList(xss), (rows) => {
            if (rows.length === 0) return right(mkList([]));
            const rowsArr: Term[][] = [];
            for (const r of rows) {
              const sub = asList(r);
              if (sub.tag === "left") return sub as Either<HydraError, Term>;
              rowsArr.push([...sub.value]);
            }
            const w = Math.max(...rowsArr.map((r) => r.length));
            const out: Term[] = [];
            for (let i = 0; i < w; i++) {
              const col: Term[] = [];
              for (const r of rowsArr) if (i < r.length) col.push(r[i]!);
              out.push(mkList(col));
            }
            return right(mkList(out));
          }))),
  ];
};

// === lib.sets (selected) ===

const setsPrimitives = (): readonly Primitive[] => {
  // Set arguments are normalized so that their elements carry no annotations (#848).
  const asSet = (t: Term): Either<HydraError, ReadonlySet<Term>> => {
    const x = t as { tag: string; value?: ReadonlySet<Term> };
    if (x.tag === "set") return right(libSets.fromList(libSets.toList(x.value ?? new Set()).map(stripKey)));
    return left({ tag: "other", value: "expected a set" } as never);
  };
  const mkSet = (s: ReadonlySet<Term>): Term => ({ tag: "set", value: s } as never);
  return [
    prim("hydra.core.lib.sets.size", schemeC(tyFn(tySet(tyVar("a")), tyInt32), ["a"], [["a", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "size"), (a0) =>
          bind(asSet(a0), (s) => right(tInt(libSets.size(s)))))),
    prim("hydra.core.lib.sets.empty", schemeC(tySet(tyVar("a")), ["a"], [["a", ["ordering"]]]),
      (_g, _args) => right(mkSet(libSets.empty))),
    prim("hydra.core.lib.sets.isEmpty", schemeC(tyFn(tySet(tyVar("a")), tyBool), ["a"], [["a", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "isEmpty"), (a0) =>
          bind(asSet(a0), (s) => right(tBool(libSets.isEmpty(s)))))),
    prim("hydra.core.lib.sets.member", schemeC(tyFnCurried(tyVar("a"), tySet(tyVar("a")), tyBool), ["a"], [["a", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "member"), (e) =>
          bind(need(args, 1, "member"), (s) =>
            bind(asSet(s), (st) => right(tBool(libSets.member(stripKey(e), st))))))),
    prim("hydra.core.lib.sets.singleton", schemeC(tyFn(tyVar("a"), tySet(tyVar("a"))), ["a"], [["a", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "singleton"), (e) =>
          right(mkSet(libSets.singleton(stripKey(e)))))),
    prim("hydra.core.lib.sets.insert", schemeC(tyFnCurried(tyVar("a"), tySet(tyVar("a")), tySet(tyVar("a"))), ["a"], [["a", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "insert"), (e) =>
          bind(need(args, 1, "insert"), (s) =>
            bind(asSet(s), (st) => right(mkSet(libSets.insert(stripKey(e), st))))))),
    prim("hydra.core.lib.sets.delete", schemeC(tyFnCurried(tyVar("a"), tySet(tyVar("a")), tySet(tyVar("a"))), ["a"], [["a", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "delete"), (e) =>
          bind(need(args, 1, "delete"), (s) =>
            bind(asSet(s), (st) => right(mkSet(libSets.delete_(stripKey(e), st))))))),
    prim("hydra.core.lib.sets.fromList", schemeC(tyFn(tyList(tyVar("a")), tySet(tyVar("a"))), ["a"], [["a", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "fromList"), (a0) => {
          const lst = a0 as { tag: string; value?: readonly Term[] };
          if (lst.tag !== "list") return left({ tag: "other", value: "fromList: expected list" } as never);
          return right(mkSet(libSets.fromList((lst.value ?? []).map(stripKey))));
        })),
    prim("hydra.core.lib.sets.toList", schemeC(tyFn(tySet(tyVar("a")), tyList(tyVar("a"))), ["a"], [["a", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "toList"), (s) =>
          bind(asSet(s), (st) =>
            bind(sortByKey(g, libSets.toList(st) as readonly Term[], (x) => x), (sorted) =>
              right({ tag: "list", value: sorted } as never))))),
    prim("hydra.core.lib.sets.union", schemeC(tyFnCurried(tySet(tyVar("a")), tySet(tyVar("a")), tySet(tyVar("a"))), ["a"], [["a", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "union"), (a) =>
          bind(need(args, 1, "union"), (b) =>
            bind(asSet(a), (sa) =>
              bind(asSet(b), (sb) => right(mkSet(libSets.union(sa, sb)))))))),
    prim("hydra.core.lib.sets.intersection", schemeC(tyFnCurried(tySet(tyVar("a")), tySet(tyVar("a")), tySet(tyVar("a"))), ["a"], [["a", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "intersection"), (a) =>
          bind(need(args, 1, "intersection"), (b) =>
            bind(asSet(a), (sa) =>
              bind(asSet(b), (sb) => right(mkSet(libSets.intersection(sa, sb)))))))),
    prim("hydra.core.lib.sets.difference", schemeC(tyFnCurried(tySet(tyVar("a")), tySet(tyVar("a")), tySet(tyVar("a"))), ["a"], [["a", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "difference"), (a) =>
          bind(need(args, 1, "difference"), (b) =>
            bind(asSet(a), (sa) =>
              bind(asSet(b), (sb) => right(mkSet(libSets.difference(sa, sb)))))))),
    prim("hydra.core.lib.sets.unions", schemeC(tyFn(tyList(tySet(tyVar("a"))), tySet(tyVar("a"))), ["a"], [["a", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "unions"), (a0) => {
          const lst = a0 as { tag: string; value?: readonly Term[] };
          if (lst.tag !== "list") return left({ tag: "other", value: "unions: expected list" } as never);
          let acc = libSets.empty as ReadonlySet<Term>;
          for (const t of lst.value ?? []) {
            const r = asSet(t);
            if (r.tag === "left") return r as Either<HydraError, Term>;
            acc = libSets.union(acc, r.value);
          }
          return right(mkSet(acc));
        })),
    // sets.map :: (a -> b) -> Set a -> Set b — ordering on both
    prim("hydra.core.lib.sets.map", schemeC(tyFnCurried(tyFn(tyVar("a"), tyVar("b")), tySet(tyVar("a")), tySet(tyVar("b"))),
        ["a", "b"], [["a", ["ordering"]], ["b", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "sets.map"), (fn) =>
          bind(need(args, 1, "sets.map"), (s) =>
            bind(asSet(s), (st) => {
              const out: Term[] = [];
              for (const e of libSets.toList(st)) {
                const app: Term = { tag: "application", value: { function_: fn, argument: e } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eg: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                out.push(stripKey(r.value));
              }
              return right(mkSet(libSets.fromList(out)));
            })))),
    // sets.filter :: (a -> Bool) -> Set a -> Set a — ordering on a
    prim("hydra.core.lib.sets.filter", schemeC(tyFnCurried(tyFn(tyVar("a"), tyBool), tySet(tyVar("a")), tySet(tyVar("a"))),
        ["a"], [["a", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "sets.filter"), (fn) =>
          bind(need(args, 1, "sets.filter"), (s) =>
            bind(asSet(s), (st) => {
              const out: Term[] = [];
              for (const x of libSets.toList(st)) {
                const app: Term = { tag: "application", value: { function_: fn, argument: x } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eg: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                const v = r.value as { tag: string; value?: { tag?: string; value?: boolean } };
                const b = v.tag === "literal" && v.value?.tag === "boolean" ? v.value.value : false;
                if (b) out.push(x);
              }
              return right(mkSet(libSets.fromList(out)));
            })))),
  ];
};

// === lib.maps ===
//
// Map-typed args come in as Term_map values: { tag: "map", value: <Map> }.
// We forward to the runtime helpers, which already handle the
// canonical-key wrapping.

const mapsPrimitives = (): readonly Primitive[] => {
  // Map arguments are normalized so that their keys carry no annotations (#848).
  const asMap = (t: Term): Either<HydraError, ReadonlyMap<unknown, Term>> => {
    const x = t as { tag: string; value?: ReadonlyMap<unknown, Term> };
    if (x.tag === "map") {
      const entries = libMaps.toList(x.value ?? new Map()).map(([k, v]) => [stripKey(k), v as Term] as const);
      return right(libMaps.fromList(entries) as ReadonlyMap<unknown, Term>);
    }
    return left({ tag: "other", value: "expected a map" } as never);
  };
  // The entries of a map, in the order of their keys' order keys.
  const sortedEntries = (g: Graph, mp: ReadonlyMap<unknown, Term>): Either<HydraError, Array<readonly [any, any]>> =>
    sortByKey(g, libMaps.toList(mp), (kv) => kv[0] as Term);
  const mkMap = (m: ReadonlyMap<unknown, Term>): Term => ({ tag: "map", value: m } as never);
  return [
    prim("hydra.core.lib.maps.isEmpty", schemeC(tyFn(tyMap(tyVar("k"), tyVar("v")), tyBool), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "isEmpty"), (a0) =>
          bind(asMap(a0), (m) => right(tBool(libMaps.isEmpty(m)))))),
    prim("hydra.core.lib.maps.size", schemeC(tyFn(tyMap(tyVar("k"), tyVar("v")), tyInt32), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "size"), (a0) =>
          bind(asMap(a0), (m) => right(tInt(libMaps.size(m)))))),
    prim("hydra.core.lib.maps.empty", schemeC(tyMap(tyVar("k"), tyVar("v")), ["k", "v"], [["k", ["ordering"]]]),
      (_g, _args) => right(mkMap(new Map()))),
    // Simple non-HOF map ops.
    prim("hydra.core.lib.maps.lookup", schemeC(tyFnCurried(tyVar("k"), tyMap(tyVar("k"), tyVar("v")), tyOptional(tyVar("v"))), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "lookup"), (k) =>
          bind(need(args, 1, "lookup"), (m) =>
            bind(asMap(m), (mp) => {
              const r = libMaps.lookup(stripKey(k), mp);
              return right(r.tag === "given" ? tOptionalGiven(r.value as Term) : tOptionalNone);
            })))),
    prim("hydra.core.lib.maps.member", schemeC(tyFnCurried(tyVar("k"), tyMap(tyVar("k"), tyVar("v")), tyBool), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "member"), (k) =>
          bind(need(args, 1, "member"), (m) =>
            bind(asMap(m), (mp) => right(tBool(libMaps.member(stripKey(k), mp))))))),
    prim("hydra.core.lib.maps.insert", schemeC(tyFnCurried(tyVar("k"), tyVar("v"), tyMap(tyVar("k"), tyVar("v")), tyMap(tyVar("k"), tyVar("v"))), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "insert"), (k) =>
          bind(need(args, 1, "insert"), (v) =>
            bind(need(args, 2, "insert"), (m) =>
              bind(asMap(m), (mp) => right(mkMap(libMaps.insert(stripKey(k), v as Term, mp) as ReadonlyMap<unknown, Term>))))))),
    prim("hydra.core.lib.maps.delete", schemeC(tyFnCurried(tyVar("k"), tyMap(tyVar("k"), tyVar("v")), tyMap(tyVar("k"), tyVar("v"))), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "delete"), (k) =>
          bind(need(args, 1, "delete"), (m) =>
            bind(asMap(m), (mp) => right(mkMap(libMaps.delete_(stripKey(k), mp) as ReadonlyMap<unknown, Term>)))))),
    prim("hydra.core.lib.maps.fromList", schemeC(tyFn(tyList(tyPair(tyVar("k"), tyVar("v"))), tyMap(tyVar("k"), tyVar("v"))), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "fromList"), (a0) => {
          const lst = a0 as { tag: string; value?: readonly Term[] };
          if (lst.tag !== "list") return left({ tag: "other", value: "fromList: expected list" } as never);
          const pairs: readonly (readonly [unknown, Term])[] = (lst.value ?? []).map((t) => {
            const p = t as { tag: string; value?: readonly [unknown, Term] };
            return [stripKey(p.value![0]), p.value![1]] as const;
          });
          return right(mkMap(libMaps.fromList(pairs) as ReadonlyMap<unknown, Term>));
        })),
    prim("hydra.core.lib.maps.toList", schemeC(tyFn(tyMap(tyVar("k"), tyVar("v")), tyList(tyPair(tyVar("k"), tyVar("v")))), ["k", "v"], [["k", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "toList"), (m) =>
          bind(asMap(m), (mp) =>
            bind(sortedEntries(g, mp), (es) =>
              right({ tag: "list", value: es.map((kv) => ({ tag: "pair", value: kv })) } as never))))),
    prim("hydra.core.lib.maps.keys", schemeC(tyFn(tyMap(tyVar("k"), tyVar("v")), tyList(tyVar("k"))), ["k", "v"], [["k", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "keys"), (m) =>
          bind(asMap(m), (mp) =>
            bind(sortedEntries(g, mp), (es) =>
              right({ tag: "list", value: es.map((kv) => kv[0]) } as never))))),
    prim("hydra.core.lib.maps.values", schemeC(tyFn(tyMap(tyVar("k"), tyVar("v")), tyList(tyVar("v"))), ["k", "v"], [["k", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "values"), (m) =>
          bind(asMap(m), (mp) =>
            bind(sortedEntries(g, mp), (es) =>
              right({ tag: "list", value: es.map((kv) => kv[1]) } as never))))),
    prim("hydra.core.lib.maps.singleton", schemeC(tyFnCurried(tyVar("k"), tyVar("v"), tyMap(tyVar("k"), tyVar("v"))), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "singleton"), (k) =>
          bind(need(args, 1, "singleton"), (v) =>
            right(mkMap(libMaps.singleton(stripKey(k), v as Term) as ReadonlyMap<unknown, Term>))))),
    prim("hydra.core.lib.maps.union", schemeC(tyFnCurried(tyMap(tyVar("k"), tyVar("v")), tyMap(tyVar("k"), tyVar("v")), tyMap(tyVar("k"), tyVar("v"))), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "union"), (a) =>
          bind(need(args, 1, "union"), (b) =>
            bind(asMap(a), (ma) =>
              bind(asMap(b), (mb) =>
                right(mkMap(libMaps.union(ma, mb) as ReadonlyMap<unknown, Term>))))))),
    prim("hydra.core.lib.maps.unions", schemeC(tyFn(tyList(tyMap(tyVar("k"), tyVar("v"))), tyMap(tyVar("k"), tyVar("v"))), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "unions"), (a0) => {
          const x = a0 as { tag: string; value?: readonly Term[] };
          if (x.tag !== "list") return left({ tag: "other", value: "expected a list" } as never);
          const ms = x.value ?? [];
          const maps: ReadonlyMap<unknown, Term>[] = [];
          for (const m of ms) {
            const r = asMap(m);
            if (r.tag === "left") return r;
            maps.push(r.value);
          }
          return right(mkMap(libMaps.unions(maps) as ReadonlyMap<unknown, Term>));
        })),
    prim("hydra.core.lib.maps.intersection", schemeC(tyFnCurried(tyMap(tyVar("k"), tyVar("v")), tyMap(tyVar("k"), tyVar("v")), tyMap(tyVar("k"), tyVar("v"))), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "intersection"), (a) =>
          bind(need(args, 1, "intersection"), (b) =>
            bind(asMap(a), (ma) =>
              bind(asMap(b), (mb) =>
                right(mkMap(libMaps.intersection(ma, mb) as ReadonlyMap<unknown, Term>))))))),
    prim("hydra.core.lib.maps.difference", schemeC(tyFnCurried(tyMap(tyVar("k"), tyVar("v")), tyMap(tyVar("k"), tyVar("v")), tyMap(tyVar("k"), tyVar("v"))), ["k", "v"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "difference"), (a) =>
          bind(need(args, 1, "difference"), (b) =>
            bind(asMap(a), (ma) =>
              bind(asMap(b), (mb) =>
                right(mkMap(libMaps.difference(ma, mb) as ReadonlyMap<unknown, Term>))))))),
    // HOF: alter takes a closure (Optional v -> Optional v) and runs it via
    // reduceTerm. The closure's input/output are Term-encoded Hydra
    // Optional values.
    prim("hydra.core.lib.maps.alter", schemeC(tyFnCurried(tyFn(tyOptional(tyVar("v")), tyOptional(tyVar("v"))), tyVar("k"), tyMap(tyVar("k"), tyVar("v")), tyMap(tyVar("k"), tyVar("v"))), ["v", "k"], [["k", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "alter"), (fn) =>
          bind(need(args, 1, "alter"), (k) =>
            bind(need(args, 2, "alter"), (m) =>
              bind(asMap(m), (mp) => {
                const key = stripKey(k);
                const cur = libMaps.lookup(key, mp);
                const curOptional: Term = cur.tag === "given"
                  ? tOptionalGiven(cur.value as Term)
                  : tOptionalNone;
                // Apply the closure: reduceTerm( App(fn, curOptional) ).
                const appTerm: Term = { tag: "application", value: { function_: fn, argument: curOptional } } as never;
                const reduced = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, appTerm);
                if (reduced.tag === "left") return reduced as Either<HydraError, Term>;
                // The result is a Hydra Optional Term. Interpret it.
                const r = reduced.value as { tag: string; value?: { tag?: string; value?: Term } };
                if (r.tag !== "optional") return left({ tag: "other", value: "alter: closure didn't return Optional" } as never);
                const next = r.value;
                if (next?.tag === "given" && next.value !== undefined) {
                  return right(mkMap(libMaps.insert(key, next.value, mp) as ReadonlyMap<unknown, Term>));
                }
                return right(mkMap(libMaps.delete_(key, mp) as ReadonlyMap<unknown, Term>));
              })))))
    ,
    // map :: (v1 -> v2) -> Map k v1 -> Map k v2 — ordering on k
    prim("hydra.core.lib.maps.map", schemeC(tyFnCurried(tyFn(tyVar("v1"), tyVar("v2")), tyMap(tyVar("k"), tyVar("v1")), tyMap(tyVar("k"), tyVar("v2"))),
        ["v1", "v2", "k"], [["k", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "maps.map"), (fn) =>
          bind(need(args, 1, "maps.map"), (m) =>
            bind(asMap(m), (mp) => {
              const out = new Map();
              for (const [k, v] of libMaps.toList(mp)) {
                const app: Term = { tag: "application", value: { function_: fn, argument: v as Term } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, e: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                out.set(k, r.value);
              }
              return right(mkMap(libMaps.fromList([...out.entries()] as readonly (readonly [unknown, Term])[]) as ReadonlyMap<unknown, Term>));
            })))),
    // mapKeys :: (k1 -> k2) -> Map k1 v -> Map k2 v — ordering on both
    prim("hydra.core.lib.maps.mapKeys", schemeC(tyFnCurried(tyFn(tyVar("k1"), tyVar("k2")), tyMap(tyVar("k1"), tyVar("v")), tyMap(tyVar("k2"), tyVar("v"))),
        ["k1", "k2", "v"], [["k1", ["ordering"]], ["k2", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "maps.mapKeys"), (fn) =>
          bind(need(args, 1, "maps.mapKeys"), (m) =>
            bind(asMap(m), (mp) => {
              const out: Array<readonly [unknown, Term]> = [];
              for (const [k, v] of libMaps.toList(mp)) {
                const app: Term = { tag: "application", value: { function_: fn, argument: k as Term } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, e: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                out.push([stripKey(r.value), v as Term] as const);
              }
              return right(mkMap(libMaps.fromList(out) as ReadonlyMap<unknown, Term>));
            })))),
    // filter :: (v -> bool) -> Map k v -> Map k v — ordering on k
    prim("hydra.core.lib.maps.filter", schemeC(tyFnCurried(tyFn(tyVar("v"), tyBool), tyMap(tyVar("k"), tyVar("v")), tyMap(tyVar("k"), tyVar("v"))),
        ["v", "k"], [["k", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "maps.filter"), (fn) =>
          bind(need(args, 1, "maps.filter"), (m) =>
            bind(asMap(m), (mp) => {
              const out: Array<readonly [unknown, Term]> = [];
              for (const [k, v] of libMaps.toList(mp)) {
                const app: Term = { tag: "application", value: { function_: fn, argument: v as Term } } as never;
                const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, e: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
                if (r.tag === "left") return r as Either<HydraError, Term>;
                const lit = r.value as { tag: string; value?: { tag: string; value?: boolean } };
                if (lit.tag === "literal" && lit.value?.tag === "boolean" && lit.value.value) {
                  out.push([k, v as Term] as const);
                }
              }
              return right(mkMap(libMaps.fromList(out) as ReadonlyMap<unknown, Term>));
            })))),
    // findWithDefault :: v -> k -> Map k v -> v — ordering on k
    prim("hydra.core.lib.maps.findWithDefault", schemeC(tyFnCurried(tyVar("v"), tyVar("k"), tyMap(tyVar("k"), tyVar("v")), tyVar("v")),
        ["v", "k"], [["k", ["ordering"]]]),
      (_g, args) =>
        bind(need(args, 0, "findWithDefault"), (d) =>
          bind(need(args, 1, "findWithDefault"), (k) =>
            bind(need(args, 2, "findWithDefault"), (m) =>
              bind(asMap(m), (mp) => {
                const r = libMaps.lookup(stripKey(k), mp);
                return right(r.tag === "given" ? (r.value as Term) : (d as Term));
              })))),
      [0]),
    // elems :: Map k v -> [v]
    prim("hydra.core.lib.maps.elems", schemeC(tyFn(tyMap(tyVar("k"), tyVar("v")), tyList(tyVar("v"))), ["k", "v"], [["k", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "elems"), (m) =>
          bind(asMap(m), (mp) =>
            bind(sortedEntries(g, mp), (es) =>
              right({ tag: "list", value: es.map((kv) => kv[1]) } as never))))),
    // bimap :: (k1 -> k2) -> (v1 -> v2) -> Map k1 v1 -> Map k2 v2 — ordering on both keys
    prim("hydra.core.lib.maps.bimap", schemeC(tyFnCurried(tyFn(tyVar("k1"), tyVar("k2")), tyFn(tyVar("v1"), tyVar("v2")), tyMap(tyVar("k1"), tyVar("v1")), tyMap(tyVar("k2"), tyVar("v2"))),
        ["k1", "k2", "v1", "v2"], [["k1", ["ordering"]], ["k2", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "bimap"), (fk) =>
          bind(need(args, 1, "bimap"), (fv) =>
            bind(need(args, 2, "bimap"), (m) =>
              bind(asMap(m), (mp) => {
                const out: Array<readonly [unknown, Term]> = [];
                for (const [k, v] of libMaps.toList(mp)) {
                  const appK: Term = { tag: "application", value: { function_: fk, argument: k as Term } } as never;
                  const appV: Term = { tag: "application", value: { function_: fv, argument: v as Term } } as never;
                  const rk = (reduceTerm as never as (cx: InferenceContext, g: Graph, e: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, appK);
                  if (rk.tag === "left") return rk as Either<HydraError, Term>;
                  const rv = (reduceTerm as never as (cx: InferenceContext, g: Graph, e: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, appV);
                  if (rv.tag === "left") return rv as Either<HydraError, Term>;
                  out.push([stripKey(rk.value), rv.value] as const);
                }
                return right(mkMap(libMaps.fromList(out) as ReadonlyMap<unknown, Term>));
              }))))),
    // filterWithKey :: (k -> v -> bool) -> Map k v -> Map k v — ordering on k
    prim("hydra.core.lib.maps.filterWithKey", schemeC(tyFnCurried(tyFnCurried(tyVar("k"), tyVar("v"), tyBool), tyMap(tyVar("k"), tyVar("v")), tyMap(tyVar("k"), tyVar("v"))),
        ["k", "v"], [["k", ["ordering"]]]),
      (g, args) =>
        bind(need(args, 0, "filterWithKey"), (fn) =>
          bind(need(args, 1, "filterWithKey"), (m) =>
            bind(asMap(m), (mp) => {
              const out: Array<readonly [unknown, Term]> = [];
              for (const [k, v] of libMaps.toList(mp)) {
                const app1: Term = { tag: "application", value: { function_: fn, argument: k as Term } } as never;
                const r1 = (reduceTerm as never as (cx: InferenceContext, g: Graph, e: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app1);
                if (r1.tag === "left") return r1 as Either<HydraError, Term>;
                const app2: Term = { tag: "application", value: { function_: r1.value, argument: v as Term } } as never;
                const r2 = (reduceTerm as never as (cx: InferenceContext, g: Graph, e: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app2);
                if (r2.tag === "left") return r2 as Either<HydraError, Term>;
                const lit = r2.value as { tag: string; value?: { tag: string; value?: boolean } };
                if (lit.tag === "literal" && lit.value?.tag === "boolean" && lit.value.value) {
                  out.push([k, v as Term] as const);
                }
              }
              return right(mkMap(libMaps.fromList(out) as ReadonlyMap<unknown, Term>));
            })))),
  ];
};

// Suppress unused-import warnings for the lib modules we import but
// reference only through forwarded calls in registration helpers.
void libLists; void libSets; void dInt64; void dFloat32; void tyUnit;

// === lib.effects / lib.files / lib.system ===
//
// These effect-bearing primitives are registered for name resolution and type
// inference only. Their term-level interpreter always fails loudly (effect
// primitives are evaluated via the native/host path, not Hydra's pure reducer).
// Mirrors Python's `unsupported_effect_primitive` and the Haskell
// `unsupportedEffectPrimitive` helpers. For #504.

// effect<t> is represented as { tag: "effect", value: t } in the TypeScript
// discriminated-union encoding (matches the JSON wire format).
const tyEffect = (t: Type): Type => ({ tag: "effect", value: t } as never);

// Nominal type references: types whose name is the FQN of a generated record.
// These resolve in the schema graph (kernel JSON); they don't need inline
// definitions in this file.
const tyNominal = (fqn: string): Type => tyVar(fqn);

const effectFail = (name: string): Impl =>
  (_g, _args) =>
    left({ tag: "other", value: `effect primitive cannot be reduced by the pure reducer: ${name}` } as never);

const effectPrim = (qname: string, ts: TypeScheme): Primitive =>
  prim(qname, ts, effectFail(qname), undefined, false);

const effectsPrimitives = (): readonly Primitive[] => {
  const x = tyVar("x");
  const y = tyVar("y");
  const z = tyVar("z");
  return [
    // apply : forall x y. effect<(x -> y)> -> effect<x> -> effect<y>
    effectPrim("hydra.core.lib.effects.apply",
      scheme(tyFnCurried(tyEffect(tyFn(x, y)), tyEffect(x), tyEffect(y)), ["x", "y"])),
    // bind : forall x y. effect<x> -> (x -> effect<y>) -> effect<y>
    effectPrim("hydra.core.lib.effects.bind",
      scheme(tyFnCurried(tyEffect(x), tyFn(x, tyEffect(y)), tyEffect(y)), ["x", "y"])),
    // compose : forall x y z. (x -> effect<y>) -> (y -> effect<z>) -> x -> effect<z>
    effectPrim("hydra.core.lib.effects.compose",
      scheme(tyFnCurried(tyFn(x, tyEffect(y)), tyFn(y, tyEffect(z)), x, tyEffect(z)), ["x", "y", "z"])),
    // foldl : forall x y. (x -> y -> effect<x>) -> x -> list<y> -> effect<x>
    effectPrim("hydra.core.lib.effects.foldList",
      scheme(tyFnCurried(tyFnCurried(x, y, tyEffect(x)), x, tyList(y), tyEffect(x)), ["x", "y"])),
    // map : forall x y. (x -> y) -> effect<x> -> effect<y>
    effectPrim("hydra.core.lib.effects.map",
      scheme(tyFnCurried(tyFn(x, y), tyEffect(x), tyEffect(y)), ["x", "y"])),
    // mapList : forall x y. (x -> effect<y>) -> list<x> -> effect<list<y>>
    effectPrim("hydra.core.lib.effects.mapList",
      scheme(tyFnCurried(tyFn(x, tyEffect(y)), tyList(x), tyEffect(tyList(y))), ["x", "y"])),
    // mapOptional : forall x y. (x -> effect<y>) -> optional<x> -> effect<optional<y>>
    effectPrim("hydra.core.lib.effects.mapOptional",
      scheme(tyFnCurried(tyFn(x, tyEffect(y)), tyOptional(x), tyEffect(tyOptional(y))), ["x", "y"])),
    // effects.mapSet is NOT registered here: not a declared kernel primitive right now (see
    // Hydra.Sources.Kernel.Lib.Effects's definitions list, #775) because its signature trips a
    // pre-existing Java-generator gap. Re-add once the generator is fixed.
    // pure : forall x. x -> effect<x>
    effectPrim("hydra.core.lib.effects.pure",
      scheme(tyFn(x, tyEffect(x)), ["x"])),
  ];
};

const filesPrimitives = (): readonly Primitive[] => {
  const fileError = tyNominal("hydra.core.error.file.FileError");
  const filePath = tyNominal("hydra.core.file.FilePath");
  const fileStatus = tyNominal("hydra.core.file.FileStatus");
  const effEitherErr = (t: Type): Type => tyEffect(tyEither(fileError, t));
  return [
    // appendFile : FilePath -> binary -> effect<either<FileError, unit>>
    effectPrim("hydra.core.lib.files.appendFile",
      scheme(tyFnCurried(filePath, tyBinary, effEitherErr(tyUnit)))),
    // copy : boolean -> FilePath -> FilePath -> effect<either<FileError, unit>>
    effectPrim("hydra.core.lib.files.copy",
      scheme(tyFnCurried(tyBool, filePath, filePath, effEitherErr(tyUnit)))),
    // createDirectory : boolean -> FilePath -> effect<either<FileError, unit>>
    effectPrim("hydra.core.lib.files.createDirectory",
      scheme(tyFnCurried(tyBool, filePath, effEitherErr(tyUnit)))),
    // createSymlink : FilePath -> FilePath -> effect<either<FileError, unit>>
    effectPrim("hydra.core.lib.files.createSymlink",
      scheme(tyFnCurried(filePath, filePath, effEitherErr(tyUnit)))),
    // exists : FilePath -> effect<either<FileError, boolean>>
    effectPrim("hydra.core.lib.files.exists",
      scheme(tyFn(filePath, effEitherErr(tyBool)))),
    // listDirectory : FilePath -> effect<either<FileError, list<FilePath>>>
    effectPrim("hydra.core.lib.files.listDirectory",
      scheme(tyFn(filePath, effEitherErr(tyList(filePath))))),
    // readFile : FilePath -> effect<either<FileError, binary>>
    effectPrim("hydra.core.lib.files.readFile",
      scheme(tyFn(filePath, effEitherErr(tyBinary)))),
    // readSymlink : FilePath -> effect<either<FileError, FilePath>>
    effectPrim("hydra.core.lib.files.readSymlink",
      scheme(tyFn(filePath, effEitherErr(filePath)))),
    // removeDirectory : boolean -> FilePath -> effect<either<FileError, unit>>
    effectPrim("hydra.core.lib.files.removeDirectory",
      scheme(tyFnCurried(tyBool, filePath, effEitherErr(tyUnit)))),
    // removeFile : FilePath -> effect<either<FileError, unit>>
    effectPrim("hydra.core.lib.files.removeFile",
      scheme(tyFn(filePath, effEitherErr(tyUnit)))),
    // rename : FilePath -> FilePath -> effect<either<FileError, unit>>
    effectPrim("hydra.core.lib.files.rename",
      scheme(tyFnCurried(filePath, filePath, effEitherErr(tyUnit)))),
    // status : boolean -> FilePath -> effect<either<FileError, FileStatus>>
    effectPrim("hydra.core.lib.files.status",
      scheme(tyFnCurried(tyBool, filePath, effEitherErr(fileStatus)))),
    // writeFile : FilePath -> binary -> effect<either<FileError, unit>>
    effectPrim("hydra.core.lib.files.writeFile",
      scheme(tyFnCurried(filePath, tyBinary, effEitherErr(tyUnit)))),
  ];
};

const systemPrimitives = (): readonly Primitive[] => {
  const command = tyNominal("hydra.core.system.Command");
  const environmentVariable = tyNominal("hydra.core.system.EnvironmentVariable");
  const filePath = tyNominal("hydra.core.file.FilePath");
  const processResult = tyNominal("hydra.core.system.ProcessResult");
  const statusCode = tyNominal("hydra.core.system.StatusCode");
  const systemError = tyNominal("hydra.core.error.system.SystemError");
  const timespec = tyNominal("hydra.core.time.Timespec");
  return [
    // execute : Command -> effect<either<SystemError, ProcessResult>>
    effectPrim("hydra.core.lib.system.execute",
      scheme(tyFn(command, tyEffect(tyEither(systemError, processResult))))),
    // exit : StatusCode -> effect<unit>
    effectPrim("hydra.core.lib.system.exit",
      scheme(tyFn(statusCode, tyEffect(tyUnit)))),
    // getEnvironment : effect<map<EnvironmentVariable, string>>
    effectPrim("hydra.core.lib.system.getEnvironment",
      scheme(tyEffect(tyMap(environmentVariable, tyString)))),
    // getEnvironmentVariable : EnvironmentVariable -> effect<optional<string>>
    effectPrim("hydra.core.lib.system.getEnvironmentVariable",
      scheme(tyFn(environmentVariable, tyEffect(tyOptional(tyString))))),
    // getTime : effect<Timespec>
    effectPrim("hydra.core.lib.system.getTime",
      scheme(tyEffect(timespec))),
    // getWorkingDirectory : effect<either<SystemError, FilePath>>
    effectPrim("hydra.core.lib.system.getWorkingDirectory",
      scheme(tyEffect(tyEither(systemError, filePath)))),
    // readStdin : effect<either<SystemError, binary>>
    effectPrim("hydra.core.lib.system.readStdin",
      scheme(tyEffect(tyEither(systemError, tyBinary)))),
    // writeStderr : binary -> effect<either<SystemError, unit>>
    effectPrim("hydra.core.lib.system.writeStderr",
      scheme(tyFn(tyBinary, tyEffect(tyEither(systemError, tyUnit))))),
    // writeStdout : binary -> effect<either<SystemError, unit>>
    effectPrim("hydra.core.lib.system.writeStdout",
      scheme(tyFn(tyBinary, tyEffect(tyEither(systemError, tyUnit))))),
  ];
};

// === lib.optionals ===

const optionalsPrimitives = (): readonly Primitive[] => {
  const asOptional = (t: Term): { tag: "given"; value: Term } | { tag: "none" } | null => {
    const x = t as { tag: string; value?: { tag?: string; value?: Term } };
    if (x.tag === "optional" && x.value) {
      if (x.value.tag === "given") return { tag: "given", value: x.value.value! };
      if (x.value.tag === "none") return { tag: "none" };
    }
    return null;
  };
  return [
    prim("hydra.core.lib.optionals.withDefault", scheme(tyFnCurried(tyVar("a"), tyOptional(tyVar("a")), tyVar("a")), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "fromOptional-default"), (def) =>
          bind(need(args, 1, "fromOptional-m"), (m) => {
            const mv = asOptional(m);
            if (!mv) return left({ tag: "other", value: "expected an optional" } as never);
            return right(mv.tag === "given" ? mv.value : def);
          })),
      [0]),
    prim("hydra.core.lib.optionals.isGiven", scheme(tyFn(tyOptional(tyVar("a")), tyBool), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "isGiven"), (m) => {
          const mv = asOptional(m);
          if (!mv) return left({ tag: "other", value: "expected an optional" } as never);
          return right(tBool(mv.tag === "given"));
        })),
    prim("hydra.core.lib.optionals.isNone", scheme(tyFn(tyOptional(tyVar("a")), tyBool), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "isNone"), (m) => {
          const mv = asOptional(m);
          if (!mv) return left({ tag: "other", value: "expected an optional" } as never);
          return right(tBool(mv.tag === "none"));
        })),
    prim("hydra.core.lib.optionals.map", scheme(tyFnCurried(tyFn(tyVar("a"), tyVar("b")), tyOptional(tyVar("a")), tyOptional(tyVar("b"))), ["a", "b"]),
      (g, args) =>
        bind(need(args, 0, "map-fn"), (fn) =>
          bind(need(args, 1, "map-m"), (m) => {
            const mv = asOptional(m);
            if (!mv) return left({ tag: "other", value: "expected an optional" } as never);
            if (mv.tag === "none") return right(tOptionalNone);
            const app: Term = { tag: "application", value: { function_: fn, argument: mv.value } } as never;
            const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
            if (r.tag === "left") return r as Either<HydraError, Term>;
            return right(tOptionalGiven(r.value));
          }))),
    prim("hydra.core.lib.optionals.bind", scheme(tyFnCurried(tyOptional(tyVar("a")), tyFn(tyVar("a"), tyOptional(tyVar("b"))), tyOptional(tyVar("b"))), ["a", "b"]),
      (g, args) =>
        bind(need(args, 0, "bind-m"), (m) =>
          bind(need(args, 1, "bind-fn"), (fn) => {
            const mv = asOptional(m);
            if (!mv) return left({ tag: "other", value: "expected an optional" } as never);
            if (mv.tag === "none") return right(tOptionalNone);
            const app: Term = { tag: "application", value: { function_: fn, argument: mv.value } } as never;
            return (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
          }))),
    prim("hydra.core.lib.optionals.given", scheme(tyFn(tyVar("a"), tyOptional(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "given"), (x) => right(tOptionalGiven(x)))),
    prim("hydra.core.lib.optionals.givens", scheme(tyFn(tyList(tyOptional(tyVar("a"))), tyList(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "cat"), (xs) => {
          const lst = xs as { tag: string; value?: readonly Term[] };
          if (lst.tag !== "list") return left({ tag: "other", value: "expected a list" } as never);
          const out: Term[] = [];
          for (const m of (lst.value ?? [])) {
            const mv = asOptional(m);
            if (mv?.tag === "given") out.push(mv.value);
          }
          return right({ tag: "list", value: out } as never);
        })),
    prim("hydra.core.lib.optionals.toList", scheme(tyFn(tyOptional(tyVar("a")), tyList(tyVar("a"))), ["a"]),
      (_g, args) =>
        bind(need(args, 0, "toList"), (m) => {
          const mv = asOptional(m);
          if (!mv) return left({ tag: "other", value: "expected an optional" } as never);
          return right({ tag: "list", value: mv.tag === "given" ? [mv.value] : [] } as never);
        })),
    prim("hydra.core.lib.optionals.match", scheme(tyFnCurried(tyOptional(tyVar("a")), tyVar("b"), tyFn(tyVar("a"), tyVar("b")), tyVar("b")), ["a", "b"]),
      (g, args) =>
        bind(need(args, 0, "cases-m"), (m) =>
          bind(need(args, 1, "cases-default"), (def) =>
            bind(need(args, 2, "cases-fn"), (fn) => {
              const mv = asOptional(m);
              if (!mv) return left({ tag: "other", value: "expected an optional" } as never);
              if (mv.tag === "none") return right(def);
              const app: Term = { tag: "application", value: { function_: fn, argument: mv.value } } as never;
              return (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
            }))),
      [1]),
    prim("hydra.core.lib.optionals.mapOptional", scheme(tyFnCurried(tyFn(tyVar("a"), tyOptional(tyVar("b"))), tyList(tyVar("a")), tyList(tyVar("b"))), ["a", "b"]),
      (g, args) =>
        bind(need(args, 0, "mapOptional-fn"), (fn) =>
          bind(need(args, 1, "mapOptional-xs"), (xs) => {
            const lst = xs as { tag: string; value?: readonly Term[] };
            if (lst.tag !== "list") return left({ tag: "other", value: "expected a list" } as never);
            const out: Term[] = [];
            for (const x of (lst.value ?? [])) {
              const app: Term = { tag: "application", value: { function_: fn, argument: x } } as never;
              const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
              if (r.tag === "left") return r as Either<HydraError, Term>;
              const mv = asOptional(r.value);
              if (mv?.tag === "given") out.push(mv.value);
            }
            return right({ tag: "list", value: out } as never);
          }))),
    prim("hydra.core.lib.optionals.compose", scheme(
      tyFnCurried(tyFn(tyVar("a"), tyOptional(tyVar("b"))), tyFn(tyVar("b"), tyOptional(tyVar("c"))), tyVar("a"), tyOptional(tyVar("c"))),
      ["a", "b", "c"]),
      (g, args) =>
        bind(need(args, 0, "compose-f"), (f) =>
          bind(need(args, 1, "compose-g"), (gf) =>
            bind(need(args, 2, "compose-x"), (x) => {
              const app1: Term = { tag: "application", value: { function_: f, argument: x } } as never;
              const reduce = reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>;
              return bind(reduce(getReduceCx(), g, true, app1), (fx) => {
                const mvfx = asOptional(fx);
                if (!mvfx) return left({ tag: "other", value: "compose: f(x) did not return an optional" } as never);
                if (mvfx.tag === "none") return right(tOptionalNone);
                const app2: Term = { tag: "application", value: { function_: gf, argument: mvfx.value } } as never;
                return reduce(getReduceCx(), g, true, app2);
              });
            })))),
    prim("hydra.core.lib.optionals.apply", scheme(tyFnCurried(tyOptional(tyFn(tyVar("a"), tyVar("b"))), tyOptional(tyVar("a")), tyOptional(tyVar("b"))), ["a", "b"]),
      (g, args) =>
        bind(need(args, 0, "apply-mf"), (mf) =>
          bind(need(args, 1, "apply-mx"), (mx) => {
            const mvf = asOptional(mf);
            if (!mvf) return left({ tag: "other", value: "apply: expected an optional function" } as never);
            if (mvf.tag === "none") return right(tOptionalNone);
            const mvx = asOptional(mx);
            if (!mvx) return left({ tag: "other", value: "apply: expected an optional value" } as never);
            if (mvx.tag === "none") return right(tOptionalNone);
            const app: Term = { tag: "application", value: { function_: mvf.value, argument: mvx.value } } as never;
            const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
            if (r.tag === "left") return r as Either<HydraError, Term>;
            return right(tOptionalGiven(r.value));
          }))),
  ];
};

// === lib.text ===

const textPrimitives = (): readonly Primitive[] => [
  prim("hydra.core.lib.text.decodeUtf8", scheme(tyFn(tyBinary, tyEither(tyString, tyString)), []),
    (_g, args) =>
      bind(need(args, 0, "decodeUtf8"), (b) => {
        const bin = b as { tag: string; value?: unknown };
        if (bin.tag !== "literal") return left({ tag: "other", value: "decodeUtf8: expected binary literal" } as never);
        const lit = bin.value as { tag: string; value?: unknown };
        if (lit.tag !== "binary") return left({ tag: "other", value: "decodeUtf8: expected binary literal" } as never);
        const raw = lit.value;
        try {
          // Binary literals carry either a Uint8Array (native path) or a base64 string
          // (the JSON/interpreter convention, mirroring overlay text.ts / hashing.ts). Normalize
          // to bytes before a strict UTF-8 decode so invalid UTF-8 throws → left.
          const bytes = raw instanceof Uint8Array
            ? raw
            : Buffer.from(typeof raw === "string" ? raw : String(raw), "base64");
          const str = new TextDecoder("utf-8", { fatal: true }).decode(bytes);
          return right({ tag: "either", value: { tag: "right", value: tString(str) } } as never);
        } catch {
          return right({ tag: "either", value: { tag: "left", value: tString("UTF-8 decode error") } } as never);
        }
      })),
  prim("hydra.core.lib.text.encodeUtf8", scheme(tyFn(tyString, tyBinary), []),
    (_g, args) =>
      bind(need(args, 0, "encodeUtf8"), (s) => {
        const str = s as { tag: string; value?: { tag?: string; value?: unknown } };
        if (str.tag !== "literal" || str.value?.tag !== "string") return left({ tag: "other", value: "encodeUtf8: expected string literal" } as never);
        const bytes = new TextEncoder().encode(str.value.value as string);
        return right(tBinary(bytes));
      })),
];

// === lib.hashing ===

// SHA-256 over raw bytes. In the interpreter path binary literals carry Uint8Array
// payloads (see dBinary / tBinary), so these operate directly on the extracted bytes.
// The generated-code runtime uses the base64 convention in lib/hashing.ts instead. For #524.
const hashingPrimitives = (): readonly Primitive[] => [
  prim("hydra.core.lib.hashing.sha256", scheme(tyFn(tyBinary, tyBinary), []),
    (g, args) =>
      bind(need(args, 0, "sha256"), (a0) =>
        bind(dBinary(g, a0), (b) =>
          right(tBinary(new Uint8Array(createHash("sha256").update(b).digest())))))),
  prim("hydra.core.lib.hashing.sha256Hex", scheme(tyFn(tyBinary, tyString), []),
    (g, args) =>
      bind(need(args, 0, "sha256Hex"), (a0) =>
        bind(dBinary(g, a0), (b) =>
          right(tString(createHash("sha256").update(b).digest("hex")))))),
];

// === lib.eithers ===

const eithersPrimitives = (): readonly Primitive[] => {
  const asEither = (t: Term): { tag: "left" | "right"; value: Term } | null => {
    const x = t as { tag: string; value?: { tag?: string; value?: Term } };
    if (x.tag === "either" && x.value) {
      if (x.value.tag === "left" || x.value.tag === "right") {
        return { tag: x.value.tag, value: x.value.value! };
      }
    }
    return null;
  };
  const tLeft = (v: Term): Term => ({ tag: "either", value: { tag: "left", value: v } } as never);
  const tRight = (v: Term): Term => ({ tag: "either", value: { tag: "right", value: v } } as never);
  return [
    prim("hydra.core.lib.eithers.either", scheme(tyFnCurried(tyFn(tyVar("a"), tyVar("c")), tyFn(tyVar("b"), tyVar("c")), tyEither(tyVar("a"), tyVar("b")), tyVar("c")), ["a", "b", "c"]),
      (g, args) =>
        bind(need(args, 0, "either-fl"), (fl) =>
          bind(need(args, 1, "either-fr"), (fr) =>
            bind(need(args, 2, "either-e"), (e) => {
              const ev = asEither(e);
              if (!ev) return left({ tag: "other", value: "expected an either" } as never);
              const fn = ev.tag === "left" ? fl : fr;
              const app: Term = { tag: "application", value: { function_: fn, argument: ev.value } } as never;
              return (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
            })))),
    // Vars in declaration order matching body's first appearance:
    // b (fn-in), c (fn-out), a (left-side). Mirrors Haskell `[_x, _y, _z]`.
    // Vars in body-first-appearance order, NOT alphabetical, to avoid swapping
    // domain/codomain in inferred Function types of callback args.
    prim("hydra.core.lib.eithers.map", scheme(tyFnCurried(tyFn(tyVar("b"), tyVar("c")), tyEither(tyVar("a"), tyVar("b")), tyEither(tyVar("a"), tyVar("c"))), ["b", "c", "a"]),
      (g, args) =>
        bind(need(args, 0, "map-fn"), (fn) =>
          bind(need(args, 1, "map-e"), (e) => {
            const ev = asEither(e);
            if (!ev) return left({ tag: "other", value: "expected an either" } as never);
            if (ev.tag === "left") return right(e);
            const app: Term = { tag: "application", value: { function_: fn, argument: ev.value } } as never;
            const r = (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
            if (r.tag === "left") return r as Either<HydraError, Term>;
            return right(tRight(r.value));
          }))),
    prim("hydra.core.lib.eithers.bind", scheme(tyFnCurried(tyEither(tyVar("a"), tyVar("b")), tyFn(tyVar("b"), tyEither(tyVar("a"), tyVar("c"))), tyEither(tyVar("a"), tyVar("c"))), ["a", "b", "c"]),
      (g, args) =>
        bind(need(args, 0, "bind-e"), (e) =>
          bind(need(args, 1, "bind-fn"), (fn) => {
            const ev = asEither(e);
            if (!ev) return left({ tag: "other", value: "expected an either" } as never);
            if (ev.tag === "left") return right(e);
            const app: Term = { tag: "application", value: { function_: fn, argument: ev.value } } as never;
            return (reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>)(getReduceCx(), g, true, app);
          }))),
    prim("hydra.core.lib.eithers.isLeft", scheme(tyFn(tyEither(tyVar("a"), tyVar("b")), tyBool), ["a", "b"]),
      (_g, args) =>
        bind(need(args, 0, "isLeft"), (e) => {
          const ev = asEither(e);
          if (!ev) return left({ tag: "other", value: "expected an either" } as never);
          return right(tBool(ev.tag === "left"));
        })),
    prim("hydra.core.lib.eithers.isRight", scheme(tyFn(tyEither(tyVar("a"), tyVar("b")), tyBool), ["a", "b"]),
      (_g, args) =>
        bind(need(args, 0, "isRight"), (e) => {
          const ev = asEither(e);
          if (!ev) return left({ tag: "other", value: "expected an either" } as never);
          return right(tBool(ev.tag === "right"));
        })),
    prim("hydra.core.lib.eithers.left", scheme(tyFn(tyVar("a"), tyEither(tyVar("a"), tyVar("b"))), ["a", "b"]),
      (_g, args) =>
        bind(need(args, 0, "left"), (x) => right(tEitherLeft(x)))),
    prim("hydra.core.lib.eithers.lefts", scheme(tyFn(tyList(tyEither(tyVar("a"), tyVar("b"))), tyList(tyVar("a"))), ["a", "b"]),
      (_g, args) =>
        bind(need(args, 0, "lefts"), (xs) => {
          const lst = xs as { tag: string; value?: readonly Term[] };
          if (lst.tag !== "list") return left({ tag: "other", value: "expected a list" } as never);
          const out: Term[] = [];
          for (const e of (lst.value ?? [])) {
            const ev = asEither(e);
            if (ev?.tag === "left") out.push(ev.value);
          }
          return right({ tag: "list", value: out } as never);
        })),
    prim("hydra.core.lib.eithers.right", scheme(tyFn(tyVar("b"), tyEither(tyVar("a"), tyVar("b"))), ["a", "b"]),
      (_g, args) =>
        bind(need(args, 0, "right"), (x) => right(tEitherRight(x)))),
    prim("hydra.core.lib.eithers.rights", scheme(tyFn(tyList(tyEither(tyVar("a"), tyVar("b"))), tyList(tyVar("b"))), ["a", "b"]),
      (_g, args) =>
        bind(need(args, 0, "rights"), (xs) => {
          const lst = xs as { tag: string; value?: readonly Term[] };
          if (lst.tag !== "list") return left({ tag: "other", value: "expected a list" } as never);
          const out: Term[] = [];
          for (const e of (lst.value ?? [])) {
            const ev = asEither(e);
            if (ev?.tag === "right") out.push(ev.value);
          }
          return right({ tag: "list", value: out } as never);
        })),
    // bimap, foldList, mapList — used by Java/Python coders. Kernel kernel
    // registers these in Libraries.hs; their type schemes (here transcribed)
    // are what `analyzeFunctionTerm` consults to type top-level uses.
    prim("hydra.core.lib.eithers.bimap", scheme(
      tyFnCurried(tyFn(tyVar("a"), tyVar("c")), tyFn(tyVar("b"), tyVar("d")),
        tyEither(tyVar("a"), tyVar("b")), tyEither(tyVar("c"), tyVar("d"))),
      ["a", "b", "c", "d"]),
      (_g, args) => left({ tag: "other", value: "bimap interpreter not implemented (kernel-only)" } as never)),
    prim("hydra.core.lib.eithers.foldList", scheme(
      tyFnCurried(
        tyFn(tyVar("a"), tyFn(tyVar("b"), tyEither(tyVar("c"), tyVar("a")))),
        tyVar("a"), tyList(tyVar("b")), tyEither(tyVar("c"), tyVar("a"))),
      ["a", "b", "c"]),
      (_g, args) => left({ tag: "other", value: "foldList interpreter not implemented (kernel-only)" } as never)),
    prim("hydra.core.lib.eithers.mapList", scheme(
      tyFnCurried(tyFn(tyVar("a"), tyEither(tyVar("c"), tyVar("b"))),
        tyList(tyVar("a")), tyEither(tyVar("c"), tyList(tyVar("b")))),
      ["a", "b", "c"]),
      (_g, args) => left({ tag: "other", value: "mapList interpreter not implemented (kernel-only)" } as never)),
    prim("hydra.core.lib.eithers.mapOptional", scheme(
      tyFnCurried(tyFn(tyVar("a"), tyEither(tyVar("c"), tyVar("b"))),
        tyOptional(tyVar("a")), tyEither(tyVar("c"), tyOptional(tyVar("b")))),
      ["a", "b", "c"]),
      (_g, args) => left({ tag: "other", value: "mapOptional interpreter not implemented (kernel-only)" } as never)),
    prim("hydra.core.lib.eithers.mapSet", scheme(
      tyFnCurried(tyFn(tyVar("a"), tyEither(tyVar("c"), tyVar("b"))),
        tySet(tyVar("a")), tyEither(tyVar("c"), tySet(tyVar("b")))),
      ["a", "b", "c"]),
      (_g, args) => left({ tag: "other", value: "mapSet interpreter not implemented (kernel-only)" } as never)),
    prim("hydra.core.lib.eithers.partition", scheme(
      tyFn(tyList(tyEither(tyVar("a"), tyVar("b"))),
        tyPair(tyList(tyVar("a")), tyList(tyVar("b")))),
      ["a", "b"]),
      (_g, args) => left({ tag: "other", value: "partition interpreter not implemented (kernel-only)" } as never)),
    // Unused: tLeft helper retained for symmetry.
    ...(function() { void tLeft; return []; })(),
  ];
};

export const standardPrimitives = (): readonly Primitive[] => {
  const native = [
    ...charsPrimitives(),
    ...effectsPrimitives(),
    ...eithersPrimitives(),
    ...equalityPrimitives(),
    ...filesPrimitives(),
    ...hashingPrimitives(),
    ...listsPrimitives(),
    ...literalsPrimitives(),
    ...logicPrimitives(),
    ...mapsPrimitives(),
    ...mathPrimitives(),
    ...optionalsPrimitives(),
    ...pairsPrimitivesList(),
    ...regexPrimitives(),
    ...setsPrimitives(),
    ...stringsPrimitives(),
    ...textPrimitives(),
    ...systemPrimitives(),
  ];
  const nativeNames = new Set(native.map((p) => p.definition.name.value));
  return [...native, ...defaultFallbackPrimitives(nativeNames)];
};

function pairsPrimitivesList(): readonly Primitive[] {
  return [
    prim("hydra.core.lib.pairs.bimap", scheme(
      tyFnCurried(tyFn(tyVar("a"), tyVar("c")), tyFn(tyVar("b"), tyVar("d")),
        tyPair(tyVar("a"), tyVar("b")), tyPair(tyVar("c"), tyVar("d"))),
      ["a", "b", "c", "d"]),
      (g, args) =>
        bind(need(args, 0, "bimap"), (f) =>
          bind(need(args, 1, "bimap"), (gf) =>
            bind(need(args, 2, "bimap"), (p) => {
              const pair = p as { tag: string; value?: readonly [Term, Term] };
              if (pair.tag !== "pair" || !pair.value) return left({ tag: "other", value: "bimap: expected pair" } as never);
              const app1: Term = { tag: "application", value: { function_: f, argument: pair.value[0] } } as never;
              const app2: Term = { tag: "application", value: { function_: gf, argument: pair.value[1] } } as never;
              const reduce = reduceTerm as never as (cx: InferenceContext, g: Graph, eager: boolean, t: Term) => Either<HydraError, Term>;
              return bind(reduce(getReduceCx(), g, true, app1), (first) =>
                bind(reduce(getReduceCx(), g, true, app2), (second) =>
                  right({ tag: "pair", value: [first, second] } as never)));
            })))),
    prim("hydra.core.lib.pairs.first", scheme(tyFn(tyPair(tyVar("a"), tyVar("b")), tyVar("a")), ["a", "b"]),
      (_g, args) =>
        bind(need(args, 0, "first"), (a0) => {
          const p = a0 as { tag: string; value?: readonly [Term, Term] };
          if (p.tag !== "pair" || !p.value) return left({ tag: "other", value: "first: expected pair" } as never);
          return right(p.value[0]);
        })),
    prim("hydra.core.lib.pairs.pair", scheme(tyFnCurried(tyVar("a"), tyVar("b"), tyPair(tyVar("a"), tyVar("b"))), ["a", "b"]),
      (_g, args) =>
        bind(need(args, 0, "pair"), (x) =>
          bind(need(args, 1, "pair"), (y) =>
            right({ tag: "pair", value: [x, y] } as never)))),
    prim("hydra.core.lib.pairs.second", scheme(tyFn(tyPair(tyVar("a"), tyVar("b")), tyVar("b")), ["a", "b"]),
      (_g, args) =>
        bind(need(args, 0, "second"), (a0) => {
          const p = a0 as { tag: string; value?: readonly [Term, Term] };
          if (p.tag !== "pair" || !p.value) return left({ tag: "other", value: "second: expected pair" } as never);
          return right(p.value[1]);
        })),
    prim("hydra.core.lib.pairs.swap", scheme(tyFn(tyPair(tyVar("a"), tyVar("b")), tyPair(tyVar("b"), tyVar("a"))), ["a", "b"]),
      (_g, args) =>
        bind(need(args, 0, "swap"), (a0) => {
          const p = a0 as { tag: string; value?: readonly [Term, Term] };
          if (p.tag !== "pair" || !p.value) return left({ tag: "other", value: "swap: expected pair" } as never);
          return right({ tag: "pair", value: [p.value[1], p.value[0]] } as never);
        })),
  ];
}
