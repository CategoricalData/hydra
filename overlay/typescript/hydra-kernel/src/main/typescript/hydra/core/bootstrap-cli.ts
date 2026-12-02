// TypeScript bootstrapping entry point: loads Hydra modules from JSON
// and generates code for a target language. This is the TS analog of
// hydra.bootstrap in Python (heads/python/src/main/python/hydra/bootstrap.py)
// and the Haskell bootstrap-from-json executable.
//
// Usage:
//   tsx hydra/core/bootstrap-cli.ts --target <lang> --json-dir <dist/json> [OPTIONS]
//
// Options:
//   --output <dir>      Output base directory (default: /tmp/hydra-bootstrapping-demo)
//   --include-coders    Also load coder packages (hydra-typescript, hydra-python, ...)
//   --include-tests     Also load and generate kernel test modules
//   --kernel-only       Only generate kernel modules
//
// As a head, this file lives under src/main/typescript/hydra/ so it
// gets copied alongside the runtime by copy-kernel-runtime.sh and ships
// inside dist/typescript/hydra-kernel/. The script imports kernel
// modules via `./` relative paths so it resolves cleanly both in the
// repo source tree and inside the dist tree.

import { readFileSync, readdirSync, writeFileSync, mkdirSync, existsSync, statSync } from "node:fs";
import { dirname, join, resolve } from "node:path";

import * as jsonDecode from "./json/decode.js";
import * as kernelBootstrap from "./bootstrap.js";
import * as decodePackaging from "./decode/packaging.js";
import * as lexical from "./lexical.js";
import * as maps from "./overlay/typescript/lib/maps.js";
import * as literalsLib from "./overlay/typescript/lib/literals.js";
import * as codegen from "./codegen.js";
import * as libraries from "./overlay/typescript/lib/libraries.js";

// Imported via dynamic import below since these come from sibling
// packages that only exist when the corresponding hydra-<lang>/ tree
// has been assembled into dist/typescript/.
//
//   typescript -> hydra-typescript/.../typeScript/coder.ts
//   python     -> hydra-python/.../python/coder.ts
//   etc.

type Module = unknown;

// Parse argv into a simple options bag.
const parseArgs = (argv: string[]): {
  target: string;
  jsonDir: string;
  output: string;
  includeCoders: boolean;
  includeTests: boolean;
  kernelOnly: boolean;
} => {
  let target = "";
  let jsonDir = "";
  let output = "/tmp/hydra-bootstrapping-demo";
  let includeCoders = false;
  let includeTests = false;
  let kernelOnly = false;
  for (let i = 0; i < argv.length; i++) {
    const a = argv[i]!;
    switch (a) {
      case "--target":         target = argv[++i]!; break;
      case "--json-dir":       jsonDir = argv[++i]!; break;
      case "--output":         output = argv[++i]!; break;
      case "--include-coders": includeCoders = true; break;
      case "--include-tests":  includeTests = true; break;
      case "--kernel-only":    kernelOnly = true; break;
      default:                  // ignore unknown
    }
  }
  if (!target) { console.error("error: --target is required"); process.exit(1); }
  if (!jsonDir) { console.error("error: --json-dir is required"); process.exit(1); }
  return { target, jsonDir, output, includeCoders, includeTests, kernelOnly };
};

// Resolve dist-json-root from the kernel JSON dir. The CLI takes
// --json-dir <root>/hydra-kernel/src/main/json; the root is two levels
// up from "hydra-kernel". Used to locate sibling packages' JSON trees.
const distJsonRootFromKernelDir = (kernelDir: string): string | null => {
  // Match …/hydra-kernel/src/main/json
  const m = kernelDir.match(/^(.*)\/hydra-kernel\/src\/main\/json\/?$/);
  return m ? m[1]! : null;
};

// Packages whose main JSON tree we always co-load when target=haskell or
// when a target-specific coder package needs cross-package type resolution
// (e.g. hydra-typescript depends on hydra-haskell.syntax for ts-syntax
// reuse). Mirrors the dependency order in `heads/haskell/src/exec/
// bootstrap-from-json/Main.hs` Step 1: baseline packages first
// (hydra-kernel always loaded; hydra-haskell as baseline coder package).
const BASELINE_EXTRA_PACKAGES: readonly string[] = ["hydra-haskell"];

// Read every .json under <root> and return its (relative-namespace, parsed-JSON) pairs.
// #727: a JSON number is a scale-preserving decimal ("1.10" keeps scale 2; big integers stay exact), but
// JSON.parse turns every number into a lossy JS double, and Node 18 has no reviver source-text access. So before
// parsing, rewrite each number literal outside a string into a sentinel-tagged string holding its exact text;
// toHydraJson turns those back into Decimals.
const JSON_NUMBER_SENTINEL = "\u0001hydra-json-number\u0001";

const parseJsonPreservingNumbers = (raw: string): unknown => {
  let out = "";
  let i = 0;
  while (i < raw.length) {
    const c = raw[i]!;
    if (c === '"') {
      // Copy a whole string literal, honouring backslash escapes.
      let j = i + 1;
      while (j < raw.length && raw[j] !== '"') j += raw[j] === "\\" ? 2 : 1;
      out += raw.slice(i, j + 1);
      i = j + 1;
    } else if (c === "-" || (c >= "0" && c <= "9")) {
      let j = i + 1;
      while (j < raw.length && /[0-9eE+.\-]/.test(raw[j]!)) j++;
      out += JSON.stringify(JSON_NUMBER_SENTINEL + raw.slice(i, j));
      i = j;
    } else {
      out += c;
      i++;
    }
  }
  return JSON.parse(out);
};

const readJsonTree = (root: string): Array<{ path: string; json: unknown }> => {
  const out: Array<{ path: string; json: unknown }> = [];
  const walk = (dir: string): void => {
    for (const entry of readdirSync(dir)) {
      const full = join(dir, entry);
      const st = statSync(full);
      if (st.isDirectory()) { walk(full); continue; }
      if (!entry.endsWith(".json")) continue;
      if (entry === "manifest.json") continue;
      try {
        const raw = readFileSync(full, "utf-8");
        out.push({ path: full, json: parseJsonPreservingNumbers(raw) });
      } catch (e) {
        console.error(`  warning: failed to parse ${full}: ${(e as Error).message}`);
      }
    }
  };
  walk(root);
  return out;
};

// Coder dispatch: map --target lang to (coder, language, codegen flags) loaded
// from `dist/typescript/hydra-<lang>/src/main/typescript/hydra/<lang>/{coder,language}.js`.
// importPath is resolved from `dist/typescript/hydra-kernel/src/main/typescript/hydra/core/bootstrap-cli.ts`
// (hydra/core/ since #729), so going up 6 levels lands at `dist/typescript/`, then dispatching into each
// sibling package.
// Flags mirror the Haskell bootstrap-from-json switch (Main.hs): doInfer/doExpand/doHoistCase/doHoistPoly.
// `lispDialect` and `lispFileExt` are set for the four Lisp dialects, which
// share a single hydra-lisp coder package (moduleToLisp takes a dialect arg).
const CODER_DISPATCH: Record<string, {
  coderPath: string; coderExport: string;
  languagePath: string; languageExport: string;
  doInfer: boolean; doExpand: boolean; doHoistCase: boolean; doHoistPoly: boolean;
  lispDialect?: string; lispFileExt?: string;
}> = {
  typescript: {
    coderPath:    "../../../../../../hydra-typescript/src/main/typescript/hydra/typescript/coder.js",
    coderExport:  "moduleToTypeScript",
    languagePath: "../../../../../../hydra-typescript/src/main/typescript/hydra/typescript/language.js",
    languageExport: "typeScriptLanguage",
    doInfer: false, doExpand: true, doHoistCase: true, doHoistPoly: false,
  },
  python:     {
    coderPath:    "../../../../../../hydra-python/src/main/typescript/hydra/python/coder.js",
    coderExport:  "moduleToPython",
    languagePath: "../../../../../../hydra-python/src/main/typescript/hydra/python/language.js",
    languageExport: "pythonLanguage",
    doInfer: false, doExpand: true, doHoistCase: true, doHoistPoly: false,
  },
  java:       {
    coderPath:    "../../../../../../hydra-java/src/main/typescript/hydra/java/coder.js",
    coderExport:  "moduleToJava",
    languagePath: "../../../../../../hydra-java/src/main/typescript/hydra/java/language.js",
    languageExport: "javaLanguage",
    doInfer: false, doExpand: true, doHoistCase: false, doHoistPoly: true,
  },
  haskell:    {
    coderPath:    "../../../../../../hydra-haskell/src/main/typescript/hydra/haskell/coder.js",
    coderExport:  "moduleToHaskell",
    languagePath: "../../../../../../hydra-haskell/src/main/typescript/hydra/haskell/language.js",
    languageExport: "haskellLanguage",
    doInfer: false, doExpand: false, doHoistCase: false, doHoistPoly: false,
  },
  scala:      {
    coderPath:    "../../../../../../hydra-scala/src/main/typescript/hydra/scala/coder.js",
    coderExport:  "moduleToScala",
    languagePath: "../../../../../../hydra-scala/src/main/typescript/hydra/scala/language.js",
    languageExport: "scalaLanguage",
    // doInfer=false because the kernel JSON already carries TypeSchemes;
    // running full inference in TS-host (where it does in the Haskell
    // host) trips V8's stack ceiling on deeply-polymorphic modules and
    // takes hours. The other targets that use the JSON path also skip it.
    doInfer: false, doExpand: true, doHoistCase: false, doHoistPoly: false,
  },
  // The four Lisp dialects share a single coder (moduleToLisp) and language
  // (lispLanguage). The dialect arg selects per-target syntax (constructor
  // prefix, lambda keyword, etc.); fileExt selects the output extension.
  // Mirrors heads/haskell/.../ExtGeneration.hs writeClojure/writeScheme/etc.
  clojure: {
    coderPath:    "../../../../../../hydra-lisp/src/main/typescript/hydra/lisp/coder.js",
    coderExport:  "moduleToLisp",
    languagePath: "../../../../../../hydra-lisp/src/main/typescript/hydra/lisp/language.js",
    languageExport: "lispLanguage",
    // doInfer: false because the kernel JSON already carries per-binding
    // TypeSchemes; running full inference is redundant in TS-host and trips
    // the V8 stack ceiling (the same issue as TS->Java). Haskell host uses
    // doInfer=True because its bootstrap path doesn't always carry schemes,
    // but the JSON path always does. Verified empirically: TS->Clojure with
    // doInfer=true ran 10+ hours and emitted only 7 .clj files; with
    // doInfer=false it completes in minutes (see #126 plan).
    doInfer: false, doExpand: false, doHoistCase: false, doHoistPoly: false,
    lispDialect: "clojure", lispFileExt: "clj",
  },
  scheme: {
    coderPath:    "../../../../../../hydra-lisp/src/main/typescript/hydra/lisp/coder.js",
    coderExport:  "moduleToLisp",
    languagePath: "../../../../../../hydra-lisp/src/main/typescript/hydra/lisp/language.js",
    languageExport: "lispLanguage",
    // doInfer: false because the kernel JSON already carries per-binding
    // TypeSchemes; running full inference is redundant in TS-host and trips
    // the V8 stack ceiling (the same issue as TS->Java). Haskell host uses
    // doInfer=True because its bootstrap path doesn't always carry schemes,
    // but the JSON path always does. Verified empirically: TS->Clojure with
    // doInfer=true ran 10+ hours and emitted only 7 .clj files; with
    // doInfer=false it completes in minutes (see #126 plan).
    doInfer: false, doExpand: false, doHoistCase: false, doHoistPoly: false,
    lispDialect: "scheme", lispFileExt: "scm",
  },
  "common-lisp": {
    coderPath:    "../../../../../../hydra-lisp/src/main/typescript/hydra/lisp/coder.js",
    coderExport:  "moduleToLisp",
    languagePath: "../../../../../../hydra-lisp/src/main/typescript/hydra/lisp/language.js",
    languageExport: "lispLanguage",
    // doInfer: false because the kernel JSON already carries per-binding
    // TypeSchemes; running full inference is redundant in TS-host and trips
    // the V8 stack ceiling (the same issue as TS->Java). Haskell host uses
    // doInfer=True because its bootstrap path doesn't always carry schemes,
    // but the JSON path always does. Verified empirically: TS->Clojure with
    // doInfer=true ran 10+ hours and emitted only 7 .clj files; with
    // doInfer=false it completes in minutes (see #126 plan).
    doInfer: false, doExpand: false, doHoistCase: false, doHoistPoly: false,
    lispDialect: "commonLisp", lispFileExt: "lisp",
  },
  "emacs-lisp": {
    coderPath:    "../../../../../../hydra-lisp/src/main/typescript/hydra/lisp/coder.js",
    coderExport:  "moduleToLisp",
    languagePath: "../../../../../../hydra-lisp/src/main/typescript/hydra/lisp/language.js",
    languageExport: "lispLanguage",
    // doInfer: false because the kernel JSON already carries per-binding
    // TypeSchemes; running full inference is redundant in TS-host and trips
    // the V8 stack ceiling (the same issue as TS->Java). Haskell host uses
    // doInfer=True because its bootstrap path doesn't always carry schemes,
    // but the JSON path always does. Verified empirically: TS->Clojure with
    // doInfer=true ran 10+ hours and emitted only 7 .clj files; with
    // doInfer=false it completes in minutes (see #126 plan).
    doInfer: false, doExpand: false, doHoistCase: false, doHoistPoly: false,
    lispDialect: "emacsLisp", lispFileExt: "el",
  },
};

const main = async (): Promise<void> => {
  const opts = parseArgs(process.argv.slice(2));
  const dispatch = CODER_DISPATCH[opts.target];
  if (!dispatch) {
    console.error(`error: unsupported --target ${opts.target}. Available: ${Object.keys(CODER_DISPATCH).join(", ")}`);
    process.exit(1);
  }

  console.log("==========================================");
  console.log("TypeScript bootstrap-from-json");
  console.log("==========================================");
  console.log(`  Target:       ${opts.target}`);
  console.log(`  JSON dir:     ${opts.jsonDir}`);
  console.log(`  Output base:  ${opts.output}`);
  console.log(`  Include tests:${opts.includeTests}`);
  console.log("");

  const t0 = Date.now();

  // Step 1: load the target-language coder + language record.
  let coderMod: Record<string, unknown>;
  let langMod: Record<string, unknown>;
  try {
    coderMod = await import(dispatch.coderPath);
    langMod = await import(dispatch.languagePath);
  } catch (e) {
    console.error(`error: failed to load coder/language for target=${opts.target}: ${(e as Error).message}`);
    console.error(`       (target=${opts.target} requires the corresponding hydra-${opts.target} package to be assembled into dist/typescript/)`);
    process.exit(1);
  }
  const rawModuleTo = coderMod[dispatch.coderExport] as (...args: unknown[]) => { tag: "left"; value: unknown } | { tag: "right"; value: unknown };
  const language = langMod[dispatch.languageExport];
  if (typeof rawModuleTo !== "function") {
    console.error(`error: ${dispatch.coderExport} not found in ${dispatch.coderPath}`);
    process.exit(1);
  }
  if (!language) {
    console.error(`error: ${dispatch.languageExport} not found in ${dispatch.languagePath}`);
    process.exit(1);
  }

  // #633/#762: every moduleTo<Lang> coder (and moduleToLisp) takes overlaySubs as
  // its first argument — the on-disk overlay-existence set driving emission-time
  // hydra.lib.<sub> redirects (#630). Compute it here, before building the
  // moduleTo wrapper below, so both the Lisp-dialect and plain branches can
  // thread it through. Mirrors libSubsForTarget in
  // heads/java/src/main/java/hydra/Bootstrap.java (#569) and the per-target
  // overlaySubs construction in heads/java/.../GenerationTargets.java (#633).
  //
  // #568/#569/#588: the redirectable subs are derived from the TARGET's own overlay lib
  // directory (which hydra.lib.<sub> impls it actually ships), not a hand-maintained
  // allowlist — a by-name list silently drops future subs (this is how TS's list ended
  // up missing "hashing": #524 registered it in every host driver except this one).
  const distJsonRoot = distJsonRootFromKernelDir(opts.jsonDir);
  const LIB_SUBS_FALLBACK = ["chars","effects","eithers","equality","files","functions","hashing","lists","literals","logic","maps","math","optionals","ordering","pairs","regex","sets","strings","system","text"];
  const langSegByTarget: Record<string, string> = {
    "common-lisp": "common_lisp",
    "emacs-lisp":  "emacs_lisp",
  };
  const nonSubEntryNames = new Set(["libraries", "Libraries", "numerics", "__init__", "PrimitiveType"]);
  const libSubsForTarget = (target: string): string[] => {
    if (target === "haskell" || target === "go") return [];
    const langSeg = langSegByTarget[target] ?? target;
    if (!distJsonRoot) return LIB_SUBS_FALLBACK;
    const repoRoot = resolve(distJsonRoot, "..", "..");
    // #729: kernel overlays live under hydra/core/overlay/<seg>/; Scheme's is the exception at hydra/overlay/scheme/.
    const overlaySeg = target === "scheme" ? ["hydra", "overlay"] : ["hydra", "core", "overlay"];
    const libDir = join(repoRoot, "overlay", target, "hydra-kernel", "src", "main", target, ...overlaySeg, langSeg, "lib");
    if (!existsSync(libDir)) return LIB_SUBS_FALLBACK;
    const entries = readdirSync(libDir);
    const subs = entries
      .map((e) => (statSync(join(libDir, e)).isDirectory() ? e : e.replace(/\.[^.]+$/, "")))
      .filter((name) => !nonSubEntryNames.has(name));
    return subs.length > 0 ? subs : LIB_SUBS_FALLBACK;
  };
  const targetLibSubs = libSubsForTarget(opts.target);
  const overlaySubs = new Set(targetLibSubs);

  // For Lisp dialects, wrap the raw coder so that:
  //   1. The dialect tag and overlaySubs are prepended to the args
  //      (moduleToLisp(dialect, overlaySubs, mod, ...))
  //   2. The returned LispProgram is post-processed via programToExpr → parenthesize →
  //      printExpr to a single string, then keyed under the module's per-dialect file
  //      path. Mirrors heads/haskell/.../ExtGeneration.hs moduleToLispDialect.
  let moduleTo: ((m: unknown, defs: unknown[], cx: unknown, g: unknown) => { tag: "left"; value: unknown } | { tag: "right"; value: Map<string, string> });
  if (dispatch.lispDialect) {
    const dialectArg = { tag: dispatch.lispDialect } as const;
    const fileExt = dispatch.lispFileExt!;
    // clojure uses Camel case for namespace components; the other three use lower-snake
    // (matches heads/haskell/.../ExtGeneration.hs moduleToLispDialect).
    const caseConvention = dispatch.lispDialect === "clojure"
      ? { tag: "camel" }
      : { tag: "lowerSnake" };
    const lispSerde = await import("../../../../../../hydra-lisp/src/main/typescript/hydra/lisp/serde.js") as { programToExpr: (p: unknown) => unknown };
    const serialization = await import("./serialization.js") as { parenthesize: (e: unknown) => unknown; printExpr: (e: unknown) => string };
    const namesMod = await import("./names.js") as { moduleNameToFilePath: (cc: unknown, ext: unknown, ns: unknown) => string };
    moduleTo = (mod, defs, cx, g) => {
      const result = rawModuleTo(dialectArg, overlaySubs, mod, defs, cx, g);
      if (result.tag === "left") return result;
      const program = result.value;
      const exprStr = serialization.printExpr(serialization.parenthesize(lispSerde.programToExpr(program)));
      const modName = (mod as { name?: { value?: string } } | null)?.name;
      const filePath = namesMod.moduleNameToFilePath(caseConvention, { value: fileExt }, modName);
      const out = new Map<string, string>();
      out.set(filePath, exprStr);
      return { tag: "right" as const, value: out };
    };
  } else {
    moduleTo = (mod, defs, cx, g) => rawModuleTo(overlaySubs, mod, defs, cx, g) as ReturnType<typeof moduleTo>;
  }

  // Step 2: collect JSON files. The kernel JSON layout is per-namespace:
  // hydra/core.json, hydra/lib/maps.json, etc. — under src/main/json/.
  // Test modules live in a parallel src/test/json/ tree.
  // Caller passes --json-dir pointing at the main tree; we also look for
  // a sibling test tree when --include-tests is set.
  // Load kernel JSON (always) plus any baseline-extra packages whose
  // syntax/language/coder modules are imported by the chosen target's
  // hand-written runtime. For target=haskell the generated DSL wrappers
  // import `Hydra.Haskell.Syntax`, which lives in hydra-haskell's JSON
  // tree, not hydra-kernel's; without loading it, the bootstrap output
  // is missing files that the hand-written `Hydra.Haskell.Dsl.Syntax`
  // imports. Mirrors `bootstrap-from-json/Main.hs` Step 1 — baseline
  // packages always loaded into the universe; emission is filtered to
  // only the packages the target needs (see step 4 below).
  // (distJsonRoot computed above, alongside overlaySubs.)
  const mainJsonFiles: Array<{ path: string; json: unknown; pkg: string }> =
    readJsonTree(opts.jsonDir).map((f) => ({ ...f, pkg: "hydra-kernel" }));
  if (distJsonRoot) {
    for (const pkg of BASELINE_EXTRA_PACKAGES) {
      const pkgDir = join(distJsonRoot, pkg, "src", "main", "json");
      if (existsSync(pkgDir)) {
        const extra = readJsonTree(pkgDir).map((f) => ({ ...f, pkg }));
        mainJsonFiles.push(...extra);
        console.log(`  Loaded ${extra.length} additional JSON files from ${pkg}`);
      }
    }
  }
  let testJsonFiles: Array<{ path: string; json: unknown; pkg: string }> = [];
  if (opts.includeTests) {
    // jsonDir is .../src/main/json; the test tree is .../src/test/json
    const testJsonDir = opts.jsonDir.replace(/src\/main\/json$/, "src/test/json");
    if (testJsonDir !== opts.jsonDir && existsSync(testJsonDir)) {
      testJsonFiles = readJsonTree(testJsonDir).map((f) => ({ ...f, pkg: "hydra-kernel" }));
      console.log(`  Loaded ${mainJsonFiles.length} main + ${testJsonFiles.length} test JSON files`);
    } else {
      console.log(`  Loaded ${mainJsonFiles.length} JSON files (no test tree at ${testJsonDir})`);
    }
    // #546/#547/#575/#588: the kernel test suite references hydra.core.test.build.* ->
    // hydra.build.* (Option A). hydra-build's main modules must be in the universe
    // so those refs type-check, and hydra-build's OWN test modules
    // (hydra.core.test.build.*, which live in the hydra-build package's test tree, not
    // hydra-kernel's) must be loaded too — otherwise cross-host generation fails
    // with "Unknown variable: hydra.build.test.modules.allTests". Mirrors the
    // Python/Scala/Common-Lisp bootstrap fix (#553/#575).
    if (distJsonRoot) {
      const buildMainDir = join(distJsonRoot, "hydra-build", "src", "main", "json");
      if (existsSync(buildMainDir)) {
        const buildMainFiles = readJsonTree(buildMainDir).map((f) => ({ ...f, pkg: "hydra-build" }));
        mainJsonFiles.push(...buildMainFiles);
        console.log(`  Loaded ${buildMainFiles.length} additional JSON files from hydra-build`);
      }
      const buildTestDir = join(distJsonRoot, "hydra-build", "src", "test", "json");
      if (existsSync(buildTestDir)) {
        const buildTestFiles = readJsonTree(buildTestDir).map((f) => ({ ...f, pkg: "hydra-build" }));
        testJsonFiles.push(...buildTestFiles);
        console.log(`  Loaded ${buildTestFiles.length} additional test JSON files from hydra-build`);
      }
    }
  } else {
    console.log(`  Loaded ${mainJsonFiles.length} JSON files`);
  }
  const jsonFiles = [...mainJsonFiles.map((f) => ({ ...f, isTest: false })),
                     ...testJsonFiles.map((f) => ({ ...f, isTest: true }))];

  // Step 3: decode JSON values into Hydra Module records. Each JSON file
  // contains a serialized hydra.core.packaging.Module. We use the bootstrap
  // schema map (typesByName from hydra/core/bootstrap.ts) so the decoder
  // knows about hydra.core.packaging.Module without needing a populated graph.
  // Pipeline:
  //   raw JSON → hydra.core.json.model.Value (tagged-union shape) via toHydraJson
  //   Value → Term via jsonDecode.fromJson(schemaMap, ...)
  //   Term → Module via decode.packaging.module_(graph, term)
  // Same approach as Python's decode_module in hydra/generation.py.
  const toHydraJson = (v: unknown): unknown => {
    if (v === null) return { tag: "null" };
    if (typeof v === "boolean") return { tag: "boolean", value: v };
    if (typeof v === "string") {
      return v.startsWith(JSON_NUMBER_SENTINEL)
        ? { tag: "number", value: literalsLib.decimalFromString(v.slice(JSON_NUMBER_SENTINEL.length)) }
        : { tag: "string", value: v };
    }
    if (Array.isArray(v)) return { tag: "array", value: v.map(toHydraJson) };
    if (typeof v === "object") {
      const m = new Map<string, unknown>();
      for (const [k, val] of Object.entries(v as Record<string, unknown>)) {
        m.set(k, toHydraJson(val));
      }
      return { tag: "object", value: m };
    }
    return { tag: "null" };
  };
  // Build a bootstrap graph that includes the hand-coded standard
  // primitives library. Coders for richer targets (Python, Java, ...)
  // dereference these primitives by name when emitting method bodies;
  // without them, every module that calls `hydra.core.lib.maps.empty` etc.
  // fails with `Unknown variable`. Mirrors Python's bootstrap_graph()
  // which calls standard_library() to populate `primitives`.
  const stdPrims = (libraries as { standardPrimitives: () => ReadonlyArray<{ definition: { name: { value: string } } }> }).standardPrimitives();
  const primMap = (maps as { fromList: (entries: ReadonlyArray<readonly [unknown, unknown]>) => unknown }).fromList(
    stdPrims.map((p) => [p.definition.name, p] as const)
  );
  const bsGraph = { ...(lexical.emptyGraph as object), primitives: primMap };
  const schemaMap = (kernelBootstrap as { typesByName: unknown }).typesByName;
  const modName = { value: "hydra.core.packaging.Module" };
  const modType = { tag: "variable", value: modName };
  const fromJson = (jsonDecode as { fromJson: (s: unknown, c: boolean, n: unknown, t: unknown, v: unknown) => { tag: "left"; value: unknown } | { tag: "right"; value: unknown } }).fromJson;
  const modDecoder = (decodePackaging as { module_: (g: unknown, t: unknown) => { tag: "left"; value: unknown } | { tag: "right"; value: Module } }).module_;
  const modulesByPath: Array<{ path: string; module: Module; isTest: boolean; pkg: string }> = [];

  for (const { path, json, isTest, pkg } of jsonFiles) {
    try {
      const hydraJson = toHydraJson(json);
      // compactMaps = false: decodes the checked-in dist/json module-bootstrapping
      // representation, which must stay byte-stable for the published-host cold-seeder (#624).
      const termResult = fromJson(schemaMap, false, modName, modType, hydraJson);
      if (termResult.tag === "left") {
        console.error(`  warning: JSON-to-Term decode failed for ${path}: ${JSON.stringify(termResult.value).slice(0, 200)}`);
        continue;
      }
      const modResult = modDecoder(bsGraph, termResult.value);
      if (modResult.tag === "left") {
        console.error(`  warning: Term-to-Module decode failed for ${path}: ${JSON.stringify(modResult.value).slice(0, 200)}`);
        continue;
      }
      modulesByPath.push({ path, module: modResult.value, isTest, pkg });
    } catch (e) {
      console.error(`  warning: exception decoding ${path}: ${(e as Error).message}`);
    }
  }
  console.log(`  Decoded ${modulesByPath.length} modules`);

  // Step 4: drive code generation through `codegen.generateSourceFiles`,
  // which applies adapt + eta-expand + hoist before calling the coder.
  // Calling moduleTo directly skips eta-expansion, leaving partial
  // applications like `capitalize = mapFirstLetter toUpper` emitted as
  // `const capitalize = mapFirstLetter(toUpper);` which fails under the
  // TS coder's flat-call ABI.
  const allModules = modulesByPath.map((m) => m.module);
  const cx = lexical.emptyInferenceContext;
  const outMain = join(opts.output, "src/main", opts.target);
  const outTest = join(opts.output, "src/test", opts.target);

  // `generateSourceFiles` calls printDefinitions flat (mod, defs, cx, g); the
  // wrapper here forwards into moduleTo, which closes over overlaySubs
  // (computed above) as moduleTo<Lang>'s leading argument. The result entries
  // are [filePath, content] tuples from `maps.toList`.
  const printDefinitions = (m: unknown, defs: unknown, c: unknown, g: unknown) =>
    moduleTo(m, defs as unknown[], c, g);

  // Targets where a second "lib pass" is needed to emit hydra.lib.* aggregate
  // interface files (e.g. hydra/lib/Maps.java). Mirrors Haskell Main.hs
  // `twoPassLib`. Only Java is safe today: other targets' native lib
  // implementations collide with the generated def-module paths.
  const twoPassLibTargets = new Set(["java"]);

  // Redirect consumer references to hydra.lib.<sub> into the host-native overlay
  // namespace hydra.core.overlay.<lang>.lib.<sub>, where the runtime implementations live
  // (post-#501). The hydra.lib.* modules themselves are the generated def-modules
  // (PrimitiveDefinition data, not callable), so consumer code that calls a primitive
  // must resolve to the overlay impl. Mirrors the Haskell bootstrap-from-json
  // `redirectForSubs` (Main.hs) and bootstrap.py's _LIB_SUBS — the TS host must apply
  // the same redirect when emitting other hosts (e.g. ts -> python). Applied to the
  // main and test (consumer) passes only, never the lib pass (which emits hydra.lib.*).
  // For #507. (targetLibSubs/langSegByTarget computed above, alongside overlaySubs.)
  const redirectLibRefs = (src: string): string => {
    const subs = targetLibSubs;
    if (subs.length === 0) return src;
    const langSeg = langSegByTarget[opts.target] ?? opts.target;
    const oldPfx = "hydra.core.lib.";
    const newPfx = "hydra.core.overlay." + langSeg + ".lib.";
    // Protect string literals "hydra.core.lib.X" (data, not import refs) from rewriting.
    const sentinel = " HYDRALIBNAME ";
    let s = src.split("\"hydra.core.lib.").join("\"" + sentinel);
    for (const sub of subs) {
      // member access, import-terminators, and "from hydra.core.lib import X" (python).
      s = s.split(oldPfx + sub + ".").join(newPfx + sub + ".");
      s = s.split(oldPfx + sub + ";").join(newPfx + sub + ";");
      s = s.split(oldPfx + sub + "\n").join(newPfx + sub + "\n");
      s = s.split(oldPfx + sub + " ").join(newPfx + sub + " ");
      s = s.split("hydra.core.lib import " + sub).join("hydra.core.overlay." + langSeg + ".lib import " + sub);
    }
    return s.split(sentinel).join("hydra.core.lib.");
  };

  const writeOne = (isTest: boolean, mods: unknown[], universe: unknown[], redirect = true): number => {
    if (mods.length === 0) return 0;
    const generateSourceFiles = (codegen as { generateSourceFiles: (...args: unknown[]) => { tag: "left"; value: unknown } | { tag: "right"; value: ReadonlyArray<readonly [string, string]> } }).generateSourceFiles;
    const targetBase = isTest ? outTest : outMain;
    let count = 0;
    const emit = (entries: ReadonlyArray<readonly [string, string]>): void => {
      for (const [relPath, content] of entries) {
        const outPath = join(targetBase, relPath);
        mkdirSync(dirname(outPath), { recursive: true });
        writeFileSync(outPath, redirect ? redirectLibRefs(content) : content);
        count++;
      }
    };
    // #820: generate a group of modules in a single call, so the graph and context are
    // built once from the universe rather than once per module (as every other host does).
    // If a group fails (a codegen error, or a stack overflow in the kernel TS type-checker,
    // which recurses through deeply-nested Hydra terms; see analysis.ts bootstrap patch),
    // bisect it: one bad module costs O(log n) group calls, and the failure stays isolated
    // to that module, which is recorded as a warning while the rest are still emitted.
    const generateGroup = (group: unknown[]): void => {
      let failure: string;
      try {
        const result = generateSourceFiles(
          printDefinitions, language,
          dispatch.doInfer,
          bsGraph, universe, group, cx);
        if (result.tag === "right") {
          emit(result.value);
          return;
        }
        failure = JSON.stringify(result.value).slice(0, 200);
      } catch (e) {
        const err = e as Error;
        failure = `exception: ${err.message}`;
        if (group.length === 1) console.error(err.stack);
      }
      if (group.length === 1) {
        const modName = (group[0] as { name?: { value?: string } } | null)?.name?.value ?? "<unknown>";
        console.error(`  warning: ${isTest ? "test" : "main"} codegen failed for module ${modName}: ${failure}`);
        return;
      }
      const mid = group.length >> 1;
      generateGroup(group.slice(0, mid));
      generateGroup(group.slice(mid));
    };
    generateGroup(mods);
    return count;
  };

  // Filter emission to packages the target consumes. Other baseline-extra
  // packages were loaded only into the universe (for type resolution); we
  // do not emit them. Target=haskell additionally needs hydra-haskell
  // emitted because the Haskell host's hand-written DSL wrappers
  // (`Hydra.Haskell.Dsl.*`) import the corresponding generated modules
  // (`Hydra.Haskell.*`).
  const emitPkgs = new Set<string>(["hydra-kernel"]);
  if (opts.target === "haskell") emitPkgs.add("hydra-haskell");
  // hydra-build's test modules (hydra.core.test.build.*) ARE emitted alongside the
  // kernel's own test modules, mirroring Python's bootstrap.py where test_mods
  // (kernel + hydra-build test namespaces) are generated together into out_test.
  // hydra-build's main modules, by contrast, stay universe-only — the main pass
  // still targets only hydra-kernel (+ hydra-haskell for target=haskell).
  const emitTestPkgs = new Set<string>([...emitPkgs, "hydra-build"]);
  const mainMods = modulesByPath.filter((m) => !m.isTest && emitPkgs.has(m.pkg)).map((m) => m.module);
  // Skip-emit: hydra.core.test.testEnv is hand-written (it builds the primitives map
  // with implementations via standardPrimitives() — see overlay test/.../testEnv.ts).
  // Generating it would emit a stub returning emptyGraph, leaving reduceTerm with
  // no primitives so all reduction tests fail (the TS self-host bug). Mirrors
  // testSkipEmitModuleNames / notSkipEmit in bootstrap-from-json/Main.hs.
  const testSkipEmitModuleNames = new Set<string>(["hydra.core.test.testEnv"]);
  const moduleNameOf = (mod: unknown): string =>
    (mod as { name?: { value?: string } } | null)?.name?.value ?? "";
  const testMods = modulesByPath
    .filter((m) => m.isTest && emitTestPkgs.has(m.pkg))
    .map((m) => m.module)
    .filter((mod) => !testSkipEmitModuleNames.has(moduleNameOf(mod)));
  const mainFileCount = writeOne(false, mainMods, allModules);
  let testFileCount = writeOne(true, testMods, allModules);

  // Lib pass: for targets in twoPassLibTargets, emit hydra.lib.* aggregate
  // definition modules (e.g. hydra/lib/Maps.java). These are generated from
  // LOWERED modules — DefinitionPrimitive arms rewritten to DefinitionTerm
  // (term-encoded PrimitiveDefinition) via lowerPrimitiveDefinitions. The
  // consumer pass above keeps DefinitionPrimitive arms as-is so consumer
  // code's primitive calls resolve to registered primitives; the lib pass
  // runs in isolation (lib-only universe) so no consumer module shadows
  // those primitives during the coder's type reconstruction.
  // Mirrors Haskell Main.hs lines 592–848.
  let libFileCount = 0;
  if (twoPassLibTargets.has(opts.target)) {
    const lowerPrimDefs = (codegen as { lowerPrimitiveDefinitions: (m: unknown) => unknown }).lowerPrimitiveDefinitions;
    const isLibMod = (m: unknown): boolean => {
      const name = (m as { name?: { value?: string } } | null)?.name?.value ?? "";
      return name.startsWith("hydra.core.lib.");
    };
    const libMods = allModules.filter(isLibMod);
    if (libMods.length > 0) {
      const libModsLowered = libMods.map(lowerPrimDefs);
      // Universe: lowered lib mods + un-lowered non-lib mods (for type-dep resolution).
      const nonLibMods = allModules.filter((m) => !isLibMod(m));
      const libUniverse = [...libModsLowered, ...nonLibMods];
      console.log(`  Lib pass: ${libModsLowered.length} hydra.lib.* modules → ${outMain}`);
      libFileCount = writeOne(false, libModsLowered, libUniverse, false);
    }
  }

  const fileCount = mainFileCount + testFileCount + libFileCount;

  const elapsed = ((Date.now() - t0) / 1000).toFixed(1);
  console.log("");
  console.log("==========================================");
  console.log(`Done: ${mainFileCount} main + ${testFileCount} test${libFileCount > 0 ? ` + ${libFileCount} lib` : ""} files (${fileCount} total)`);
  console.log(`  Main: ${outMain}`);
  if (testFileCount > 0) console.log(`  Test: ${outTest}`);
  console.log(`Elapsed: ${elapsed}s`);
  console.log("==========================================");

};

main().catch((e) => { console.error(e); process.exit(1); });
