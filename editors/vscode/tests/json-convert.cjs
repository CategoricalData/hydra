// The linear native-JSON converter must agree with the kernel JSON parser on every value shape the server sees.
// Needs the generated kernel: node tests/json-convert.cjs (after sync + assemble-distribution.sh hydra-lsp)
const path = require("path"), esbuild = require("esbuild");
const root = path.resolve(__dirname, "../../..");
const ts = path.join(root, "dist/typescript/hydra-lsp/src/main/typescript/hydra");
const entry = "export * from './lsp/overlay/typescript/nativeJson.js'; export * as JsonParser from './core/json/parser.js';";
const out = esbuild.buildSync({ stdin: { contents: entry, resolveDir: ts, loader: "ts" }, bundle: true, format: "cjs",
  platform: "node", write: false, nodePaths: [path.join(__dirname, "../node_modules")] });
const m = { exports: {} }; new Function("module", "exports", "require", out.outputFiles[0].text)(m, m.exports, require);
const { toValue, JsonParser, MAX_DEPTH } = m.exports;
const norm = v => JSON.stringify(v, (_, x) => typeof x === "bigint" ? x.toString() + "n" : x);
const samples = [null, true, false, 0, 1, -7, 42, 1.5, -0.25, 3.14159, 1e21, 1e-7, 123456789012345680000, "", "a\"b\\c\n", "αβγ😀",
  [], {}, [1, [2, [3]]], { a: 1, b: [true, null], c: { d: "e" } }, { range: { start: { line: 3, character: 0 } }, text: "x".repeat(1000) }];
let failures = 0;
const check = (name, pass) => { console.log((pass ? "ok   " : "FAIL ") + name); if (!pass) failures++; };
for (const s of samples) {
  const r = JsonParser.parseJson(JSON.stringify(s));
  check("same as kernel parser: " + JSON.stringify(s).slice(0, 40), r.tag === "success" && norm(toValue(s)) === norm(r.value.value));
}
let deep = []; for (let i = 0; i < MAX_DEPTH + 5; i++) deep = [deep];
let threw = false; try { toValue(deep); } catch { threw = true; }
check("rejects nesting deeper than the limit", threw);
const t = Date.now(); toValue({ text: "y".repeat(5_000_000) });
check("5 MB string converts in under 1 s", Date.now() - t < 1000);
process.exit(failures ? 1 : 0);
