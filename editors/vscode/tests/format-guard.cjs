// Unit test for the formatting safety guard (#1047): formatting must refuse documents it would damage.
// Bundles the dependency-free overlay source on the fly: node tests/format-guard.cjs
const path = require("path");
const esbuild = require("esbuild");
const src = path.resolve(__dirname, "../../../overlay/typescript/hydra-lsp/src/main/typescript/hydra/lsp/overlay/typescript/guard.ts");
const out = esbuild.buildSync({ entryPoints: [src], bundle: true, format: "cjs", platform: "node", write: false });
const m = { exports: {} };
new Function("module", "exports", out.outputFiles[0].text)(m, m.exports);
const { checkFormattable } = m.exports;

const cases = [
  // [name, text, expectedOk, substring of reason]
  ["plain module", "# hydra-syntax: 2\n## doc\nmodule a.b\n\nterm f = λx. x\n", true],
  ["doc comments and known keys", "## doc\n##\n## @seeAlso term f\n## @comment note\nmodule a\n", true],
  ["# in a string", 'term s = "a # b"\n', true],
  ["# in a backticked name", "term `a#b` = 1\n", true],
  ["escaped quote then #", 'term s = "a \\" # b"\n', true],
  ["names containing quote", "term quoted = quote2 . requote\n", true],
  ["'>' alone and arrows", "term f = λx. x → y > z\n", true],
  ["line comment", "module a\n# remember this\nterm f = 1\n", false, "comments"],
  ["trailing comment", "term f = 1 # why\n", false, "comments"],
  ["non-header # on first line", "# my note\nmodule a\n", false, "comments"],
  ["unknown doc key", "## @mystery x\nmodule a\n", false, "@mystery"],
  ["quote", "term f = quote (λx. x)\n", false, "quote"],
  ["&name", "term f = g &h\n", false, "&name"],
  ["compose", "term f = g >> h\n", false, ">>"],
  ["pipe", "term f = x |> g\n", false, "|>"],
];
let failures = 0;
for (const [name, text, ok, why] of cases) {
  const r = checkFormattable(text);
  const pass = r.ok === ok && (ok || r.reason.includes(why));
  console.log((pass ? "ok   " : "FAIL ") + name + (r.ok ? "" : "  (" + r.reason + ")"));
  if (!pass) failures++;
}
process.exit(failures ? 1 : 0);
