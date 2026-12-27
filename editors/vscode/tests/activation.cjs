// Activation check for the packaged extension (#1047): package a .vsix exactly as CI does (no node_modules),
// unpack it somewhere with no node_modules on the path, and activate it against a stub `vscode` module.
// The stub reports a configuration (server enabled or not) and records what the extension registers.
// Run after `npm run compile`: node tests/activation.cjs
const { execFileSync } = require("child_process");
const fs = require("fs"), os = require("os"), path = require("path"), Module = require("module");

const root = path.resolve(__dirname, "..");
const tmp = fs.mkdtempSync(path.join(os.tmpdir(), "hydra-vsix-"));
const vsix = path.join(tmp, "t.vsix");
// vsce's undici needs a global File, which Node 18 lacks (it ships in buffer); polyfill it for the child only.
const polyfill = path.join(tmp, "polyfill.cjs");
fs.writeFileSync(polyfill, 'globalThis.File ??= require("buffer").File;');
execFileSync(path.join(root, "node_modules/.bin/vsce"), ["package", "--no-dependencies", "--no-git-tag-version",
  "--no-update-package-json", "-o", vsix], { cwd: root, stdio: "pipe", env: { ...process.env, NODE_OPTIONS: "--require " + polyfill } });
const dir = path.join(tmp, "x");
execFileSync("unzip", ["-q", vsix, "-d", dir]);
const ext = path.join(dir, "extension");

let failures = 0;
const check = (name, ok) => { console.log((ok ? "ok   " : "FAIL ") + name); if (!ok) failures++; };

check("packaged files include out/extension.js", fs.existsSync(path.join(ext, "out/extension.js")));
check("no node_modules in the package", !fs.existsSync(path.join(ext, "node_modules")));

function activateWith(enabled) {
  const events = { providers: 0, warnings: [] };
  const stub = {
    languages: { registerCompletionItemProvider: () => { events.providers++; return { dispose() {} }; } },
    workspace: { getConfiguration: () => ({ get: (_k, d) => (enabled === undefined ? d : enabled) }) },
    window: { showWarningMessage: m => { events.warnings.push(m); }, showErrorMessage: m => { events.warnings.push(m); } },
    Range: class {}, CompletionItem: class {}, CompletionItemKind: { Text: 0 },
  };
  const origLoad = Module._load;
  Module._load = function (request, ...rest) { return request === "vscode" ? stub : origLoad.call(this, request, ...rest); };
  try {
    const file = path.join(ext, "out/extension.js");
    delete require.cache[file];
    const m = require(file);
    m.activate({ subscriptions: [], asAbsolutePath: p => path.join(ext, p) });
  } finally { Module._load = origLoad; }
  return events;
}

let ev = activateWith(undefined);
check("activates with default settings, registers the completion provider", ev.providers === 1);
check("server is off by default (no warning, nothing started)", ev.warnings.length === 0);
ev = activateWith(true);
check("enabled without a bundled server: warns instead of failing", ev.providers === 1 && ev.warnings.length === 1);

fs.rmSync(tmp, { recursive: true, force: true });
process.exit(failures ? 1 : 0);
