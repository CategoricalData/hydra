// Limits test for the bundled language server: large documents are handled in linear time, oversize documents are
// reported rather than analyzed, malformed requests do not kill the server. node tests/lsp-limits.cjs [out/server.cjs]
const { spawn } = require("child_process");
const p = spawn("node", [process.argv[2] || "out/server.cjs", "--stdio"]);
let buf = Buffer.alloc(0); const got = []; const at = new Map();
p.stdout.on("data", d => { buf = Buffer.concat([buf, d]);
  for (;;) { const i = buf.indexOf("\r\n\r\n"); if (i < 0) break;
    const n = +/Content-Length: (\d+)/.exec(buf.slice(0, i).toString())[1];
    if (buf.length < i + 4 + n) break;
    const m = JSON.parse(buf.slice(i + 4, i + 4 + n).toString()); got.push(m); at.set(m, Date.now());
    buf = buf.slice(i + 4 + n); } });
const send = o => { const s = JSON.stringify(o); p.stdin.write(`Content-Length: ${Buffer.byteLength(s)}\r\n\r\n${s}`); };
const uri = "file:///big.hydra";
const big = "module test.big\n" + "## a doc line that is reasonably long\n".repeat(13000);   // ~500 KB
const huge = "x".repeat(1_100_000);
send({jsonrpc:"2.0",id:1,method:"initialize",params:{processId:null,rootUri:null,capabilities:{}}});
send({jsonrpc:"2.0",method:"initialized",params:{}});
const t0 = Date.now();
send({jsonrpc:"2.0",method:"textDocument/didOpen",params:{textDocument:{uri,languageId:"hydra",version:1,text:big}}});
send({jsonrpc:"2.0",method:"textDocument/didChange",params:{textDocument:{uri,version:2},contentChanges:[{text:big+"\n"}]}});
send({jsonrpc:"2.0",method:"textDocument/didOpen",params:{textDocument:{uri:"file:///huge.hydra",languageId:"hydra",version:1,text:huge}}});
send({jsonrpc:"2.0",id:2,method:"textDocument/formatting",params:{textDocument:{uri:"file:///huge.hydra"},options:{tabSize:2,insertSpaces:true}}});
send({jsonrpc:"2.0",method:"textDocument/didOpen",params:{textDocument:{uri:"file:///bad.hydra"}}});   // malformed
send({jsonrpc:"2.0",id:3,method:"shutdown"});
send({jsonrpc:"2.0",method:"exit"});
const timer = setTimeout(() => { console.error("FAIL: timeout"); p.kill(); process.exit(1); }, 20000);
p.on("exit", code => {
  clearTimeout(timer);
  const diags = uri_ => got.filter(g => g.method === "textDocument/publishDiagnostics" && g.params.uri === uri_);
  const byId = id => got.find(g => g.id === id);
  const lastBig = diags(uri).at(-1);
  const ok = [
    ["exit code 0 (server survived malformed request)", code === 0],
    ["500 KB open+change handled in under 2 s", lastBig !== undefined && at.get(lastBig) - t0 < 2000],
    ["oversize document gets a 'too large' diagnostic", diags("file:///huge.hydra").some(g => g.params.diagnostics.some(d => /too large/.test(d.message)))],
    ["oversize formatting returns no edits", Array.isArray(byId(2)?.result) && byId(2).result.length === 0],
    ["malformed request is reported, not fatal", got.some(g => g.method === "window/logMessage")],
    ["shutdown result null", byId(3)?.result === null],
  ];
  for (const [name, pass] of ok) console.log((pass ? "ok   " : "FAIL ") + name);
  process.exit(ok.every(([, pass]) => pass) ? 0 : 1);
});
