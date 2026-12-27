// Hydra language server entry point (#836): attaches the transport-independent core in server.ts to
// vscode-languageserver over stdio. Kept deliberately thin; run as `node main.js --stdio`.

import {
  createConnection,
  ProposedFeatures,
} from "vscode-languageserver/node.js";
import { exitCode, handlers, initializeResult, newState } from "./server.js";

const connection = createConnection(ProposedFeatures.all);
const state = newState();

connection.onInitialize(() => initializeResult() as any);

// didChange arrives on every keystroke: the document text is updated at once, but the diagnostics it triggers are
// coalesced per document and published once typing pauses.
const DEBOUNCE_MS = 150;
const pending = new Map<string, ReturnType<typeof setTimeout>>();

function send(n: { method: string; params: unknown }): void {
  connection.sendNotification(n.method, n.params);
}

function sendDebounced(n: { method: string; params: unknown }): void {
  const uri = (n.params as any)?.uri;
  if (n.method !== "textDocument/publishDiagnostics" || typeof uri !== "string") return send(n);
  const earlier = pending.get(uri);
  if (earlier) clearTimeout(earlier);
  pending.set(uri, setTimeout(() => { pending.delete(uri); send(n); }, DEBOUNCE_MS));
}

function cancelPending(uri: string): void {
  const earlier = pending.get(uri);
  if (earlier) { clearTimeout(earlier); pending.delete(uri); }
}

for (const [method, handler] of handlers) {
  if (method === "shutdown") {
    connection.onShutdown(() => { handler(state, undefined); });
  } else if (method === "textDocument/formatting") {
    connection.onRequest(method, (params: unknown) => {
      const outcome = handler(state, params);
      // A refusal to format is explained to the user rather than being a silent no-op (#1047).
      for (const n of outcome.notifications) send(n);
      return outcome.result;
    });
  } else {
    connection.onNotification(method, (params: unknown) => {
      const closing = method === "textDocument/didClose" ? (params as any)?.textDocument?.uri : undefined;
      if (typeof closing === "string") cancelPending(closing);
      for (const n of handler(state, params).notifications) {
        if (method === "textDocument/didChange") sendDebounced(n); else send(n);
      }
    });
  }
}

connection.onExit(() => process.exit(exitCode(state)));
connection.listen();
