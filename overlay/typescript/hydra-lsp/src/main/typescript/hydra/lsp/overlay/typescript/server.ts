// Hydra language server: transport-independent core (#836, increment 1).
//
// This file holds the host-native "layer 3" logic that is not the connection itself: server state,
// the method -> handler dispatch table, and the conversions between native JSON and Hydra's JSON model.
// All protocol translation (enum <-> integer tables, omitted optionals) lives in the generated
// hydra.ext.lsp.wire module; all analysis in hydra.lsp.analysis. It has no third-party imports so that it can
// be unit-tested without an LSP client; main.ts attaches it to vscode-languageserver.

import * as Analysis from "../../analysis.js";
import { checkFormattable } from "./guard.js";
import { toValue } from "./nativeJson.js";
import * as Wire from "../../../ext/lsp/wire.js";
import * as JsonWriter from "../../../core/json/writer.js";

/** Open documents (uri -> text) plus the shutdown flag. */
export interface ServerState {
  readonly documents: Map<string, string>;
  shutdownRequested: boolean;
}

export function newState(): ServerState {
  return { documents: new Map(), shutdownRequested: false };
}

/** Where a handler's output goes: notifications to publish, and the request result (if any). */
export interface Outcome {
  readonly result?: unknown;
  readonly notifications: ReadonlyArray<{ readonly method: string; readonly params: unknown }>;
}

export type Handler = (state: ServerState, params: unknown) => Outcome;

// Hydra's JSON model <-> native JSON: a linear walk in (nativeJson.ts), the kernel's own printer out.

export function toHydraJson(native: unknown): any {
  return toValue(native);
}

export function fromHydraJson(value: any): unknown {
  return JSON.parse(JsonWriter.printJson(value));
}

function decodeOrThrow<T>(result: any, what: string): T {
  if (result.tag !== "right") throw new Error("invalid " + what + " params: " + String(result.value));
  return result.value as T;
}

/** The LSP end position of a text: line count and the length of the last line in UTF-16 code units. */
export function endPosition(text: string): { line: number; character: number } {
  const lines = text.split("\n");
  return { line: lines.length - 1, character: lines[lines.length - 1].length };
}

/** textDocument/formatting: a single whole-document edit, or no edits if the text is unsafe to format or does not parse. */
export function formattingEdits(text: string): ReadonlyArray<unknown> {
  return formatOutcome(text).edits;
}

/** Formatting edits plus, when nothing is returned, the reason to tell the user (never a silent no-op). */
export function formatOutcome(text: string): { edits: ReadonlyArray<unknown>; message?: string } {
  if (text.length > MAX_DOCUMENT_LENGTH) return { edits: [], message: "Hydra: not formatted, the document is too large." };
  const guard = checkFormattable(text);
  if (!guard.ok) return { edits: [], message: "Hydra: not formatted, " + guard.reason + "." };
  const formatted = Analysis.format(text);
  if (formatted.tag !== "given") return { edits: [], message: "Hydra: not formatted, the document does not parse." };
  const edit = {
    range: { start: { line: 0, character: 0 }, end: endPosition(text) },
    newText: formatted.value as string,
  };
  return { edits: [fromHydraJson(Wire.encodeTextEdit(edit))] };
}

/** Diagnostics for a document. Increment 1 wires the publishing path; the analysis arrives with #834's spans. */
export function diagnosticsFor(_text: string): ReadonlyArray<unknown> {
  // TODO(#836): call hydra.lsp.analysis.diagnostics once #834's parseModuleWithSpansE/definitionSpanAtPath land.
  return [];
}

/** Documents longer than this (UTF-16 code units) are not analyzed or formatted. */
export const MAX_DOCUMENT_LENGTH = 1_000_000;

function diagnostic(message: string): unknown {
  // severity 2 = warning
  return { range: { start: { line: 0, character: 0 }, end: { line: 0, character: 0 } }, severity: 2, source: "hydra", message };
}

function publishOne(uri: string, version: number | undefined, diagnostics: ReadonlyArray<unknown>): Outcome["notifications"] {
  const params: Record<string, unknown> = { uri, diagnostics };
  if (version !== undefined) params.version = version;
  return [{ method: "textDocument/publishDiagnostics", params }];
}

function publish(uri: string, version: number | undefined, text: string): Outcome["notifications"] {
  const diagnostics = text.length > MAX_DOCUMENT_LENGTH
    ? [diagnostic("Hydra: document too large to analyze or format (over " + MAX_DOCUMENT_LENGTH + " characters).")]
    : diagnosticsFor(text);
  return publishOne(uri, version, diagnostics);
}

const didOpen: Handler = (state, params) => {
  const p = decodeOrThrow<any>(Wire.decodeDidOpen(toHydraJson(params)), "didOpen");
  const doc = p.textDocument;
  state.documents.set(doc.uri, doc.text);
  return { notifications: publish(doc.uri, doc.version, doc.text) };
};

const didChange: Handler = (state, params) => {
  const p = decodeOrThrow<any>(Wire.decodeDidChange(toHydraJson(params)), "didChange");
  const changes: ReadonlyArray<any> = p.contentChanges;
  if (changes.length === 0) return { notifications: [] };
  // Full sync: the last change carries the entire new text.
  const text = changes[changes.length - 1].text as string;
  const doc = p.textDocument;
  state.documents.set(doc.uri, text);
  return { notifications: publish(doc.uri, doc.version, text) };
};

const didClose: Handler = (state, params) => {
  const p = decodeOrThrow<any>(Wire.decodeDidClose(toHydraJson(params)), "didClose");
  state.documents.delete(p.textDocument.uri);
  // Clear the document's diagnostics when it closes.
  return { notifications: [{ method: "textDocument/publishDiagnostics", params: { uri: p.textDocument.uri, diagnostics: [] } }] };
};

const formatting: Handler = (state, params) => {
  const p = decodeOrThrow<any>(Wire.decodeFormatting(toHydraJson(params)), "formatting");
  const text = state.documents.get(p.textDocument.uri);
  if (text === undefined) return { result: null, notifications: [] };
  const { edits, message } = formatOutcome(text);
  // MessageType 2 = warning.
  const notifications = message === undefined ? [] : [{ method: "window/showMessage", params: { type: 2, message } }];
  return { result: edits, notifications };
};

const shutdown: Handler = (state) => {
  state.shutdownRequested = true;
  return { result: null, notifications: [] };
};

/** The initialize result: advertises exactly what is implemented (full sync, formatting). */
export function initializeResult(): unknown {
  return fromHydraJson(Wire.encodeInitializeResult({
    capabilities: { textDocumentSync: { tag: "full" }, documentFormattingProvider: true },
  }));
}

/**
 * Runs a handler so that a failure (malformed params, a document nested too deeply, an unexpected error) is
 * reported to the client and never escapes: a request gets a null result, and a document notification
 * additionally gets a diagnostic on the affected document.
 */
export function safely(handler: Handler): Handler {
  return (state, params) => {
    try {
      return handler(state, params);
    } catch (e) {
      const message = "Hydra: could not process the request: " + (e instanceof Error ? e.message : String(e));
      const doc = (params as any)?.textDocument;
      const notifications: Array<{ method: string; params: unknown }> = [{ method: "window/logMessage", params: { type: 1, message } }];
      if (doc && typeof doc.uri === "string") notifications.push(...publishOne(doc.uri, undefined, [diagnostic(message)]));
      return { result: null, notifications };
    }
  };
}

/** The dispatch table: LSP method -> handler (lifecycle initialize/initialized/exit are handled by the connection). */
const rawHandlers: ReadonlyArray<readonly [string, Handler]> = [
  ["shutdown", shutdown],
  ["textDocument/didChange", didChange],
  ["textDocument/didClose", didClose],
  ["textDocument/didOpen", didOpen],
  ["textDocument/formatting", formatting],
];

export const handlers: ReadonlyMap<string, Handler> = new Map(rawHandlers.map(([m, h]) => [m, safely(h)] as const));

/** Process exit code on `exit`: 0 if shutdown was requested first, else 1 (per the LSP spec). */
export function exitCode(state: ServerState): number {
  return state.shutdownRequested ? 0 : 1;
}
