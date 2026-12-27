// Formatting safety guard (#1047): decides whether a document can be formatted without losing information.
//
// The canonical printer re-emits a parsed module, so anything the parse does not preserve is lost on a format:
// `#` line comments (whitespace-class, syntax.md §2.2), unknown `## @key` lines, and surface forms the printer
// cannot emit (`quote`, `&name`, `>>`, `|>`), which come back as their desugared trees. Formatting is therefore
// refused for such documents, with a reason for the user, rather than rewriting them. Dependency-free, so it can
// be unit-tested without the generated modules.

export type Guard = { readonly ok: true } | { readonly ok: false; readonly reason: string };

/** The `## @key` names the doc-comment parser keeps (syntax.md §6.2). */
const KNOWN_KEYS = new Set(["comment", "seeAlso", "availableSince", "deprecatedSince", "requirement",
  "recommendation", "param", "return"]);

const NAME_CHAR = /[A-Za-z0-9_]/;

/** The printer opens every module with this ordinary `#` line, which it re-emits; it is not a loss. */
const SYNTAX_HEADER = /^# hydra-syntax: \d+\s*$/;

export function checkFormattable(text: string): Guard {
  const lines = text.split("\n");
  for (let i = 0; i < lines.length; i++) {
    const line = lines[i];
    const where = "line " + (i + 1);
    const trimmed = line.trimStart();
    if (trimmed.startsWith("##")) {
      const key = /^##\s*@([A-Za-z]+)/.exec(trimmed);
      if (key && !KNOWN_KEYS.has(key[1])) {
        return { ok: false, reason: where + ": unknown doc key '@" + key[1] + "' would be dropped" };
      }
      continue;
    }
    if (i === 0 && SYNTAX_HEADER.test(line)) continue;
    const found = scanLine(line);
    if (found) return { ok: false, reason: where + ": " + found };
  }
  return { ok: true };
}

/** Scan one non-doc line outside string literals and backticked names; the first problem, if any. */
function scanLine(line: string): string | undefined {
  let quote: string | undefined;
  for (let i = 0; i < line.length; i++) {
    const c = line[i];
    if (quote) {
      if (c === "\\") i++;
      else if (c === quote) quote = undefined;
      continue;
    }
    if (c === '"' || c === "`") { quote = c; continue; }
    if (c === "#") return "'#' comments would be deleted";
    if (c === ">" && line[i + 1] === ">") return "'>>' composition would be rewritten as a call";
    if (c === "|" && line[i + 1] === ">") return "'|>' application would be rewritten as a call";
    if (c === "&" && i + 1 < line.length && /[A-Za-z_`]/.test(line[i + 1])) {
      return "'&name' references would be rewritten as explicit wrappers";
    }
    if (c === "q" && line.startsWith("quote", i)
        && (i === 0 || !(NAME_CHAR.test(line[i - 1]) || line[i - 1] === "." || line[i - 1] === "`"))
        && !NAME_CHAR.test(line[i + 5] ?? " ")) {
      return "'quote' would be expanded into its term tree";
    }
  }
  return undefined;
}
