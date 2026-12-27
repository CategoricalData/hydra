// Linear conversion of native JSON values to Hydra's JSON model (hydra.core.json.model.Value).
//
// The language server receives every request as an already-parsed native object, so the conversion walks that
// object once instead of serializing it and re-parsing the text with the kernel parser, which is quadratic in the
// document length. Dependency-free so it can be unit-tested against the kernel parser. Depth is bounded.

export type Value =
  | { readonly tag: "array"; readonly value: ReadonlyArray<Value> }
  | { readonly tag: "boolean"; readonly value: boolean }
  | { readonly tag: "null" }
  | { readonly tag: "number"; readonly value: { readonly coefficient: bigint; readonly scale: number } }
  | { readonly tag: "object"; readonly value: ReadonlyArray<readonly [string, Value]> }
  | { readonly tag: "string"; readonly value: string };

/** Nesting limit for converted values; LSP params are shallow, so anything deeper is rejected. */
export const MAX_DEPTH = 64;

const DECIMAL = /^(-?)(\d+)(?:\.(\d+))?(?:e([+-]?\d+))?$/;

function number(n: number): Value {
  if (!Number.isFinite(n)) throw new Error("non-finite number in JSON");
  const m = DECIMAL.exec(String(n));
  if (!m) throw new Error("unrecognized number: " + String(n));
  const frac = m[3] ?? "";
  let coefficient = BigInt(m[1] + m[2] + frac);
  let scale = frac.length - Number(m[4] ?? 0);
  // Like the kernel parser, a positive exponent is expanded into the coefficient rather than a negative scale.
  if (scale < 0) { coefficient *= 10n ** BigInt(-scale); scale = 0; }
  return { tag: "number", value: { coefficient, scale } };
}

export function toValue(native: unknown, depth: number = 0): Value {
  if (depth > MAX_DEPTH) throw new Error("JSON nested too deeply");
  if (native === null || native === undefined) return { tag: "null" };
  switch (typeof native) {
    case "boolean": return { tag: "boolean", value: native };
    case "number": return number(native);
    case "string": return { tag: "string", value: native };
    case "object": {
      if (Array.isArray(native)) return { tag: "array", value: native.map(x => toValue(x, depth + 1)) };
      const pairs: Array<readonly [string, Value]> = [];
      for (const [k, v] of Object.entries(native as Record<string, unknown>)) {
        if (v !== undefined) pairs.push([k, toValue(v, depth + 1)]);
      }
      return { tag: "object", value: pairs };
    }
    default: throw new Error("not a JSON value: " + typeof native);
  }
}
