import { describe, expect, it } from "vitest";

import * as sets from "../../../../../../dist/typescript/hydra-kernel/src/main/typescript/hydra/core/overlay/typescript/lib/sets.js";
import * as maps from "../../../../../../dist/typescript/hydra-kernel/src/main/typescript/hydra/core/overlay/typescript/lib/maps.js";
import { compareValues } from "../../../../../../dist/typescript/hydra-kernel/src/main/typescript/hydra/core/overlay/typescript/lib/ordering.js";

// Regression test for #981: strings order by Unicode code point everywhere, so sets and maps agree with
// ordering.compare. Native `<` compares UTF-16 code units and misorders an astral character against a
// BMP one in U+E000-FFFF.

const PAIRS: readonly (readonly [string, string])[] = [
  ["～", "\u{1F600}"],
  ["", "\u{10000}"],
  ["a", "a\u{1F600}"],
];

describe("string order by code point (#981)", () => {
  for (const [lo, hi] of PAIRS) {
    const label = `U+${lo.codePointAt(0)!.toString(16)} < U+${hi.codePointAt(0)!.toString(16)}`;
    it(`compareValues: ${label}`, () => {
      expect(compareValues(lo, hi)).toBeLessThan(0);
      expect(compareValues(hi, lo)).toBeGreaterThan(0);
    });
    it(`sets.toList: ${label}`, () => {
      expect(sets.toList(sets.fromList([hi, lo]))).toEqual([lo, hi]);
    });
    it(`maps.keys: ${label}`, () => {
      expect(maps.keys(maps.fromList([[hi, 1], [lo, 2]]))).toEqual([lo, hi]);
    });
  }
});
