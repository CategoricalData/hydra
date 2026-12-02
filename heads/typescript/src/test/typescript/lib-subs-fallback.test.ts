// Drift guard (#865): every host's hand-written hydra.lib.<sub> fallback list must equal the namespaces its
// overlay lib directory ships. Delegates to bin/verify-lib-subs-fallback.sh, which covers all hosts.

import { execFileSync } from "node:child_process";
import { resolve } from "node:path";
import { describe, expect, it } from "vitest";

describe("hydra.lib sub-namespace fallback lists", () => {
  it("match the overlay lib directories", () => {
    const script = resolve(__dirname, "../../../../../bin/verify-lib-subs-fallback.sh");
    expect(() => execFileSync(script, { stdio: "pipe" })).not.toThrow();
  });
});
