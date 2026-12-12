import path from "node:path";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import contractJson from "@loom/contract/contract.json" with { type: "json" };
import { loadDesign } from "../src/load.js";
import { lintDesign } from "../src/lint.js";
import { resolveTokens } from "../src/tokens.js";
import type { LoomContract } from "../src/validate.js";

const fixtures = path.join(
  path.dirname(fileURLToPath(import.meta.url)),
  "../fixtures",
);

const contract = contractJson as LoomContract;

describe("lintDesign", () => {
  it("reports contrast errors for a failing color/background pair", async () => {
    const design = await loadDesign(path.join(fixtures, "bad-contrast.json"));
    const resolved = resolveTokens(design);
    const result = lintDesign(resolved, contract);

    expect(result.errors.length).toBeGreaterThan(0);
    expect(result.errors.some((e) => /contrast/i.test(e))).toBe(true);
  });

  it("passes the good Button fixture with no lint errors", async () => {
    const design = await loadDesign(path.join(fixtures, "app-design.json"));
    const resolved = resolveTokens(design);
    const result = lintDesign(resolved, contract);

    expect(result.errors).toEqual([]);
  });

  it("reports missing _focusVisible on interactive parts", async () => {
    const design = await loadDesign(path.join(fixtures, "missing-focus.json"));
    const resolved = resolveTokens(design);
    const result = lintDesign(resolved, contract);

    expect(result.errors.some((e) => /missing _focusVisible/.test(e))).toBe(
      true,
    );
  });
});
