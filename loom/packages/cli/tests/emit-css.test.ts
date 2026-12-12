import path from "node:path";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import contractJson from "@loom/contract/contract.json" with { type: "json" };
import { emitCss } from "../src/emit-css.js";
import { loadDesign } from "../src/load.js";
import { resolveTokens } from "../src/tokens.js";
import type { LoomContract } from "../src/validate.js";

const fixtures = path.join(
  path.dirname(fileURLToPath(import.meta.url)),
  "../fixtures",
);

const contract = contractJson as LoomContract;

describe("emitCss", () => {
  it("emits loom.css for the Button fixture (golden snapshot)", async () => {
    const design = await loadDesign(path.join(fixtures, "app-design.json"));
    const resolved = resolveTokens(design);
    const css = emitCss(resolved, contract);
    expect(css).toMatchSnapshot();
  });
});
