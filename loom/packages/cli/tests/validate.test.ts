import path from "node:path";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { loadDesign } from "../src/load.js";
import { validateDesign } from "../src/validate.js";

const fixtures = path.join(
  path.dirname(fileURLToPath(import.meta.url)),
  "../fixtures",
);

describe("validateDesign", () => {
  it("rejects an unknown part name (e.g. triger)", () => {
    const design = {
      components: {
        button: {
          base: {
            triger: { color: "red" },
          },
        },
      },
    };

    const result = validateDesign(design);
    expect(result.ok).toBe(false);
    if (!result.ok) {
      expect(result.errors.some((e) => /triger/.test(e))).toBe(true);
    }
  });

  it("accepts a valid Button fixture after load/merge", async () => {
    const design = await loadDesign(path.join(fixtures, "app-design.json"));
    const result = validateDesign(design);
    expect(result).toEqual({ ok: true });
  });

  it("rejects an unknown condition key", () => {
    const design = {
      components: {
        button: {
          base: {
            root: {
              _notARealCondition: { opacity: 0.5 },
            },
          },
        },
      },
    };

    const result = validateDesign(design);
    expect(result.ok).toBe(false);
  });

  it("rejects an unknown component id", () => {
    const design = {
      components: {
        widget: {
          base: { root: { color: "red" } },
        },
      },
    };

    const result = validateDesign(design);
    expect(result.ok).toBe(false);
  });

  it("rejects compoundVariants until emit supports them", () => {
    const design = {
      components: {
        button: {
          base: { root: { color: "red" } },
          compoundVariants: [
            { when: { intent: "primary" }, root: { paddingInline: "1rem" } },
          ],
        },
      },
    };

    const result = validateDesign(design);
    expect(result.ok).toBe(false);
    if (!result.ok) {
      expect(
        result.errors.some((e) => /compoundVariants/.test(e)),
      ).toBe(true);
    }
  });

  it("rejects themes until token overlays are implemented", () => {
    const design = {
      themes: { dark: { color: { fg: { $value: "#fff" } } } },
      components: {
        button: {
          base: { root: { color: "red" } },
        },
      },
    };

    const result = validateDesign(design);
    expect(result.ok).toBe(false);
    if (!result.ok) {
      expect(result.errors.some((e) => /themes/.test(e))).toBe(true);
    }
  });
});
