import path from "node:path";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { loadDesign } from "../src/load.js";
import { resolveTokens } from "../src/tokens.js";

const fixtures = path.join(
  path.dirname(fileURLToPath(import.meta.url)),
  "../fixtures",
);

describe("resolveTokens", () => {
  it("replaces {token.path} recipe strings with DTCG $value leaves", () => {
    const design = {
      tokens: {
        color: {
          accent: { $type: "color", $value: "oklch(0.62 0.19 260)" },
        },
      },
      components: {
        button: {
          base: {
            root: {
              background: "{color.accent}",
            },
          },
        },
      },
    };

    const resolved = resolveTokens(design);

    expect(resolved.components).toEqual({
      button: {
        base: {
          root: {
            background: "oklch(0.62 0.19 260)",
          },
        },
      },
    });
  });

  it("leaves non-ref recipe strings as CSS literals", () => {
    const design = {
      tokens: {},
      components: {
        button: {
          base: {
            root: {
              background: "transparent",
              display: "inline-flex",
            },
          },
        },
      },
    };

    const resolved = resolveTokens(design);

    expect(resolved.components).toEqual({
      button: {
        base: {
          root: {
            background: "transparent",
            display: "inline-flex",
          },
        },
      },
    });
  });

  it("resolves embedded {token.path} inside a CSS value string", () => {
    const design = {
      tokens: {
        color: {
          ring: { $type: "color", $value: "oklch(0.5 0.1 250)" },
        },
      },
      components: {
        button: {
          base: {
            root: {
              outline: "2px solid {color.ring}",
            },
          },
        },
      },
    };

    const resolved = resolveTokens(design);

    expect(
      (resolved.components as { button: { base: { root: { outline: string } } } })
        .button.base.root.outline,
    ).toBe("2px solid oklch(0.5 0.1 250)");
  });

  it("throws on a missing token ref", () => {
    const design = {
      tokens: {},
      components: {
        button: {
          base: {
            root: {
              color: "{color.missing}",
            },
          },
        },
      },
    };

    expect(() => resolveTokens(design)).toThrow(/Missing token ref: \{color\.missing\}/);
  });

  it("resolves refs in a loaded/merged Button fixture (golden)", async () => {
    const design = await loadDesign(path.join(fixtures, "app-design.json"));
    const resolved = resolveTokens(design);

    expect(resolved).toMatchObject({
      tokens: {
        color: {
          accent: { $type: "color", $value: "oklch(0.45 0.18 30)" },
          "accent-fg": { $type: "color", $value: "oklch(0.98 0 0)" },
          fg: { $type: "color", $value: "oklch(0.2 0 0)" },
          muted: { $type: "color", $value: "oklch(0.94 0.01 260)" },
          ring: { $type: "color", $value: "oklch(0.5 0.1 250)" },
        },
        radius: {
          md: { $type: "dimension", $value: "0.125rem" },
        },
        size: {
          "target-min": { $type: "dimension", $value: "24px" },
        },
      },
      components: {
        button: {
          base: {
            root: {
              display: "inline-flex",
              color: "oklch(0.2 0 0)",
              borderRadius: "0.125rem",
              padding: "2px 6px",
              _focusVisible: {
                outline: "2px solid oklch(0.5 0.1 250)",
                outlineOffset: "2px",
              },
            },
          },
          variants: {
            intent: {
              primary: {
                root: {
                  background: "oklch(0.45 0.18 30)",
                  color: "oklch(0.98 0 0)",
                },
              },
              ghost: {
                root: {
                  background: "transparent",
                },
              },
            },
          },
          defaults: {
            intent: "primary",
            size: "md",
          },
        },
        tabs: {
          base: {
            trigger: {
              _focusVisible: {
                outline: "2px solid oklch(0.5 0.1 250)",
                outlineOffset: "2px",
              },
            },
          },
        },
        popover: expect.any(Object),
        dialog: expect.any(Object),
      },
    });
  });
});
