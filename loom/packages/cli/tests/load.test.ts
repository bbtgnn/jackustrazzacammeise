import path from "node:path";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { loadDesign, resolveExtends } from "../src/load.js";

const fixtures = path.join(
  path.dirname(fileURLToPath(import.meta.url)),
  "../fixtures",
);

describe("resolveExtends", () => {
  it("resolves @loom/preset-default to the workspace preset package", () => {
    const resolved = resolveExtends("@loom/preset-default", fixtures);
    const normalized = resolved.split(path.sep).join("/");
    expect(normalized).toContain("packages/preset-default/design.json");
  });
});

describe("loadDesign", () => {
  it("loads a plain design.json with no extends", async () => {
    const design = await loadDesign(path.join(fixtures, "plain.json"));
    expect(design).toEqual({
      tokens: {
        color: {
          accent: { $type: "color", $value: "#fff" },
        },
      },
    });
  });

  it("applies extends left-to-right including @loom/preset-default and relative paths", async () => {
    const design = await loadDesign(path.join(fixtures, "app-design.json"));

    // brand accent + density radius/padding win; real preset supplies the rest
    expect(design).toMatchObject({
      tokens: {
        color: {
          accent: { $type: "color", $value: "oklch(0.45 0.18 30)" },
          "accent-fg": { $type: "color", $value: "oklch(0.98 0 0)" },
          fg: { $type: "color", $value: "oklch(0.2 0 0)" },
          muted: { $type: "color", $value: "oklch(0.94 0.01 260)" },
          ring: { $type: "color", $value: "oklch(0.5 0.1 250)" },
        },
        space: {
          "1": { $type: "dimension", $value: "0.25rem" },
          "2": { $type: "dimension", $value: "0.5rem" },
          "4": { $type: "dimension", $value: "1rem" },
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
              borderRadius: "{radius.md}",
              padding: "2px 6px",
              _focusVisible: {
                outline: "2px solid {color.ring}",
                outlineOffset: "2px",
              },
            },
          },
          variants: {
            intent: {
              primary: {
                root: {
                  background: "{color.accent}",
                  color: "{color.accent-fg}",
                },
              },
              ghost: {
                root: {
                  background: "transparent",
                },
              },
            },
            size: {
              sm: {
                root: {
                  paddingInline: "{space.2}",
                  paddingBlock: "{space.1}",
                },
              },
              md: {
                root: {
                  paddingInline: "{space.4}",
                  paddingBlock: "{space.2}",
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
                outline: "2px solid {color.ring}",
                outlineOffset: "2px",
              },
            },
          },
        },
        popover: {
          base: {
            trigger: {
              _focusVisible: {
                outline: "2px solid {color.ring}",
                outlineOffset: "2px",
              },
            },
            popup: {
              _open: {
                display: "block",
              },
            },
          },
        },
        dialog: {
          base: {
            trigger: {
              _focusVisible: {
                outline: "2px solid {color.ring}",
                outlineOffset: "2px",
              },
            },
            close: {
              _focusVisible: {
                outline: "2px solid {color.ring}",
                outlineOffset: "2px",
              },
            },
            popup: {
              _open: {
                display: "block",
              },
            },
          },
        },
      },
    });
  });

  it("strips extends from the resolved design", async () => {
    const design = await loadDesign(path.join(fixtures, "app-design.json"));
    expect(design).not.toHaveProperty("extends");
  });
});
