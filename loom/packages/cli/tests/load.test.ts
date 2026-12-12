import path from "node:path";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { loadDesign } from "../src/load.js";

const fixtures = path.join(
  path.dirname(fileURLToPath(import.meta.url)),
  "../fixtures",
);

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

    expect(design).toEqual({
      tokens: {
        color: {
          accent: { $type: "color", $value: "oklch(0.72 0.18 30)" },
          fg: { $type: "color", $value: "oklch(0.2 0 0)" },
          ring: { $type: "color", $value: "oklch(0.5 0.1 250)" },
        },
        radius: {
          md: { $type: "dimension", $value: "0.125rem" },
        },
      },
      components: {
        button: {
          base: {
            root: {
              display: "inline-flex",
              color: "{color.fg}",
              borderRadius: "{radius.md}",
              transition: "background-color 150ms ease",
              _focusVisible: {
                outline: "2px solid {color.ring}",
                outlineOffset: "2px",
              },
              _hover: {
                opacity: "0.9",
              },
              padding: "2px 6px",
            },
          },
          variants: {
            intent: {
              primary: {
                root: {
                  background: "{color.accent}",
                },
              },
              ghost: {
                root: {
                  background: "transparent",
                  $reducedMotion: "ignore",
                  transition: "none",
                },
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
