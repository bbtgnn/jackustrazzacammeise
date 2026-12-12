import { describe, expect, it } from "vitest";
import { merge } from "../src/merge.js";

describe("merge", () => {
  it("deep-merges nested objects without clobbering siblings", () => {
    const base = {
      tokens: { color: { accent: "blue", muted: "gray" }, space: { sm: "4px" } },
      components: { button: { base: { root: { color: "red" } } } },
    };
    const override = {
      tokens: { color: { accent: "green" } },
      components: { button: { base: { root: { borderRadius: "8px" } } } },
    };

    expect(merge(base, override)).toEqual({
      tokens: {
        color: { accent: "green", muted: "gray" },
        space: { sm: "4px" },
      },
      components: {
        button: { base: { root: { color: "red", borderRadius: "8px" } } },
      },
    });
  });

  it('replaces a subtree when override sets "$replace": true and strips the flag', () => {
    const base = {
      components: {
        button: {
          base: { root: { color: "red", padding: "8px" } },
          variants: { intent: { primary: { root: { color: "blue" } } } },
        },
      },
    };
    const override = {
      components: {
        button: {
          base: { $replace: true, root: { color: "green" } },
        },
      },
    };

    expect(merge(base, override)).toEqual({
      components: {
        button: {
          base: { root: { color: "green" } },
          variants: { intent: { primary: { root: { color: "blue" } } } },
        },
      },
    });
  });

  it("deletes a key when override sets it to null", () => {
    const base = {
      tokens: { color: { accent: "blue", muted: "gray" } },
      components: { button: { base: { root: { color: "red" } } }, link: {} },
    };
    const override = {
      tokens: { color: { muted: null } },
      components: { link: null },
    };

    expect(merge(base, override)).toEqual({
      tokens: { color: { accent: "blue" } },
      components: { button: { base: { root: { color: "red" } } } },
    });
  });
});
