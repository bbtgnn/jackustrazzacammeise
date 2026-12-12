import path from "node:path";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { emitElmTheme } from "../src/emit-elm.js";
import { loadDesign } from "../src/load.js";
import type { JsonObject } from "../src/merge.js";

const fixtures = path.join(
  path.dirname(fileURLToPath(import.meta.url)),
  "../fixtures",
);

describe("emitElmTheme", () => {
  it("emits Ui.Theme.Button for the Button fixture (golden snapshot)", async () => {
    const design = await loadDesign(path.join(fixtures, "app-design.json"));
    const components = design.components as JsonObject;
    const recipe = components.button as JsonObject;
    const elm = emitElmTheme("button", recipe);
    expect(elm).toMatchSnapshot();
  });

  it("emits rootDefault when defaults are present", () => {
    const recipe: JsonObject = {
      base: { root: { color: "red" } },
      variants: {
        intent: {
          primary: { root: { background: "blue" } },
          ghost: { root: { background: "transparent" } },
        },
      },
      defaults: { intent: "primary" },
    };
    const elm = emitElmTheme("button", recipe);
    expect(elm).toContain("rootDefault : List (Html.Attribute msg)");
    expect(elm).toContain("root { intent = Primary }");
    expect(elm).toContain("exposing (Intent(..), root, rootDefault)");
  });
});
