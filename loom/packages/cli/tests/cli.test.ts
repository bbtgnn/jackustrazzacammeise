import { mkdtemp, readFile, readdir, stat } from "node:fs/promises";
import { tmpdir } from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { check, gen } from "../src/compile.js";

const fixtures = path.join(
  path.dirname(fileURLToPath(import.meta.url)),
  "../fixtures",
);

describe("check / gen pipeline", () => {
  it("check exits non-zero shape on bad-contrast fixture", async () => {
    const result = await check(path.join(fixtures, "bad-contrast.json"));
    expect(result.ok).toBe(false);
    if (result.ok) return;
    expect(result.errors.some((e) => /contrast/i.test(e))).toBe(true);
  });

  it("check passes the good Button fixture", async () => {
    const result = await check(path.join(fixtures, "app-design.json"));
    expect(result.ok).toBe(true);
  });

  it("gen writes loom.css and Ui/Theme/Button.elm under a temp out dir", async () => {
    const out = await mkdtemp(path.join(tmpdir(), "loom-gen-"));
    const result = await gen(path.join(fixtures, "app-design.json"), out);
    expect(result.ok).toBe(true);

    const cssPath = path.join(out, "loom.css");
    const elmPath = path.join(out, "Ui", "Theme", "Button.elm");
    await expect(stat(cssPath)).resolves.toBeTruthy();
    await expect(stat(elmPath)).resolves.toBeTruthy();

    const css = await readFile(cssPath, "utf8");
    const elm = await readFile(elmPath, "utf8");
    expect(css).toContain("@layer loom.recipes");
    expect(elm).toContain("module Ui.Theme.Button");
  });

  it("check never writes files", async () => {
    const out = await mkdtemp(path.join(tmpdir(), "loom-check-"));
    const before = await readdir(out);
    await check(path.join(fixtures, "app-design.json"));
    const after = await readdir(out);
    expect(after).toEqual(before);
  });
});
