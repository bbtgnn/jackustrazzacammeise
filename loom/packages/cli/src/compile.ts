import { mkdir, writeFile } from "node:fs/promises";
import path from "node:path";
import contractJson from "@loom/contract/contract.json" with { type: "json" };
import { emitCss } from "./emit-css.js";
import { emitElmTheme, toPascalCase } from "./emit-elm.js";
import { lintDesign } from "./lint.js";
import { loadDesign } from "./load.js";
import { isPlainObject, type JsonObject } from "./merge.js";
import type { LoomContract } from "./schema.js";
import { resolveTokens } from "./tokens.js";
import { validateDesign } from "./validate.js";

const contract = contractJson as LoomContract;

export type PipelineFail = { ok: false; errors: string[] };
export type PipelineOk = { ok: true; resolved: JsonObject };
export type PipelineResult = PipelineOk | PipelineFail;

export type ElmArtifact = {
  componentId: string;
  /** Relative path under `--out`, e.g. `Ui/Theme/Button.elm`. */
  relativePath: string;
  source: string;
};

export type CompileArtifacts = {
  css: string;
  elm: ElmArtifact[];
};

export type CompileOk = PipelineOk & { artifacts: CompileArtifacts };
export type CompileResult = CompileOk | PipelineFail;

/**
 * Shared pipeline: load (extends+merge) → validate → resolve → lint.
 * Never writes. Used by `check` and as the front of `compile`/`gen`.
 */
export async function runPipeline(designPath: string): Promise<PipelineResult> {
  const absolute = path.resolve(designPath);
  let merged: JsonObject;
  try {
    merged = await loadDesign(absolute);
  } catch (err) {
    const message = err instanceof Error ? err.message : String(err);
    return { ok: false, errors: [`load: ${message}`] };
  }

  const validated = validateDesign(merged);
  if (!validated.ok) {
    return { ok: false, errors: validated.errors.map((e) => `validate: ${e}`) };
  }

  let resolved: JsonObject;
  try {
    resolved = resolveTokens(merged);
  } catch (err) {
    const message = err instanceof Error ? err.message : String(err);
    return { ok: false, errors: [`resolve: ${message}`] };
  }

  const lint = lintDesign(resolved, contract);
  if (lint.errors.length > 0) {
    return { ok: false, errors: lint.errors };
  }

  return { ok: true, resolved };
}

/** Validate + lint in memory; never writes. Exit 0/1 via CLI. */
export async function check(designPath: string): Promise<PipelineResult> {
  return runPipeline(designPath);
}

/** Full compile: pipeline + emit CSS and Elm theme modules (in memory). */
export async function compile(designPath: string): Promise<CompileResult> {
  const pipeline = await runPipeline(designPath);
  if (!pipeline.ok) return pipeline;

  const { resolved } = pipeline;
  const css = emitCss(resolved, contract);
  const elm: ElmArtifact[] = [];

  const components = isPlainObject(resolved.components)
    ? resolved.components
    : {};
  for (const [componentId, recipe] of Object.entries(components)) {
    if (!isPlainObject(recipe)) continue;
    const pascal = toPascalCase(componentId);
    elm.push({
      componentId,
      relativePath: path.join("Ui", "Theme", `${pascal}.elm`),
      source: emitElmTheme(componentId, recipe),
    });
  }

  return { ok: true, resolved, artifacts: { css, elm } };
}

/**
 * Compile and write `<out>/loom.css` plus `<out>/Ui/Theme/<Pascal>.elm`.
 * Returns the same failure shape as `check` when the pipeline fails.
 */
export async function gen(
  designPath: string,
  outDir: string,
): Promise<CompileResult> {
  const result = await compile(designPath);
  if (!result.ok) return result;

  const out = path.resolve(outDir);
  await mkdir(out, { recursive: true });
  await writeFile(path.join(out, "loom.css"), result.artifacts.css, "utf8");

  for (const file of result.artifacts.elm) {
    const dest = path.join(out, file.relativePath);
    await mkdir(path.dirname(dest), { recursive: true });
    await writeFile(dest, file.source, "utf8");
  }

  return result;
}
